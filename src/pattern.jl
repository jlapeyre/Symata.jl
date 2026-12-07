## Pattern matching and rules

## Rules: applying down values and up values, and replacement.
## The matcher is in match.jl.

"""
    compile_rule(rule)

return `rule` with its pattern (lhs) compiled by `compile_pattern`.
Up and down values are stored both as given and compiled, so that this is done
once per definition rather than on each attempt to apply the rule.
"""
compile_rule(r::Mxpr) = isa(r[1], CPattern) ? r : mxpr(mhead(r), compile_pattern(r[1]), r[2])

# Returned when a rule does not match. Not `false`: a rule may give `False`, which is `false`.
struct NoMatch end
const NOMATCH = NoMatch()

# Try a compiled downvalue or upvalue
trysymbolrule(mx::Mxpr, rd::Mxpr) = match_and_replace(mx, rd)

#### DownValues

function trydownvalues(mx::Mxpr)
    s = getssym(rule_symbol(mhead(mx)))   # f(a)(b): rules for it are stored with f
    if ! isempty(s.ldvindex)   # a rule whose lhs has no patterns is found by lookup
        i = get(s.ldvindex, LitKey(mx), 0)
        if i > 0
            res = trysymbolrule(mx, s.cldownvalues[i])
            res !== NOMATCH && return res
        end
    end
    # A rule with a literal lhs may apply to part of the arguments of a Flat head (Mma tries
    # this before the rules with patterns, as it does the whole match).
    if ! isempty(s.cldownvalues) && get(s.attr, :Flat, false)
        for r in s.cldownvalues
            res = match_and_replace_subset(mx, r)
            res !== NOMATCH && return res
        end
    end
    dvs = s.cdownvalues
    for r in dvs
        if is_down_trace() println("downvalue ",r) end
        increment_try_downvalue_count()
        res = match_and_replace_subset(mx, r)
        res !== NOMATCH && return res
    end
    return NOMATCH
end

function applydownvalues(mx::Mxpr)
    res = trydownvalues(mx)
    res === NOMATCH ? mx : res
end

applydownvalues(x) = x

#### UpValues

function tryupvalues(mx::Mxpr,m::SJSym)
    dvs = compiled_upvalues(m)
    for r in dvs
        if is_up_trace() println("upvalue ",r) end
        increment_try_upvalue_count()
        res = trysymbolrule(mx,r)  # should be the same
        res !== NOMATCH && return res
    end
    return NOMATCH
end

# Maybe need to unsetfixed here, as well
function applyupvalues(mx::Mxpr,m::Mxpr)
    res = tryupvalues(mx,mhead(m))
    res === NOMATCH && return mx
    return res
end

function applyupvalues(mx::Mxpr,m::SJSym)
    res = tryupvalues(mx,m)
    res === NOMATCH && return mx
    unsetfixed(res)
    res
end


applyupvalues(x) = x

#######  Replacing

"""
    match_and_replace(ex, r::Mxpr)

if `ex` matches the lhs of rule `r`, return the rhs with the captures substituted.
Otherwise return `NOMATCH`. If the rhs is a `Condition`, the condition must evaluate to `True`;
if it does not, matching continues with the next way that `ex` matches the lhs.
"""
function match_and_replace(ex,r::Mxpr)
    (lhs,rhs) = (r[1],r[2])
    cp = compile_pattern(lhs)
    st = MState(cp)
    if is_Mxpr(rhs, :Condition)
        condition = rhs[2]
        pmatch(cp.root, ex, st, () -> evalcond(condition, st)) || return NOMATCH
        rhs = rhs[1]
    else
        pmatch(cp.root, ex, st, ktrue) || return NOMATCH
    end
    return substcopy(rhs, st)
end

"""
    match_and_replace_subset(ex, r::Mxpr)

as `match_and_replace`, but if `ex` does not match, also try the lhs against part of the
arguments of a `Flat` head, as `ReplaceAll` and down values do (see `subset_replace`).
"""
function match_and_replace_subset(ex, r::Mxpr)
    res = match_and_replace(ex, r)
    (res === NOMATCH && isa(ex, Mxpr)) || return res
    (lhs, rhs) = (r[1], r[2])
    cp = compile_pattern(lhs)
    if is_Mxpr(rhs, :Condition)
        condition = rhs[2]
        res = subset_replace(ex, cp, st -> evalcond(condition, st), rhs[1])
    else
        res = subset_replace(ex, cp, st -> true, rhs)
    end
    res === nothing ? NOMATCH : res
end

### Replace

# apply replacement rule r to expression ex
# No level spec
@headdispatch replace(ex, r::Rules) = replace_ptob(ex, compile_rule(r))

## assume r has been compiled by compile_rule
function replace_ptob(ex, r::Mxpr)
    res = match_and_replace(ex,r)
    res === NOMATCH ? (false,ex) : (true,res)
end

# With level spec. Bottom-up, as in Mma: the parts of an expression are replaced before the
# expression itself, and the result of a replacement is not searched again.
@headdispatch replace(levelspec::LevelSpec, ex, r::Rules) = (true, deepunsetfixed!(replace_levels(ex, [compile_rule(r)], levelspec, 0)))

function replace_levels(ex, rules, spec, l)
    d = nodedepth(spec, ex)
    if isa(ex, Mxpr)
        ex = mxpra(mhead(ex), mapmargs(a -> replace_levels(a, rules, spec, l + 1), margs(ex)))
    end
    if inlevel(spec, l, d)
        for r in rules
            res = match_and_replace(ex, r)
            res !== NOMATCH && return res
        end
    end
    ex
end

#### ReplaceAll

@headdispatch replaceall(ex,rule::Rules) = _replaceall(ex, compile_rule(rule))

# `rule` has been compiled by `compile_rule`.
@headdispatch function _replaceall(ex,rule::Rules)
    # first try at current level
    res = match_and_replace_subset(ex,rule)
    res !== NOMATCH && return res  # return if we had success
    if is_Mxpr(ex)               # no success so we try at lower levels.
        ex = mxpr(_replaceall(mhead(ex),rule),
                    mapmargs((x)->_replaceall(x,rule),margs(ex))...)
    end
    ex                # if lower levels changed nothing, this is the same as the input ex.
end

# TODO, check replaceall below and replacerepeated to see that they
# replace heads as does replaceall above.

# Apply an array of rules. each subexpression is tested.
# Continue after first match for each expression.
@headdispatch replaceall(ex,rules::Array) = _replaceall(ex, map(compile_rule, rules))

# array needs to hold both Rule and RuleDelayed at once. `rules` have been compiled by `compile_rule`.
@headdispatch function _replaceall(ex,rules::Array)
    if is_Mxpr(ex)
        args = margs(ex)
        nargs = newargs(length(args))
        for i in 1:length(args)
            nargs[i] = _replaceall(args[i],rules)
        end
        ex = mxpr(mhead(ex),nargs)
    end
    for r in rules
        res = match_and_replace_subset(ex,r)
        res !== NOMATCH && return res
    end
    ex
end

"""
    substcopy(ex, st::MState)

return a copy of `ex` with each symbol that is a pattern name bound in `st` replaced by its
value. The copy is built from new expressions, which are not marked as evaluated.
The substituted values are not copied.
"""
@headdispatch function substcopy(s::SJSym, st::MState)
    names = st.names
    @inbounds for i in eachindex(names)
        if names[i] === s
            v = st.capt[i]
            return v === UNBOUND ? s : v
        end
    end
    s
end
@headdispatch substcopy(x::Union{Number,AbstractString}, cd) = x
@headdispatch substcopy(x, cd) = deepcopy(x)
@headdispatch substcopy(mx::Mxpr, cd) = substcopy_args(mx, cd)

# Copy `mx`, substituting in the head and arguments. Not head-dispatched: the methods for
# scoping constructs call it when they do not apply (`invoke` would dispatch on the head again).
function substcopy_args(mx::Mxpr, cd)
    a = margs(mx)
    na = newargs(length(a))
    @inbounds for i in eachindex(a)
        na[i] = substcopy(a[i], cd)
    end
    mxpra(substcopy(mhead(mx), cd), na)
end

# Substitution is hygienic: a pattern name is not replaced inside a `Function`, `Module` or `With`
# that binds the same name. Initial values of `Module` and `With` locals are substituted.
# This differs from Mathematica, which substitutes rule parameters textually, also into the
# local variable list: `f(x_) := Module([x = 10], x)` gives `Module([5 = 10], ...)` and an
# error for `f(5)` in Mma, 10 in Symata. Chosen deliberately (stage E); see dev/core.md.

# `st` with the slots of `syms` unbound
function mask_names(st::MState, syms)
    capt = st.capt
    for s in syms
        i = findfirst(==(s), st.names)
        i === nothing && continue
        capt === st.capt && (capt = copy(capt))
        capt[i] = UNBOUND
    end
    MState(capt, st.names)
end

# Function(x, body), Function([x,y], body), or Function((x,y), body)
@headdispatch function substcopy(mx::Mxpr{:Function}, st::MState)
    (length(mx) == 2 || length(mx) == 3) || return substcopy_args(mx, st)
    params = mx[1]
    syms = isa(params, Symbol) ? [params] :
        (is_Mxpr(params, :List) || is_Mxpr(params, :CompoundExpression)) ? filter(x -> isa(x, Symbol), margs(params)) : Symbol[]
    st1 = mask_names(st, syms)
    tab = capture_renames(st1, syms)
    if tab === nothing
        params = deepcopy(params)
        body = substcopy(mx[2], st1)
    else
        params = replace_symbols(params, tab)
        body = substcopy(replace_symbols(mx[2], tab), st1)
    end
    length(mx) == 2 ? mxpr(:Function, params, body) :
        mxpr(:Function, params, body, substcopy(mx[3], st))
end

# Module([a, b = init], body) and With([a = init], body)
function substcopy_scoping(mx::Mxpr, st::MState)
    (length(mx) == 2 && is_Mxpr(mx[1], :List)) || return substcopy_args(mx, st)
    syms = Symbol[]
    locals = newargs(length(mx[1]))
    for (i, v) in enumerate(margs(mx[1]))
        if isa(v, Symbol)
            push!(syms, v)
            locals[i] = v
        elseif is_Mxpr(v, :Set) && length(v) == 2 && isa(v[1], Symbol)
            push!(syms, v[1])
            locals[i] = mxpr(:Set, v[1], substcopy(v[2], st))
        else
            locals[i] = substcopy(v, st)
        end
    end
    st1 = mask_names(st, syms)
    tab = capture_renames(st1, syms)
    tab === nothing && return mxpr(mhead(mx), mxpra(:List, locals), substcopy(mx[2], st1))
    for (i, v) in enumerate(locals)
        locals[i] = isa(v, Symbol) ? get(tab, v, v) :
            is_Mxpr(v, :Set) && isa(v[1], Symbol) ? mxpr(:Set, get(tab, v[1], v[1]), v[2]) : v
    end
    mxpr(mhead(mx), mxpra(:List, locals), substcopy(replace_symbols(mx[2], tab), st1))
end

# Capture avoidance. If a value bound in `st` contains a symbol that the scoping construct
# binds (one of `syms`), substituting it into the body would capture the symbol: in
# `Function(x, Function(y, x + y))(y)`, the free `y` would become the inner parameter. Return a
# table renaming each such bound symbol to a new one, or `nothing`. Mma renames the inner
# variables of every nested construct it substitutes into (`y$`); Symata renames only on a conflict.
function capture_renames(st::MState, syms)
    tab = nothing
    for s in syms
        for v in st.capt
            v === UNBOUND && continue
            if symoccurs(v, s)
                tab === nothing && (tab = Dict{Any,Any}())
                tab[s] = new_bound_symbol(s)
                break
            end
        end
    end
    tab
end

symoccurs(x, s) = false
symoccurs(x::Symbol, s) = x === s
symoccurs(x::Mxpr, s) = symoccurs(mhead(x), s) || any(a -> symoccurs(a, s), margs(x))

# A new name for a renamed bound variable. Unlike `get_localized_symbol`, it does not enter
# the symbol table: the symbol is only a parameter name.
function new_bound_symbol(s::Symbol)
    increment_localization_counter()
    Symbol(s, "!", get_localization_counter())
end

@headdispatch substcopy(mx::Mxpr{:Module}, st::MState) = substcopy_scoping(mx, st)
@headdispatch substcopy(mx::Mxpr{:With}, st::MState) = substcopy_scoping(mx, st)


### ReplaceRepeated

function replacerepeated(ex, rules::Array; kws...)
    too_many_iterations::Bool = true
    maxits::Int = 65536
    for p in kws
        (k,v) = p
        if k == :MaxIterations
            maxits = v
        end
    end
    rules = map(compile_rule, rules)
    res = _replaceall(ex,rules)
    local res1 = res
    for i in 1:maxits
        res1 = doeval(_replaceall(res,rules))
        if res1 == res
            too_many_iterations = false
            break
        end
        res = res1
    end
    if too_many_iterations
        @warn("ReplaceRepeated: exceed maximum number of iterations $maxits")
    end
    return res1
end

replacerepeated(ex, therule::Mxpr; kws...) =  replacerepeated(ex, Any[therule]; kws...)   # a Rule or RuleDelayed


nothing
