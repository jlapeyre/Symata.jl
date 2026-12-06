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
    s = getssym(mhead(mx))
    if ! isempty(s.ldvindex)   # a rule whose lhs has no patterns is found by lookup
        i = get(s.ldvindex, LitKey(mx), 0)
        if i > 0
            res = trysymbolrule(mx, s.cldownvalues[i])
            res !== NOMATCH && return res
        end
    end
    dvs = s.cdownvalues
    for r in dvs
        if is_down_trace() println("downvalue ",r) end
        increment_try_downvalue_count()
        res = trysymbolrule(mx,r)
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

### Replace

# apply replacement rule r to expression ex
# No level spec
@headdispatch replace(ex, r::Rules) = replace_ptob(ex, compile_rule(r))

## assume r has been compiled by compile_rule
function replace_ptob(ex, r::Mxpr)
    res = match_and_replace(ex,r)
    res === NOMATCH ? (false,ex) : (true,res)
end

mutable struct ReplaceData
    rule
end

# With level spec
@headdispatch function replace(levelspec::LevelSpec, ex, r::Rules)
    r = compile_rule(r)
    data = ReplaceData(r)
    action = LevelAction(data,
                         function (data, expr)
                             action.levelind == 0 && return
                             res = match_and_replace(expr,data.rule)
                             if res !== NOMATCH
                               action.parent[action.subind] = res
                             else
                               nothing
                             end
                         end)
    exnew = deepcopy(ex)  # This is expensive. We need something more efficient.
    if has_level_zero(levelspec)  # Do level zero separately
        res = match_and_replace(exnew, r)
        if res !== NOMATCH
            exnew = res
        end
    end
    traverse_levels!(action,levelspec,exnew)
    # FIXME: We always report success, i.e. there was a replacement, even if there was not.
    # But, we don't need this yet.
    (true, deepunsetfixed(exnew))
end

#### ReplaceAll

@headdispatch replaceall(ex,rule::Rules) = _replaceall(ex, compile_rule(rule))

# `rule` has been compiled by `compile_rule`.
@headdispatch function _replaceall(ex,rule::Rules)
    # first try at current level
    res = match_and_replace(ex,rule)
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
        res = match_and_replace(ex,r)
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
    body = substcopy(mx[2], mask_names(st, syms))
    length(mx) == 2 ? mxpr(:Function, deepcopy(params), body) :
        mxpr(:Function, deepcopy(params), body, substcopy(mx[3], st))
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
    mxpr(mhead(mx), mxpra(:List, locals), substcopy(mx[2], mask_names(st, syms)))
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
