## give lexical scope to local variables in module

# 1. Strip the head 'Module'.
# 2. Create a gensym variable for each variable in the local variable list.
# 3. Substitutes these local variables where they occur in the body.
# 4. Pushes 'Set' expressions onto the body to set any initial values that may have been specified.
# 5. Pushes 'Clear' expressions to clear local variables. This is wrong. We don't want to clear, rather,
#   increment the local variable counter. In fact, in Mma, on is allowed to set variables that will be used
#   in the future.
# At this point we would like to
# return the body with head CompundExpression, which will then be sent again
# through doeval. But, we want to remove the temporary (lexically scoped)
# variables from the symbol table. So we instead use the head LModule. This acts
# like CompoundExpression except it removes variables. (Note that, as in Mma, if
# local vars occur in the returned expression, they will be created again.) A
# cleaner way would be to use CompundExpression, and the Temporary attribute.
# We, like Mma, make new local variable names each time the module is
# evaluated [Broken!]. But, we could obviously store data to make the second call more
# efficient.

# Older comment.
# This is not good enough. It will fail for nested calls to a Module. [Update: see #162]
# We can revert to generating new syms each time it is entered. But, better to <--- we are doing this ?!
# store the replacements and positions so that the entire Module is
# not traversed each time and replace new symbols on each call.
# Or, push values onto a stack on entry and pop on exit.

function localize_module!(mx::Mxpr)
    length(mx) != 2 && @error("Module: Module called with ", length(mx), " arguments, 2 arguments are expected")
    (locvars,body) = (mx[1],mx[2])
    (is_Mxpr(locvars) && symname(mhead(locvars)) == :List) ||
    symerror("Module: Local variable specification $locvars is not a list")
#    body = is_Mxpr(body) && symname(mhead(body)) == :CompoundExpression ? body : mxpr(:CompoundExpression,Null,body)
    body = is_Mxpr(body, :CompoundExpression) ? body : mxpr(:CompoundExpression,Null,body)
    lvtab = Dict{Symbol,SJSym}()
    setlines = []
    for v in margs(locvars)
        if is_Mxpr(v,:Set)
            vn = symname(v[1])
            locs = get_localized_symbol(vn)
            lvtab[vn] = locs
            push!(setlines, mxpr(:Set,locs,v[2]))
        else
            vn = symname(v)
            lvtab[vn] = get_localized_symbol(vn)
        end
    end
    body = substlocalvars!(body,lvtab)
    for setline in setlines
        pushfirst!(margs(body), setline)  # These lines will set the initial values
    end
    pushfirst!(margs(body), mxpr(:Clear,collect(values(lvtab))...)) # first thing is clear existing local vars. Not necessary ?
    return mxpr(:LModule, body)  # we need this, for the moment, to remove the temporary variables. Better to mark them
end

substlocalvars!(el,lvtab) = is_Mxpr(el) ? mxpr(substlocalvars!(mhead(el),lvtab), [substlocalvars!(x,lvtab) for x in margs(el)]...) :
     is_SJSym(el) && haskey(lvtab, symname(el)) ? lvtab[symname(el)] : el


#### Module

@sjdoc Module "
Module creates a lexical scope block for variables. Warning, this is broken
in the sense that nested calls to a Module are not supported.
"
@sjexamp( Module,
         ("ClearAll(f,a)",""),
         ("f(x_) := Module([a],(a=1, a+x))","","This module has local variable 'a'"),
         ("f(3)","4"),
         ("a","a","The global variable 'a' is not affected."))

@mkapprule Module  :nargs => 1:2

# The following two are called if Module occurs outside a Set expression
@headdispatch function do_Module(mx::Mxpr, vars::Mxpr{:List}, body::Mxpr{:CompoundExpression})
    localize_module!(mx)
end

@headdispatch function do_Module(mx::Mxpr, vars::Mxpr{:List}, body)
    localize_module!(mxprcf(:Module,vars,mxprcf(:CompoundExpression, body)))
end

# localizing is done above during setting the rule.
# LModule is "localized module"
# This is a quick way to implement Modules
# The localization happens when they are set and they are
# transformed into LModules. The LModule is evaluated here
# and local syms are removed afterwards.
#
# TODO: Its probably better to have an apprule for Module which
# does the conversion to LModule, this is more robust than doing
# it during Set and SetDelay... and then later, an even better
# implementation.
@builtin function apprules(mx::Mxpr{:LModule})
    body = mx[1]
    vars = margs(body[1])
    local res
    try
        res = doeval(body)
    finally
        for v in vars
            delete_sym(v)
        end
    end
    is_Mxpr(res, :Return) && return unwrap_return(res)
    return res
end

#### Block

@sjdoc Block """
    Block([x, y = y0, ...], body)

evaluates `body` with the values and definitions of `x`, `y`, ... cleared, and `y` set to `y0`,
and restores them afterwards. Unlike `Module`, `Block` localizes values, not names: functions
called from `body` see the local values. The initial values `y0` are evaluated before the
values are cleared.
"""
@sjexamp( Block,
         ("ClearAll(a, i)",""),
         ("a := i^2",""),
         ("i = 3",""),
         ("Block([i = 5], a)", "25"),
         ("a", "9"))

@mkapprule Block :nargs => 2

# The parts of a symbol's data that `Block` saves and restores
const BLOCK_FIELDS = (:downvalues, :upvalues, :cdownvalues, :cupvalues, :ldownvalues,
                      :cldownvalues, :ldvindex, :definition)

@doap function Block(vars::Mxpr{:List}, body)
    syms = SJSym[]
    inits = Any[]
    for v in margs(vars)
        if is_Mxpr(v, :Set) && length(v) == 2 && isa(v[1], SJSym)
            push!(syms, v[1])
            push!(inits, doeval(v[2]))
        elseif isa(v, SJSym)
            push!(syms, v)
            push!(inits, nothing)
        else
            @symwarn("Block: local variable specification $(wrapout(v)) is not a symbol or an assignment to a symbol")
            return mx
        end
    end
    saved = map(syms) do s
        ss = getssym(s)
        (ss.val[1], map(f -> getfield(ss, f), BLOCK_FIELDS))
    end
    local res
    try
        for (s, init) in zip(syms, inits)
            ss = getssym(s)
            ss.downvalues = newdownvalues()
            ss.upvalues = newdownvalues()
            ss.cdownvalues = newdownvalues()
            ss.cupvalues = newdownvalues()
            ss.ldownvalues = newdownvalues()
            ss.cldownvalues = newdownvalues()
            ss.ldvindex = Dict{Any,Int}()
            ss.definition = NullMxpr
            setsymval(ss, init === nothing ? s : init)
        end
        res = doeval(body)
    finally
        for (s, (val, fields)) in zip(syms, saved)
            ss = getssym(s)
            for (f, x) in zip(BLOCK_FIELDS, fields)
                setfield!(ss, f, x)
            end
            setsymval(ss, val)   # also updates the age, so cached results are recomputed
        end
    end
    # The result was evaluated with the local values. Mark it unevaluated, so that it is evaluated
    # again with the restored values, as in Mma: `Block([f], f(1))` gives `f(1)` evaluated outside.
    deepunsetfixed!(res)
end

deepunsetfixed!(x) = x
function deepunsetfixed!(mx::Mxpr)
    unsetfixed(mx)
    foreach(deepunsetfixed!, margs(mx))
    mx
end

#### With

@sjdoc With "
    With([x = x0, y = y0, ...], body)

evaluates `x0`, `y0`, ..., replaces each occurrence of `x`, `y`, ... in the unevaluated `body`
by its value, and evaluates the result. `x := x0` replaces `x` by `x0` unevaluated. The names
are constants, not variables: `With` assigns nothing. A name is not replaced inside a
`Function`, `Module` or `With` in `body` that binds the same name.
"
@sjexamp( With,
         ("ClearAll(b)",""),
         ("With([b = 2], b + 1)","3"),
         ("b","b","b has no value."))

@mkapprule With  :nargs => 2

@doap function With(vars::Mxpr{:List}, body)
    n = length(vars)
    names = Vector{Symbol}(undef, n)
    vals = Vector{Any}(undef, n)
    for (i, v) in enumerate(margs(vars))
        if (is_Mxpr(v, :Set) || is_Mxpr(v, :SetDelayed)) && length(v) == 2 && isa(v[1], Symbol)
            names[i] = v[1]
            vals[i] = is_Mxpr(v, :Set) ? doeval(v[2]) : v[2]
            is_unwinding() && return mx
        else
            symerror("With: local specification $v is not of the form x = val or x := val")
        end
    end
    doeval(substcopy(body, MState(vals, names)))
end
