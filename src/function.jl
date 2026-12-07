@sjdoc Function """
    Function(x,body)

returns a function of a single variable.

    Function([x,y,...],body)

returns a function of multiple variables

    Function(params, body, attrs)

returns a function with attributes `attrs`, a symbol or a list, such as `HoldFirst` or `Listable`.

    Function(body)

returns a function whose arguments are `Slot(1)`, `Slot(2)`, ... in `body`. `SlotSequence(n)`
is the sequence of arguments from the `n`th on. With no slots, `Function(body)` returns
`body` for any arguments (Mma's `body &`).

Examples:
```
symata> Function(x,x^2)(3)
9

symata> Function([x,y],x+y)(3,4)
7
```
"""
# Handle Functions of a single, named, variable. Eg.
# Function(x,x^2)(3) --> 9
@headdispatch function do_GenHead(mx, f0::Mxpr{:Function})
    n = length(f0)
    n == 1 && return slotfunction(f0[1], mx)
    (n == 2 || n == 3) || symerror("Expected one, two or three arguments to `Function`")
    np = is_Mxpr(f0[1], :List) ? length(f0[1]) : 1
    if length(mx) < np
        @symwarn("Function: $(wrapout(f0)) needs $np arguments; called with $(length(mx))")
        return mx
    end
    dogenhead(f0[1], f0[2], mx)
end

# `Return(x)` in the body of a pure function returns `x` from the function. `Scan` exits when
# the function it applies returns this way, as in Mma; FUNCTION_RETURNED tells it.
const FUNCTION_RETURNED = Ref(false)
function function_return(res)
    is_Mxpr(res, :Return) || return res
    FUNCTION_RETURNED[] = true
    unwrap_return(res)
end

function slotfunction(body, mx)
    res = doeval(fillslots(body, margs(mx)))
    function_return(res)
end

# Replace `Slot(n)` and `SlotSequence(n)` in `ex` by the arguments `args`, except inside a
# nested `Function(body)`, whose slots are its own.
fillslots(ex, args) = ex
function fillslots(ex::Mxpr, args)
    h = mhead(ex)
    if h === :Slot && length(ex) <= 1
        n = length(ex) == 0 ? 1 : ex[1]
        isa(n, Integer) && 1 <= n <= length(args) && return args[n]
        return ex
    elseif h === :SlotSequence && length(ex) <= 1
        n = length(ex) == 0 ? 1 : ex[1]
        isa(n, Integer) && n >= 1 && return mxpra(:Sequence, n > length(args) ? newargs() : args[n:end])
        return ex
    elseif h === :Function && length(ex) == 1
        return ex
    end
    mxpra(fillslots(h, args), mapmargs(a -> fillslots(a, args), margs(ex)))
end

# Apply `Function(params, body)` to the arguments of `mx`: substitute the arguments for the
# parameters in a copy of the body and evaluate it, as Mma does. No symbols are created.
# The arguments are already evaluated or not, according to the function's attributes.
# Return(x) in the body returns x from the function.
@headdispatch function dogenhead(var0, body, mx)
    isa(var0, Symbol) || return mx
    res = doeval(substcopy(body, MState(Any[mx[1]], Symbol[var0])))
    return function_return(res)
end

@headdispatch function dogenhead(vars0::ListT, body, mx)
    np = length(vars0)
    names = Vector{Symbol}(undef, np)
    for i in 1:np
        v = vars0[i]
        isa(v, Symbol) || return mx
        names[i] = v
    end
    res = doeval(substcopy(body, MState(Any[mx[i] for i in 1:np], names)))
    return function_return(res)
end
