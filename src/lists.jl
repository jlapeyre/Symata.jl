using DataStructures

### List

# TODO. Find where rules for List are put this doc there.
@sjdoc List """
    [e1, e2, ...],  List(e1, e2, ...)

creates a list. Lists are printed delimited by square brackets. The head
of the internal form is `List`.
"""

### Args

@sjdoc Args """
    Args(ex)

replace the `Head` of expression `ex` with `List`.

`Args(ex)` is equivalent to `Apply(List,ex)`.

    Args(pyobj::Py)

return the arguments of the sympy expression `pyobj`.
"""
@mkapprule Args :nargs => 1
@doap Args(ex::Mxpr) = MList(copy(margs(ex)))

### First

@mkapprule First :nargs => 1
@doap First(x::Mxpr) = isempty(x) ? mx : x[1]
@doap First(x) = mx

### Join

@mkapprule Join

@sjdoc Join """
    Join(expr1, expr2, ...)

concatenate arguments of expressions with the same `Head`, returning an expression with the same `Head`.
"""

@doap function Join(args::Mxpr...)
    h = mhead(args[1])
    all(x -> mhead(x) == h, args) || return mx    # all heads must be the same
    nargs = newargs()
    foreach( x -> append!(nargs,margs(x)), args)
    mxpra(mhead(args[1]),nargs)
end

### Append, Prepend, AppendTo, PrependTo

@mkapprule Append :nargs => 2  """
    Append(expr, e)

a copy of `expr` with `e` added at the end.
"""
@doap Append(x::Mxpr, e) = (a = copy(margs(x)); push!(a, e); mxpra(mhead(x), a))

@mkapprule Prepend :nargs => 2  """
    Prepend(expr, e)

a copy of `expr` with `e` added at the beginning.
"""
@doap Prepend(x::Mxpr, e) = (a = copy(margs(x)); pushfirst!(a, e); mxpra(mhead(x), a))

@mkapprule AppendTo :nargs => 2  """
    AppendTo(s, e)

set `s` to `Append(s, e)` and return the new value. The old value is not modified.
"""
@doap AppendTo(s::SJSym, e) = appendto(mx, :Append, s, e)

@mkapprule PrependTo :nargs => 2  """
    PrependTo(s, e)

set `s` to `Prepend(s, e)` and return the new value.
"""
@doap PrependTo(s::SJSym, e) = appendto(mx, :Prepend, s, e)

function appendto(mx, h, s, e)
    val = symval(s)
    if ! isa(val, Mxpr)
        @symwarn("$(mhead(mx)): $s has no value that is an expression")
        return mx
    end
    warncheckprotect(s) || return mx
    new = doeval(mxpr(h, val, e))
    setsymval(s, new)
    new
end

### Rest

@mkapprule Rest :nargs => 1

@doap function Rest(x::Mxpr)
    isempty(x) && return mx
    nargs = newargs(length(x)-1)
    for i in 1:length(nargs)
        nargs[i] = deepcopy(x[i+1])
    end
    mxpra(mhead(x),nargs)
end

@doap Rest(x) = mx

### Most

@mkapprule Most :nargs => 1

@doap function Most(x::Mxpr)
    isempty(x) && return mx
    nargs = newargs(length(x)-1)
    for i in 1:length(nargs)
        nargs[i] = deepcopy(x[i])
    end
    mxpra(mhead(x),nargs)
end

@doap Most(x) = mx

### Last

@mkapprule Last :nargs => 1:2

@doap function Last(x::Mxpr)
    isempty(x) && return mx  # FIXME add warning
    x[end]
end

@doap function Last(x::Mxpr,default)
    isempty(x) && return doeval(default)  # Last has Attribute HoldRest
    x[end]
end


### Fold

@mkapprule Fold :nargs => 2:3

@sjdoc Fold """
    Fold(f,x,[a,b,c,...])

return  `f(f(f(x,a),b),c)...`

    Fold(f,lst)

return  `f(First(lst),Rest(lst))`.

`f` may be a `Symbol`, or a function, or Julia function. Pure functions are not yet implemented.
"""

@mkapprule FoldList :nargs => 2:3

for head in (:Fold, :FoldList)
    fl = (head == :FoldList)
@eval begin
    @doap function ($head)(f, x, lst::Mxpr)
                local res
                n = length(lst)
                n == 0 && return x
                $(fl ? :(nargs = newargs(n+1)) : nothing)
                $(fl ? :(nargs[1] = x) : nothing)
                if isa(f,Function)
                    res = doeval(Base.invokelatest(f,x,lst[1]))
                    $(fl ? :(nargs[2] = res) : nothing)
                    for i in 2:n
                        res = invokelatest(f,res,lst[i])
                        $(fl ? :(nargs[i+1] = res) : nothing)
                    end
                else
                    res = doeval(mxpr(f,x,lst[1]))
                    $(fl ? :(nargs[2] = res) : nothing)
                    for i in 2:n
                        res = doeval(mxpr(f,res,lst[i]))
                        $(fl ? :(nargs[i+1] = res) : nothing)
                    end
                end
                $(fl ? :(mxpra(mhead(lst), nargs)) : :( res ))
         end

   @doap function ($head)(f,lst::Mxpr)
           isempty(lst) && return mx
           mxpr($(QuoteNode(head)), f, lst[1], mxpr(mhead(lst),lst[2:end]))
         end
end
end

@mkapprule Nest :nargs => 3
@mkapprule NestList :nargs => 3

## FIXME: Using invokelatest makes a typical call 10x slower.
## But, it seems we have to do this in v0.6

for head in (:Nest, :NestList)
    nl = (head == :NestList)
@eval begin
    @doap function ($head)(f, x, n::Integer)
                local res
                n == 0 && return $(nl ? :(mxpr(:List,x)) : :(x))
                $(nl ? :(nargs = newargs(n+1)) : nothing)
                $(nl ? :(nargs[1] = x) : nothing)
                if isa(f,Function)
                    res = doeval(Base.invokelatest(f,x))
                    $(nl ? :(nargs[2] = res) : nothing)
                    for i in 2:n
                        res = invokelatest(f,res)
                        $(nl ? :(nargs[i+1] = res) : nothing)
                    end
                else
                    res = doeval(mxpr(f,x))
                    $(nl ? :(nargs[2] = res) : nothing)
                    for i in 2:n
                        res = doeval(mxpr(f,res))
                        $(nl ? :(nargs[i+1] = res) : nothing)
                    end
                end
                $(nl ? :(mxpra(:List, nargs)) : :( res ))
         end
end
end

### NestWhile, NestWhileList

@sjdoc NestWhile """
    NestWhile(f, expr, test)

apply `f` to `expr` repeatedly until `test` applied to the result no longer gives `True`.
`test` is applied to `expr` first, so if it does not give `True`, the result is `expr`.

    NestWhile(f, expr, test, m)

give the `m` most recent results as arguments to `test`. `test` is not applied until there
are `m` results. `m` may be `All` or `[mmin, m]`: start testing when there are `mmin`
results and give at most `m` of them.

    NestWhile(f, expr, test, m, max)

apply `f` at most `max` times.

    NestWhile(f, expr, test, m, max, n)

apply `f` `n` more times after the loop stops. If `n` is negative, return the result from
`-n` steps before the end.
"""

@sjdoc NestWhileList """
    NestWhileList(f, expr, test, m, max, n)

as `NestWhile`, but return the list of all results, starting with `expr`. Arguments after
`test` are optional. A negative `n` drops the last `-n` results.
"""

@mkapprule NestWhile :nargs => 3:6
@mkapprule NestWhileList :nargs => 3:6

nw_apply(f::Function, args...) = doeval(Base.invokelatest(f, args...))
nw_apply(f, args...) = doeval(mxpr(f, args...))

# Parse the `m` argument of NestWhile into (mmin, m). Return `nothing` if it is not valid.
nw_mspec(m::Integer) = m >= 0 ? (Int(m), Int(m)) : nothing
nw_mspec(m::Symbol) = m === :All ? (1, typemax(Int)) : nothing
function nw_mspec(m::Mxpr)
    if is_Mxpr(m, :List) && length(m) == 2 && isa(m[1], Integer) && m[1] >= 0
        (m[2] == Infinity || m[2] === :All) && return (Int(m[1]), typemax(Int))
        isa(m[2], Integer) && m[2] >= 1 && return (Int(m[1]), Int(m[2]))
    end
    nothing
end
nw_mspec(m) = nothing

nw_max(x::Integer) = x >= 0 ? Int(x) : nothing
nw_max(x) = x == Infinity ? typemax(Int) : nothing

for head in (:NestWhile, :NestWhileList)
    islist = head == :NestWhileList
@eval begin
    @doap ($head)(f, x, test) = nestwhile(mx, f, x, test, 1, 1, typemax(Int), 0, $islist)
    @doap function ($head)(f, x, test, m, max = Infinity, n::Integer = 0)
        ms = nw_mspec(m)
        mmax = nw_max(max)
        (ms === nothing || mmax === nothing) && return mx
        nestwhile(mx, f, x, test, ms..., mmax, Int(n), $islist)
    end
end
end

function nestwhile(mx, f, x, test, mmin, m, maxit, n, islist)
    results = Any[x]
    keep = max(m, 1 - min(n, 0))
    count = 0
    while count < maxit
        nres = length(results)
        if nres >= mmin
            k = min(m, nres)
            nw_apply(test, results[end-k+1:end]...) === true || break
            is_unwinding() && return mx
        end
        push!(results, nw_apply(f, results[end]))
        is_unwinding() && return mx
        count += 1
        # NestWhile needs only the most recent results
        if ! islist && keep < typemax(Int) && length(results) > 2 * (keep + 64)
            deleteat!(results, 1:length(results) - keep)
        end
    end
    for _ in 1:n
        push!(results, nw_apply(f, results[end]))
        is_unwinding() && return mx
    end
    if n < 0
        islist || return -n < length(results) ? results[end+n] : results[1]
        resize!(results, max(0, length(results) + n))
    end
    islist ? mxpra(:List, results) : results[end]
end

### FixedPoint, FixedPointList

@sjdoc FixedPoint """
    FixedPoint(f, expr)

apply `f` to `expr` repeatedly until the result no longer changes (two successive results
are `SameQ`).

    FixedPoint(f, expr, n)

apply `f` at most `n` times.

The option `SameTest -> test` stops when `test` applied to two successive results gives `True`.
"""

@sjdoc FixedPointList """
    FixedPointList(f, expr, n)

as `FixedPoint`, but return the list of all results, starting with `expr`. The last two
elements are the two results that compared equal. `n` and `SameTest -> test` are optional.
"""

@mkapprule FixedPoint :nargs => 2:4
@mkapprule FixedPointList :nargs => 2:4

for head in (:FixedPoint, :FixedPointList)
    islist = head == :FixedPointList
@eval begin
    @doap function ($head)(f, x, args...)
        maxit = typemax(Int)
        test = nothing
        for (i, a) in enumerate(args)
            if is_Mxpr(a, :Rule) && length(a) == 2 && a[1] === :SameTest
                test = a[2]
            elseif i == 1 && (m = nw_max(a)) !== nothing
                maxit = m
            else
                return mx
            end
        end
        fixedpoint(mx, f, x, maxit, test, $islist)
    end
end
end

function fixedpoint(mx, f, x, maxit, test, islist)
    results = Any[x]
    prev = x
    for _ in 1:maxit
        res = nw_apply(f, prev)
        is_unwinding() && return mx
        islist && push!(results, res)
        done = test === nothing ? sameq(prev, res) : nw_apply(test, prev, res) === true
        is_unwinding() && return mx
        prev = res
        done && break
    end
    islist ? mxpra(:List, results) : prev
end

### Differences

@sjdoc Differences """
    Differences(list)

return the successive differences of the elements of `list`, `[b - a, c - b, ...]`.

    Differences(list, n)

return the `n`-th differences.
"""

@mkapprule Differences :nargs => 1:2

@doap Differences(l::Mxpr) = is_Mxpr(l, :List) ? differences(l) : mx
@doap function Differences(l::Mxpr, n::Integer)
    is_Mxpr(l, :List) && n >= 0 || return mx
    for _ in 1:n
        l = differences(l)
    end
    l
end

differences(l) = MListA(Any[doeval(mxpr(:Plus, l[i+1], mxpr(:Times, -1, l[i]))) for i in 1:length(l)-1])

### Array

@sjdoc Array """
    Array(f, n)

return the list `[f(1), ..., f(n)]`.

    Array(f, n, r)

return the list `[f(r), ..., f(r + n - 1)]`.

    Array(f, n, [a, b])

return a list of `n` elements `f(v)`, with `v` taking equally spaced values from `a` to `b`.

    Array(f, [n1, n2, ...])

return a nested list of dimensions `[n1, n2, ...]` with elements `f(i1, i2, ...)`. The third
argument may be an origin `r` for all indices, or a list of origins or ranges `[a, b]`, one
for each dimension.
"""

@mkapprule Array :nargs => 2:3

# The values one index takes: from origin r, or n values from a to b.
array_index_values(n, r::Integer) = Any[r + k for k in 0:n-1]
function array_index_values(n, ab::Mxpr)
    is_Mxpr(ab, :List) && length(ab) == 2 || return nothing
    a, b = ab[1], ab[2]
    n == 1 && return Any[a]
    step = doeval(mxpr(:Times, mxpr(:Plus, b, mxpr(:Times, -1, a)), mxpr(:Power, n - 1, -1)))
    Any[doeval(mxpr(:Plus, a, mxpr(:Times, k, step))) for k in 0:n-1]
end
array_index_values(n, x) = nothing

array_dims(n::Integer) = n >= 0 ? [Int(n)] : nothing
array_dims(l::Mxpr) =
    is_Mxpr(l, :List) && all(x -> isa(x, Integer) && x >= 0, margs(l)) ? Int[margs(l)...] : nothing
array_dims(x) = nothing

@doap Array(f, dims) = do_Array(mx, f, dims, 1)

@doap function Array(f, dims, origin)
    ds = array_dims(dims)
    ds === nothing && return mx
    origins = if isa(dims, Integer) || ! is_Mxpr(origin, :List)
        fill(origin, length(ds))
    else
        length(origin) == length(ds) || return mx
        margs(origin)
    end
    vals = [array_index_values(ds[d], origins[d]) for d in eachindex(ds)]
    any(isnothing, vals) && return mx
    array_build(f, vals, 1, Vector{Any}(undef, length(ds)))
end

function array_build(f, vals, d, idx)
    d > length(vals) && return nw_apply(f, idx...)
    args = newargs(length(vals[d]))
    for (i, v) in enumerate(vals[d])
        idx[d] = v
        args[i] = array_build(f, vals, d + 1, idx)
    end
    mxpra(:List, args)
end

### Range

@sjdoc Range """
    Range(n)

return the `List` of integers from `1` through `n`.

    Range(n1,n2)

return the `List` of numbers from `n1` through `n2`.

    Range(n1,n2,di)

return the `List` of numbers from `n1` through `n2` in steps of `di`.
`di` may be negative. Floats and some symbolic arguments are supported.

Similar `Lists` can be created by importing Julia `Array`s with `Unpack(:([1.0:10^5]))`.
This uses embedded Julia to create a typed `Array` and then unpacks it to a List.
"""

# Need to check for uprules for free symbols
@builtin function apprules(mx::Mxpr{:Range})
    iter = make_sjitera(margs(mx))
    args = do_Range(iter)
    r = mxpra(:List,args)
    setfixed(r)
    setcanon(r)
    mergesyms(r,:nothing)  # not correct if we have symbols.
    return r
end

function do_Range(iter::SJIterA1)  # iter is parameterized, so we hope type of n is inferred.
    n = iter.num_iters
    args = newargs(n);
    _do_Range_fill(args,n,typeof(iter.imax))
    return args
end

function _do_Range_fill(args, n, ::Type{Int})
    copyto!(args,1:n)
  # @inbounds @simd for i in 1:n
  #                    args[i] = i
  #                 end
    return args
end

function _do_Range_fill(args, n, ::Type{T}) where T<:Real
#    j = one(T)
    n1 = one(T)
    n2 = convert(T,n)
    copyto!(args,n1:n2)
    # @inbounds for i in 1:n
    #    args[i] = j
    #    j += 1
    # end
    return args
end


# Fails for rationals. and counting is wrong
function do_Range(iter::SJIterA2{T,V}) where {T<:Real,V<:Real}
    nd = round(Int,mplus(iter.imax,-iter.imin) + 1)  # Try bug fix!
    if nd > 1
        args = newargs(iter.num_iters)
        @inbounds for i in 0:nd-1
            args[i+1] = mplus(i,iter.imin)  # Bug here, if iter.imin is not of type Int.
        end
    else  # Mma does not allow this second branch: eg Range(5,1) implies di = -1
        nd = -nd + 2
        args = newargs(iter.num_iters)
        @inbounds for i in zero(iter.imin):(nd - 1)
            args[i+1] = mplus(iter.imin, -i)
        end
    end
    return args
end

# Symbolic values
# FIXME. We don't record free symbols and check for upvalues.
# This is about as fast as Mma 3 (running on a somewhat slower cpu)
function do_Range(iter::SJIterA2)
    args = newargs(iter.num_iters)
    imin = iter.imin
    args[1] = imin
    s = imin
    if is_Mxpr(imin,:Plus)  # imin is a sum
        if is_Number(imin[1])  # number is always first in canon order.
            b = imin[1]  # extract number
            r = imin[2:end]  # the rest of the sum
            _do_Range_A2(args,b,r,iter.num_iters)
        else  # imin is a sum with no numbers, so we put a number in front
            sargs = margs(s)
            for i in 2:iter.num_iters
                args[i] = mxpr(:Plus,i-1,sargs...)
                setfixed(args[i])
            end
        end
    else  # imin is not a sum
        @inbounds for i in 2:iter.num_iters
            args[i] = mxpr(:Plus,i-1,s)
            setfixed(args[i])
        end
    end
    #  we don't handle counting down case.
    return args
end

function _do_Range_A2(args,b,r,n)
    @inbounds for i in 2:n
        args[i] = mxpr(:Plus,b+i-1,r...) # only a little slower than Mma if disable gc
        setfixed(args[i])
    end
    return args
end

# seems to be little penalty for mplus instead of +
function do_Range(iter::SJIterA3{T,V,W}) where {T<:Real,V<:Real,W<:Real}
    n = iter.num_iters
    args = newargs(n)
    if T <: AbstractFloat || W <: AbstractFloat
        # As in Mma, imin + k * di rather than adding di repeatedly, which accumulates errors.
        # A machine float step with exact (maybe BigInt) bounds gives machine floats, as in Mma.
        F = W <: AbstractFloat ? W : T
        (imin, di) = promote(convert(F, iter.imin), convert(F, iter.di))
        @inbounds for i in 1:n
            args[i] = imin + (i - 1) * di
        end
        return args
    end
    j = iter.imin
    @inbounds for i in 1:n
        args[i] = j
        j = mplus(j,iter.di)
    end
    return args
end

# Symbolic again
function do_Range(iter::SJIterA3)
    args = newargs(iter.num_iters)
    imin = iter.imin
    args[1] = imin
    s = imin
    if is_Number(iter.di)
        if true
            if is_Mxpr(imin,:Plus)
                if is_Number(imin[1])  # number is always first in canon order.
                    b = imin[1]        # extract number
                    r = imin[2:end]    # the rest of the sum
                    for i in 2:iter.num_iters
                        b = b + iter.di
                        if b == 0  # more efficient to move this branch out
                            if length(r) == 1
                                args[i] = r[1]
                            else
                                args[i] = mxpr(:Plus,r...)
                            end
                        else
                            args[i] = mxpr(:Plus,b,r...)
                        end
                        setfixed(args[i])
                    end
                else  # imin is a sum with no numbers, so we put a number in front
                    sargs = margs(s)
                    j = zero(iter.di)
                    for i in 2:iter.num_iters
                        j += iter.di
                        args[i] = mxpr(:Plus,j,sargs...)
                        setfixed(args[i])
                    end
                end
            else # imin is not a sum, so just create one
                j = zero(iter.di)
                @inbounds for i in 2:iter.num_iters
                    j += iter.di
                    args[i] = mxpr(:Plus,j,s)
                    setfixed(args[i])
                end
            end
        else  #  iter.di < 0
            error("unimplemented")
        end
    else # di is not a number
        error("unimplemented")
    end
    return args
end

# Some is implemented here that is not in the new Range yet
@builtin function apprules(mx::Mxpr{:OldRange})
    if length(mx) == 1
        n = mx[1]
        args = range_args1(n) # use function for optimization on type
    elseif length(mx) == 2
        n0 = mx[1] - 1
        n = mx[2]
        args = range_args2(n0,n)
    elseif length(mx) == 3
        n0 = mx[1]
        n = mx[2]
        di = mx[3]
        off = n > n0 ? 1 : -1
        args = range_args3(n0,n,di,off)
    else
        return mx
    end
    r = mxpra(:List,args)
    setfixed(r)
    setcanon(r)
    mergesyms(r,:nothing)
    return r
end

# separate functions are *essential* for type stability and efficiency.
function range_args1(n::T) where T<:Integer
    args = newargs(n);
    @inbounds for i in one(n):n
        args[i] = i
    end
    return args
end

function range_args1(n::T) where T<:AbstractFloat
    ni = floor(Int,n)
    args = newargs(ni);
    @inbounds for i in 1:ni
        args[i] = convert(T,i)
    end
    return args
end

function range_args2(n0,n)
    nd = n - n0
    args = newargs(nd);
    @inbounds for i in one(n0):nd
        args[i] = i+n0
    end
    return args
end

function range_args3(n0,n,di,off)
    args = newargs(div(n-n0+off,di));
    len = length(args) # cheap
    s = n0
    @inbounds for i in one(n0):len
        args[i] = s
        s += di
    end
    args
end

### ConstantArray

@sjdoc ConstantArray """
    ConstantArray(expr,n)

create a `List` of `n` copies of `expr`.
"""

# We take only attribute to be Protected. So expr is evaled already

@mkapprule ConstantArray

# function apprules(mx::Mxpr{:ConstantArray})
#     do_ConstantArray(mx,margs(mx)...)
# end
#do_ConstantArray(mx,args...) = mx

# The annotation for Number is needed, because deepcopy tries
# to do something very slow with numbers.
# Copying a small Mxpr is extremely slow
# 'c^2' is 200 times slower than Symbol 'c'.

@doap function ConstantArray(expr,n::Integer)
    _constantarray(expr,n)
end

function _constantarray(expr,n::Integer)
    nargs = newargs(n)
    @inbounds for i in 1:n
        nargs[i] = recursive_copy(expr)
    end
    mxpra(:List,nargs)
end

function _constantarray(expr::Mxpr,n::Integer)
    nargs = newargs(n)
     @inbounds for i in 1:n
        nargs[i] = setfixed(recursive_copy(expr))
     end
    mxpra(:List,nargs)
end

@doap function ConstantArray(expr,ns::Mxpr{:List})
    all(x->isa(x,Integer), margs(ns)) || return mx
    _constantarray(expr,reverse(margs(ns)))
end

function _constantarray(expr,ns::Array)
    isempty(ns) && return Null
    a = _constantarray(expr,ns[1])
    length(ns) == 1 && return a
    _constantarray(a,ns[2:end])
end

function _constantarray(expr::T,n::Integer) where T<:Union{Number,SJSym,String}
    nargs = newargs(n)
    fill!(nargs,expr)
    a = mxpra(:List,nargs)
    expr == :Nothing && return a
    setfixed(a)
end


### Nothing

# Nothing is removed where it appears in a List, but not from expressions with other Heads.
# This is too expensive to implement as a rule. Better to write special code in evaluation.jl

@mkapprule Nothing :nodefault => true

@sjdoc Nothing """
     Nothing(args...)

is replaced by `Nothing`.

Instances of `Nothing` as arguments to `List` are removed.

```
[a,b,Nothing,c] == [a,b,c].
```

`Nothing` is only removed from the arguments of expressions with `Head` `List`.
"""

@doap Nothing(args...) = :Nothing

### Keys

@sjdoc Keys """
    Keys(d)

returns a list of the keys in `Dict` `d`.
"""

@builtin apprules(mx::Mxpr{:Keys}) = do_keys(mx,mx[1])
do_keys(mx, d::AbstractDict) = mxpr(:List,collect(Any,keys(d))...)
do_keys(mx, x) = (@symwarn("Can't return keys of $x"); mx)

### Values

@sjdoc Values """
    Values(d)

return a list of the values in `Dict` `d`.
"""

@builtin apprules(mx::Mxpr{:Values}) = do_values(mx,mx[1])
do_values(mx, d::AbstractDict) = mxpr(:List,collect(Any,values(d))...)
do_values(mx, x) = (@symwarn("Can't return values of $mx"); mx)

### Splat

@mkapprule Splat :nargs => 1

@sjdoc Splat """
    Splat(expr)

equivalent to `Apply(Sequence, expr)`.

In a list of arguments `Splat(expr)` is replaced by the arguments of `expr`.

```
symata> f(a,b, Splat([c,d]))
 f(a,b, c, d)
```
"""

@doap Splat(x::Mxpr) = mxprcf(:Sequence, margs(x))
@doap Splat(x) = x

### Sort

@mkapprule Sort

@sjdoc Sort """
    Sort(expr)

sort the elements of `expr`. Symbols are sorted in the same order used for
the terms in `Plus` and `Times`, which ignores case first, so that `a < A < b < B`.

    Sort(list, p)

sort using the ordering function `p`: `x` comes before `y` if `p(x, y)` is `True`.
"""

# The order used by Sort. Symbols are in the same order as in Orderless
# expressions (a < A < b < B). Real numbers are compared by value. Lists are
# shorter first, then compared element by element.
@headdispatch sortless(x::Real, y::Real) = isless(x, y)
@headdispatch sortless(x::AbstractString, y::AbstractString) = isless(x, y)
@headdispatch sortless(x::SJSym, y::SJSym) = jsisless(x, y)
@headdispatch function sortless(x::ListT, y::ListT)
    length(x) != length(y) && return length(x) < length(y)
    for (a, b) in zip(margs(x), margs(y))
        sortless(a, b) && return true
        sortless(b, a) && return false
    end
    return false
end
@headdispatch sortless(x, y) = jslexless(x, y)

@doap Sort(expr::Mxpr{:List}) = mxpr(:List,sort(margs(expr), lt=sortless))
@doap Sort(a::AbstractArray) = sort(a)

# Sort(list, p): `x` goes before `y` if `p(x, y)` is `True`. `p` may be non-strict (`LessEqual`);
# Julia's sort needs a strict order, so `p(y, x)` must not also be `True`.
@doap function Sort(expr::Mxpr{:List}, p)
    before(x, y) = trueq(doeval(mxpr(p, x, y)))
    mxpr(:List, sort(margs(expr), lt = (x, y) -> before(x, y) && ! before(y, x)))
end

### OrderedQ

@sjdoc OrderedQ """
    OrderedQ(expr)

return `True` if the arguments of `expr` are in the order that `Sort` uses, `False` otherwise.

    OrderedQ(expr, p)

use the ordering function `p`: each pair of neighbors `x, y` must have `p(x, y)` give `True`.
"""

@mkapprule OrderedQ :nargs => 1:2

@doap OrderedQ(expr::Mxpr) = (a = margs(expr); all(i -> ! sortless(a[i+1], a[i]), 1:length(a)-1))
@doap OrderedQ(expr::Mxpr, p) = (a = margs(expr); all(i -> trueq(doeval(mxpr(p, a[i], a[i+1]))), 1:length(a)-1))

### Split

@sjdoc Split """
    Split(lst)

splits `lst` into runs of identical elements.

    Split(lst,test)

apply `test` to determine identical elements.
"""
@mkapprule Split

@doap function Split(lst::ListT)
    isempty(lst) && return MList()
    a = margs(lst)
    a0 = newargs()
    a1 = newargs()
    for i in 1:length(a)
        if length(a1) != 0 && a[i-1] != a[i]
            push!(a0, MList(a1))
            a1 = newargs()
        end
        push!(a1, a[i])
    end
    push!(a0,MList(a1))
    MList(a0)
end

@doap function Split(lst::ListT, test)
    isempty(lst) && return MList()
    a = margs(lst)
    a0 = newargs()
    a1 = newargs()
    for i in 1:length(a)
        if length(a1) != 0
            t = trueq(doeval(mxpr(test, a[i-1], a[i])))
            if ! t
                push!(a0, MList(a1))
                a1 = newargs()
            end
        end
        push!(a1, a[i])
    end
    push!(a0,MList(a1))
    MList(a0)
end


### Partition

@sjdoc Partition """
    Partition(list,n)

partitions `list` into lists of `n` elements.

    Partition(list,n,m)

partitions `list` into lists of `n` elements with offset `m`.

`Partition(list,n)` is equivalent to `Partition(list,n,n)`
"""
@mkapprule Partition :nargs => 2:3

@doap Partition(x::Mxpr, n::Integer) = partition(x,n,n)
@doap Partition(x::Mxpr, n::Integer, m::Integer) = partition(x,n,m)

function partition(x::Mxpr, n, m)
    m < 1 && symerror("Partition, m must be greater than zero")
    h = mhead(x)
    a = margs(x)
    na = newargs()
    i = 1
    while true
        na1 = newargs(n)
        if i + n - 1 > length(a) break end
        for j in 1:n
            na1[j] = a[i]
            i += 1
        end
        i -= (n - m)
        push!(na, mxpr(h,na1))
    end
    mxpra(h,na)
end

### Riffle

@mkapprule Riffle

## TODO: implement all features. document
@doap function Riffle(x::Mxpr{:List},ex)
    n = 2 * length(x)
    nargs = newargs(n)
    j = 0
    for i in 1:2:n
        j += 1
        nargs[i] = x[j]
        nargs[i+1] = ex
    end
    MListA(nargs)
end

@doap function Riffle(x::Mxpr{:List},ex::Mxpr{:List})
    nargs = newargs()
    j = 1
    n = length(ex)
    for i in 1:length(x)
        push!(nargs,x[i])
        push!(nargs,ex[j])
        j = j >= n ? 1 : j + 1
    end
    MListA(nargs)
end

### Pick

@sjdoc Pick """
    Pick(list, sel)

return the elements of `list` for which the corresponding element of `sel` is `True`.

    Pick(list, sel, patt)

return the elements of `list` for which the corresponding element of `sel` matches `patt`.
"""
@mkapprule Pick :nargs => 2:3

@doap Pick(lst::Mxpr, sel::Mxpr) = pick(mx, lst, sel, x -> x === true)
@doap function Pick(lst::Mxpr, sel::Mxpr, patt)
    jp = compile_pattern(patt)
    pick(mx, lst, sel, x -> cmatch(x, jp))
end

function pick(mx, lst, sel, keep)
    length(lst) == length(sel) || return mx
    nargs = newargs()
    for (a, s) in zip(margs(lst), margs(sel))
        keep(s) && push!(nargs, a)
    end
    mxpra(mhead(lst), nargs)
end

### Union

@mkapprule Union
@doap function Union(exprs::Mxpr...)
    isempty(exprs) && return mxpr(:List)
    if length(exprs) > 1 && is_Mxpr(exprs[end], :Rule) && exprs[end][1] === :SameTest
        test = exprs[end][2]
        return union_sametest(exprs[1:end-1], (x, y) -> trueq(doeval(mxpr(test, x, y))))
    end
    return mxpra(mhead(exprs[1]), sort!(union(map(margs, exprs)...), lt=sortless))
end

# Union(lists..., SameTest => test): the sorted elements, dropping each one that `test` finds
# the same as an element already kept.
function union_sametest(exprs, same)
    kept = newargs()
    for x in sort!(union(map(margs, exprs)...), lt=sortless)
        any(y -> same(y, x), kept) || push!(kept, x)
    end
    mxpra(mhead(exprs[1]), kept)
end

### Ordering

@mkapprule Ordering :nargs => 1:2 """
    Ordering(list)

return the positions of the elements of `list` in sorted order: `list[Ordering(list)]` is
`Sort(list)`.

    Ordering(list, n)

the first `n` positions, or the last `-n` if `n` is negative.
"""

@doap Ordering(lst::Mxpr) = MListA(Any[i for i in sortperm(margs(lst), lt=sortless)])
@doap function Ordering(lst::Mxpr, n::Integer)
    p = sortperm(margs(lst), lt=sortless)
    abs(n) <= length(p) || return mx
    MListA(Any[i for i in (n >= 0 ? p[1:n] : p[end+n+1:end])])
end

### Insert

@mkapprule Insert :nargs => 3 """
    Insert(list, elem, n)

insert `elem` at position `n` in `list`. If `n` is negative, the position counts from the end:
`Insert(list, elem, -1)` appends `elem`.
"""

@doap function Insert(lst::Mxpr, elem, n::Integer)
    len = length(lst)
    k = n > 0 ? n : len + n + 2   # the position of `elem` in the result
    1 <= k <= len + 1 || return mx
    nargs = copy(margs(lst))
    insert!(nargs, k, elem)
    mxpra(mhead(lst), nargs)
end

@mkapprule Intersection
@doap function Intersection(exprs::Mxpr...)
    isempty(exprs) && return mxpr(:List)
    return mxpra(mhead(exprs[1]), sort!(intersect(map(margs, exprs)...), lt=sortless))
end

@mkapprule Complement
@doap function Complement(exprs::Mxpr...)
    isempty(exprs) && return mxpr(:List)
    return mxpra(mhead(exprs[1]), sort!(setdiff(map(margs, exprs)...), lt=sortless))
end


### Thread

@sjdoc Thread """
    Thread(f(args))

threads `f` over any lists appearing in `args`.

    Thread(f(args),h)

threads `f` over any expressions with head `h`

    Thread(f(args),h,spec)

threads only over elements specified by the standard sequence specification `spec.
"""
@mkapprule Thread :nargs => 1:3

@doap Thread(x::Mxpr) = threadlistable(x)
@doap Thread(x::Mxpr,head) = threadlistable(x,head)

## TODO: generate this with a macro or something, there is a copy in evaluation.jl with :List hardcoded
function threadlistable(mx::Mxpr, head)
    pos = Array{Int}(undef, 0)      # should avoid this
    lenmx = length(mx)
    lenlist::Int = -1
    h = mhead(mx)
    @inbounds for i in 1:lenmx
        if is_Mxpr(mx[i],head)
            nlen = length(mx[i])
            if lenlist >= 0 && nlen != lenlist
                @symwarn("Thread: objects of unequal length in $(wrapout(mx)) cannot be combined")
                return mx
            end
            lenlist = nlen
            push!(pos,i)
        end
    end
    lenp = length(pos)
    lenp == 0 && return mx      # Nothing to do. return input array
    largs = newargs(lenlist)
    @inbounds for i in 1:lenlist
        nargs = newargs(lenmx)
        p = 1
        @inbounds for j in 1:lenmx
            if p <= lenp && pos[p] == j
                nargs[j] = mx[j][i]
                p += 1
            else
                nargs[j] = mx[j]
            end
        end
        largs[i] = mxpr(h,nargs)
    end
    nmx = mxpr(head,largs)
    return nmx
end

@doap function Thread(x::Mxpr,head,inspec)
    seqspec = sequencespec(inspec,length(x))
    threadlistable(x,head,seqspec)
end

threadlistable(x,head,s::SequenceAll) = threadlistable(x,head)
threadlistable(x,head,s::SequenceNone) = x  # copy ?

function threadlistable(mx, head, seqspec::SequenceSpec)
    pos = Array{Int}(undef, 0)      # should avoid this
    lenmx = length(mx)
    lenlist::Int = -1  # length of lists that we will thread over
    h = mhead(mx)
    (n1,n2,di) = seqiter(seqspec,lenmx)
    @inbounds for i in n1:di:n2
        if is_Mxpr(mx[i],head)
            nlen = length(mx[i])
            if lenlist >= 0 && nlen != lenlist
                @symwarn("Thread: objects of unequal length in $(wrapout(mx)) cannot be combined")
                return mx
            end
            lenlist = nlen
            push!(pos,i)
        end
    end
    lenp = length(pos)
    lenp == 0 && return mx      # Nothing to do. return input array
    largs = newargs(lenlist)
    @inbounds for i in 1:lenlist
        nargs = newargs(lenmx)
        p = 1
        @inbounds for j in 1:lenmx
            if p <= lenp && pos[p] == j
                nargs[j] = mx[j][i]
                p += 1
            else
                nargs[j] = mx[j]
            end
        end
        largs[i] = mxpr(h,nargs)
    end
    nmx = mxpr(head,largs)
    return nmx
end

### MapThread

@mkapprule MapThread nargs => 2  """
    MapThread(f,list)

threads `f` over lists in `list` and evaluates the result.
"""

@doap MapThread(f,x) = threadlistable(mxpr(f,margs(x)))

### Counts

@mkapprule Counts nargs => 1 """
    Counts(list)

return a dictionary of the number of times each distinct element of list
occurs.
"""

@doap function Counts(list::ListT)
    d = OrderedDict{Any,Int}()
    for el in list
        val = get!(d,el,0)
        d[el] = val + 1
    end
    return d
end

### Select

@mkapprule Select nargs => 1:3

@doap function Select(x::Mxpr, crit)
    nargs = newargs()
    for y in x
        if trueq(doeval(mxpr(crit,y))) push!(nargs, y) end
    end
    mxpra(mhead(x),nargs)
end

@doap function Select(x::Mxpr, crit, n::Integer)
    nargs = newargs()
    c = 1
    for y in x
        if trueq(doeval(mxpr(crit,y)))
            push!(nargs, y)
            c += 1
            c > n && break
        end
    end
    mxpra(mhead(x),nargs)
end

@curry_second Select
