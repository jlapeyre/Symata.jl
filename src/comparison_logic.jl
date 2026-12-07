### Sameq


@mkapprule SameQ  nodefault => true
@doap SameQ(args...) = sameq(args...)
## Mma does the following
@doap SameQ(x) = true
@doap SameQ() = true

### UnSameq

@mkapprule UnsameQ nargs => 2
@doap UnsameQ(x,y) = ! sameq(x,y)

sameq(x,y) = x === y

# Expressions are mutable, so `===` is identity. Compare them structurally.
function sameq(x::Mxpr, y::Mxpr)
    sameq(mhead(x), mhead(y)) || return false
    a, b = margs(x), margs(y)
    length(a) == length(b) || return false
    @inbounds for i in eachindex(a)
        sameq(a[i], b[i]) || return false
    end
    return true
end
# Numbers that are not bits types (BigInt inside Rational or Complex, etc.)
sameq(x::Number, y::Number) = typeof(x) === typeof(y) && x == y

# As in Mathematica, floats that differ in at most their last seven binary digits are the same.
function sameq(x::T, y::T) where T <: Union{Float64, BigFloat}
    x == y && return true
    (isfinite(x) && isfinite(y)) || return false
    abs(x - y) <= 128 * max(ulp(x), ulp(y))
end
sameq(x::Complex{T}, y::Complex{T}) where T <: Union{Float64, BigFloat} = sameq(real(x), real(y)) && sameq(imag(x), imag(y))
# Int and BigInt are the same integer, as in patterns
sameq(x::Integer, y::Integer) = x == y
sameq(x::Rational{<:Integer}, y::Rational{<:Integer}) = x == y
sameq(x::BigInt,y::BigInt) = (x == y)
sameq(x::String,y::String) = (x == y)
sameq(x) = true
sameq() = true

function sameq(args...)
    for i in 1:length(args)-1
        sameq(args[i],args[i+1]) || return false
    end
    true
end

struct Compare
    result
    known::Bool
end

### Equal

## TODO: Use Union{Nothing, T} here rather than struct
@mkapprule Equal
@doap function Equal(x,y)
    res = sjequal(x,y)
    res.known == false && return mx
    return res.result
end
@doap Equal() = true
@doap Equal(x) = true

# Equal(a, b, c, ...) is True if all adjacent pairs are equal, False if any pair is not.
@doap function Equal(x, y, z, rest...)
    args = margs(mx)
    allknown = true
    for i in 1:length(args)-1
        res = sjequal(args[i], args[i+1])
        if !res.known
            allknown = false
        elseif res.result == false
            return false
        end
    end
    allknown ? true : mx
end

function sjequal(x::Symbol,y)
    x == :Undefined && return Compare(:Undefined,true)
    x == y  && return Compare(true,true)
    res = sjequal_numeric(x, y)
    res === nothing || return res
    Compare(false,false)
end

function sjequal(x,y::Symbol)
    y == :Undefined && return Compare(:Undefined,true)
    x == y  && return Compare(true,true)
    res = sjequal_numeric(x, y)
    res === nothing || return res
    Compare(false,false)
end

function sjequal(x::Symbol,y::Symbol)
    (y == :Undefined || x == :Undefined) && return Compare(:Undefined,true)
    x == y  && return Compare(true,true)
    Compare(false,false)
end


sjequal(x::Real,y::Real) = (isinexact(x) || isinexact(y)) ? Compare(approxequal(x, y), true) : Compare(x == y, true)
sjequal(x::String,y::String) = Compare(x == y, true)

function sjequal(x,y)
    x == y  && return Compare(true,true)
    res = sjequal_numeric(x, y)
    res === nothing || return res
    Compare(false,false)
end

## Comparing approximate numbers. As in Mathematica, an approximate number equals another number,
## or a numeric quantity such as `Pi/2`, if they agree except in the last seven binary digits.

isinexact(x) = isa(x, AbstractFloat) || (isa(x, Complex) && isa(real(x), AbstractFloat))

function approxequal(x::Number, y::Number)
    x == y && return true
    (isfinite(x) && isfinite(y)) || return false
    abs(x - y) <= 128 * max(ulp(x), ulp(y))
end

# The spacing of approximate numbers near `x`, in its own precision: zero if `x` is exact.
ulp(x::AbstractFloat) = eps(x)
# `eps` of a BigFloat uses the global precision, not that of its argument.
ulp(x::BigFloat) = (iszero(x) || !isfinite(x)) ? big(0.0) : ldexp(big(1.0), Base.exponent(x) - precision(x) + 1)
ulp(x::Complex{<:AbstractFloat}) = max(eps(real(x)), eps(imag(x)))
ulp(x) = 0.0

# `nothing` unless one of `x` and `y` is an approximate number and the other is numeric.
function sjequal_numeric(x, y)
    (isinexact(x) || isinexact(y)) || return nothing
    (is_Numeric(x) && is_Numeric(y)) || return nothing
    nx = isinexact(x) ? x : numerical_value(x, y)
    ny = isinexact(y) ? y : numerical_value(y, x)
    (isa(nx, Number) && isa(ny, Number)) || return nothing
    Compare(approxequal(nx, ny), true)
end

# The numerical value of `x`, with the precision of the approximate number `y`.
function numerical_value(x, y)
    isa(real(y), BigFloat) || return doeval(mxpr(:N, x))
    doeval(mxpr(:N, x, ceil(Int, precision(real(y)) * log10(2))))
end

### Unequal

@mkapprule Unequal nargs => 2
@doap function Unequal(x,y)
    res = sjequal(x,y)
    res.known == false && return mx
    res.result == :Undefined && return :Undefined
    !(res.result)
end

### Less

## TODO: generate methods for Undefined using eval. Or find a better, more general solution

## In Mma, Less is nary
@mkapprule Less
@doap function Less(x,y)
    res = sjless(x,y)
    res.known == false && return mx
    res.result
end

## Mma does this
## TODO: use a macro to generate these. or otherwise organize this.
@doap Less() = true
@doap Less(x) = true
#@doap Less(args...) = mx

sjless(x::Real, y::Real) = Compare(x < y, true)
function sjless(x,y)
    Compare(false,false)
end

### LessEqual

## In Mma, Less is nary
@mkapprule LessEqual
@doap function LessEqual(x,y)
    res = sjlessequal(x,y)
    res.known == false && return mx
    res.result
end

sjlessequal(x::Real, y::Real) = Compare(x <= y, true)
function sjlessequal(x,y)
    Compare(false,false)
end

### Greater

@mkapprule Greater
@doap function Greater(x,y)
    res = sjgreater(x,y)
    res.known == false && return mx
    res.result
end

@doap Greater() = true
@doap Greater(x) = true

sjgreater(x::Real, y::Real) = Compare(x > y, true)
function sjgreater(x,y)
    Compare(false,false)
end

### GreaterEqual

@mkapprule GreaterEqual
@doap function GreaterEqual(x,y)
    res = sjgreaterequal(x,y)
    res.known == false && return mx
    res.result
end

sjgreaterequal(x::Real, y::Real) = Compare(x >= y, true)
function sjgreaterequal(x,y)
    Compare(false,false)
end

#### And

@builtin function apprules(mx::Mxpr{:And})
    args = margs(mx)
    length(args) == 0 && return true
    nargs = newargs()
    for arg in args
        arg = doeval(arg) # And has attribute HoldAll
        if is_Mxpr(arg, :Sequence)
            for a in margs(arg)
                a === false && return false
                a === true || push!(nargs, a)
            end
            continue
        end
        if isa(arg,Bool)
            arg == true && continue
            arg == false && return false
        end
        push!(nargs, arg)
    end
    length(nargs) == 1 && return nargs[1]
    mxpr(:And,nargs)
end

#### Or

@builtin function apprules(mx::Mxpr{:Or})
    args = margs(mx)
    length(args) == 0 && return false
    nargs = newargs()
    for arg in args
        arg = doeval(arg) # Or has attribute HoldAll
        if is_Mxpr(arg, :Sequence)
            for a in margs(arg)
                a === true && return true
                a === false || push!(nargs, a)
            end
            continue
        end
        if isa(arg,Bool)
            arg == true && return true
            arg == false && continue
        end
        push!(nargs, arg)
    end
    length(nargs) == 1 && return nargs[1]
    mxpr(:Or,nargs)
end

#### Not

@sjdoc Not """
    Not(expr)

return `False` if `expr` is `True`, and `True` if it is `False`.

`Not` reduces some very simple logical expressions and otherwise remains unevaluated. `Not(expr)` may also be entered `! expr`.
"""

@mkapprule Not nargs => 1

@doap Not(ex::Bool) = ex == true ? false : true

const comparison_negations  = Dict(
                               :<   =>  :>=,
                               :>   =>  :<=,
                               :<=  =>  :>,
                               :>=  =>  :<,
                               :(==)  =>  :!=,
                               :!=  =>  :(==)
                               )

@headdispatch function do_Not(mx::Mxpr,  ex::Mxpr{:Comparison})
    length(ex) == 3 && return mxpr(:Comparison, ex[1], comparison_negations[ex[2]], ex[3])
    return mx
end

for (a,b) in ( (:Less, :GreaterEqual), (:Greater, :LessEqual), (:Equal, :Unequal) )
    @eval begin
        @headdispatch function do_Not(mx::Mxpr, ex::Mxpr{$(QuoteNode(a))})
            length(ex) == 2 && return mxpr($(QuoteNode(b)), ex[1], ex[2])
            return mx
        end
        @headdispatch function do_Not(mx::Mxpr, ex::Mxpr{$(QuoteNode(b))})
            length(ex) == 2 && return mxpr($(QuoteNode(a)), ex[1], ex[2])
            return mx
        end
    end
end


### Comparison

@sjdoc Comparison """
    Comparison(expr1,c1,expr2,c2,expr3,...)

performs or represents a chain of comparisons. `Comparison` expressions are usually input and
displayed using infix notation.
"""

@sjexamp(Comparison,
         ("Clear(a,b,c)",""),
         ("a == a","true"),
         ("a == b","false"),
         ("a < b <= c","a < b <= c"),
         ("(a=1,b=2,c=2)","2"),
         ("a < b <= c","true"))


@mkapprule Comparison  nodefault => true

## Following may be a stopgap in transition to binary comparisons
@doap function Comparison(x,op,y)
    mxpr(comparison_translation[op],x,y)
end

# Mma does this a == a != b  --->  a == a && a != b,  and  a == a  -->  True
# Note: Mma 10, at least does this: a == a != b  ---> a != b, in disagreement with the above

# We convert expressions that are not already numbers to floating point numbers, if possible.
# But, not for == or ===.
# We then use these approximations for comparison.
# This gives correct results for Pi>0, Sqrt(2) > 0, etc.
function maybe_N(x,cmp)
    (cmp != :(==)) && (cmp != :(===)) && (! isa(x,Number)) && is_Numeric(x) ? doeval(do_N(x)) : x
end

# FIXME: Don't convert all chained comparisons to conjunctions
# But, Mma  does this a < b < c,  ie. does not always return conjunctions.
# This always returns conjunctions if more than one comparison remains
# after removing true comparisons.
function do_Comparison(mx::Mxpr,args...)
    len = length(args)
    nargs = newargs()
    for i in 2:2:len
        a = args[i-1]
        cmp = args[i]
        b = args[i+1]
        an = maybe_N(a,cmp)
        bn = maybe_N(b,cmp)
        res = _do_Comparison(an,cmp,bn)
        if isa(res, Bool)
            res == false && return res
            push!(nargs,res)
        else
            push!(nargs,(a,cmp,b))
        end
    end
    nargs1 = newargs()
    for i in 1:length(nargs)
        a = nargs[i]
        if a != true
            push!(nargs1, mxpr(:Comparison, a...))
        end
    end
    length(nargs1) == 1 && return nargs1[1]
    mxpr(:And, nargs1)
end

# This does:  1 < 2 < b  -->  1 < 2 < b
function old_do_Comparison(mx::Mxpr,args...)
    len = length(args)
    for i in 2:2:len
        a = args[i-1]
        cmp = args[i]
        b = args[i+1]
        res = _do_Comparison(a,cmp,b)
        res == false && return res
        res != true && return mx
    end
    return true
end

function do_Comparison(mx::Mxpr,a::T,comp::SJSym,b::V) where {T<:Number,V<:Number}
    _do_Comparison(a,comp,b)
end

@headdispatch function _do_Comparison(a::T, comp::SJSym, b::V) where {T<:Number, V<:Number}
    if comp == :<    # Test For loop shows this is much faster than evaling Expr
        return a < b
    elseif comp == :>
        return a > b
    elseif comp == :(==)
        return a == b
    elseif comp == :(>=)
        return a >= b
    elseif comp == :(<=)
        return a <= b
    elseif comp == :(!=)
        return a != b
    elseif comp == :(===)
        return a === b
    end
    eval(Expr(:comparison,a,comp,b)) # This will be slow.
end

## FIXME Uh this is just copied from above. This is required to disambiguate
# from the catchall below
@headdispatch function _do_Comparison(a::T, comp::SJSym, b::T) where T<:Number
    if comp == :<    # Test For loop shows this is much faster than evaling Expr
        return a < b
    elseif comp == :>
        return a > b
    elseif comp == :(==)
        return a == b
    elseif comp == :(>=)
        return a >= b
    elseif comp == :(<=)
        return a <= b
    elseif comp == :(!=)
        return a != b
    elseif comp == :(===)
        return a === b
    end
    eval(Expr(:comparison,a,comp,b)) # This will be slow.
end

# This catches some cases
@headdispatch function _do_Comparison(mx::Mxpr{:DirectedInfinity}, comp::SJSym, n::T) where T<: Number
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return nothing
end

@headdispatch function _do_Comparison(n::T, comp::SJSym, mx::Mxpr{:DirectedInfinity}) where T<: Number
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return nothing
end

# FIXME. duplicated code. Maybe Symata needs its own Boolean type, one that is not <: Number
@headdispatch function _do_Comparison(mx::Mxpr{:DirectedInfinity}, comp::SJSym, n::Bool)
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return nothing
end

@headdispatch function _do_Comparison(n::Bool, comp::SJSym, mx::Mxpr{:DirectedInfinity})
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return nothing
end


# a == a  --> True, etc.  for unbound a
#function _do_Comparison{T<:Union{Mxpr,SJSym,AbstractString,DataType}}(a::T,comp::SJSym,b::T)
@headdispatch function _do_Comparison(a::T,comp::SJSym,b::V) where {T<:Union{Mxpr,SJSym,AbstractString,DataType}, V<:Union{Mxpr,SJSym,AbstractString,DataType}}
    if comp == :(==)
        res = a == b
        res && return res
    elseif comp == :(!=)
        res = a == b
        res && return false
    elseif comp == :(>=)  # Julia says  :a <= :b because symbols are ordered lexicographically
        res = a == b      # We don't want this behavior
        res && return res
    elseif comp == :(<=)
        res = a == b
        res && return res
    elseif comp == :(===)
        return a === b
    end
    return nothing
end

# TODO: Try to find why the Unions don't work and condense these methods
@headdispatch function _do_Comparison(a::Mxpr,comp::SJSym,b::Mxpr)
    if comp == :(==)
        res = a == b
        res && return res
    elseif comp == :(!=)
        res = a == b
        res && return false
    elseif comp == :(===)
        return a === b
    end
    return nothing
end

@headdispatch function _do_Comparison(a::Mxpr,comp::SJSym,b::SJSym)
    if comp == :(==)
        res = a == b
        res && return res
    elseif comp == :(!=)
        res = a == b
        res && return false
    elseif comp == :(===)
        return a === b
    end
    return nothing
end

@headdispatch _do_Comparison(a::SJSym, comp::SJSym, b::T) where {T<:SJReal} = nothing
@headdispatch _do_Comparison(a::T, comp::SJSym, b::SJSym) where {T<:Union{Mxpr,AbstractString,DataType}} = nothing

@headdispatch function _do_Comparison(a::T, comp::SJSym, b::Mxpr) where T<:SJReal
    nothing
end

@headdispatch function _do_Comparison(a::Mxpr, comp::SJSym, b::T) where T<:SJReal
    nothing
end

@headdispatch function _do_Comparison(a::T, comp::SJSym, b::Bool) where T<:Number
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return false
end

@headdispatch function _do_Comparison(a::Bool, comp::SJSym, b::Bool)
    comp == :(==) && return a == b
    comp == :(!=) && return a != b
    comp == :(===) && return a == b
    return false
end

@headdispatch function _do_Comparison(a, comp::SJSym, b::Bool)
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return false
end

@headdispatch _do_Comparison(a::Qsym, comp::Symbol, b::Bool) = nothing
@headdispatch _do_Comparison(a::Qsym, comp::SJSym, b::T) where {T<:Number} = nothing

@headdispatch function _do_Comparison(a, comp::SJSym, b::T) where T<:Number
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return false
end

# Note the asymmetry between this and previous method.
# This one, at least, is correct. and catches 2 < b
@headdispatch function _do_Comparison(a::T, comp::SJSym, b::SJSym) where T<:Number
    comp == :(==) && return false
    comp == :(!=) && return true
    comp == :(===) && return false
    return nothing
end

# used this to search for bug
# _do_Comparison{T<:Number, V<:Mxpr}(mx::V, comp::SJSym, n::T) = false

# Fix bug in (a == b) != False in mxp_test.sj, and similar expressions
@headdispatch function  _do_Comparison(mx::V, comp, n::T) where {T<:Bool, V<:Mxpr}
    comp == :(!=) && return true
    return false
end

@headdispatch function  _do_Comparison(mx::V, comp, n::T) where {T<:Number, V<:Mxpr}
    if typeof(comp) != SJSym
        symerror("_do_Comparison: Comparing with $comp, of type ", typeof(comp))
    else
        symerror("_do_Comparison: (assert error) Got symbol $comp, when expecting non-symbol. mx : $mx, n : $n")
    end
end

@headdispatch _do_Comparison(a::Mxpr, comp::SJSym, b::String) = false

# function _do_Comparison(a::Bool, comp::SJSym, b::Bool)
#     comp == :(==) && return a == b
#     comp == :(!=) && return a != b
#     comp == :(===) && return a == b
#     return false  # I guess this is good
# end

# This is meant to be a catchall for any object.
# But, we should use try catch because == may not be defined.
# Currently, this catches qsym
# function _do_Comparison{T}(a::T, comp::SJSym, b::T)
#     comp == :(==) && return a == b ? true : nothing
#     comp == :(!=) && return a != b ? nothing : true
#     comp == :(===) && return a == b
#     return nothing
# end

# function _do_Comparison{T}(a::T, comp::SJSym, b::T)
#     comp == :(==) && return a == b ? true : nothing
#     comp == :(!=) && return a != b ? nothing : true
#     comp == :(===) && return a == b
#     return nothing
# end


# FIXME. We need >=, <= like this in several places
# Break them out into a function
# NB. Mma leaves  a < a unevaluated.
# This is probably good because a may be of a type for which there is no order
@headdispatch function _do_Comparison(a::T, comp::SJSym, b::T) where T<:Qsym
    (comp == :(==) || comp == :(>=) || comp == :(<=))  && return a == b ? true : nothing
    comp == :(!=) && return a == b ?  false : nothing
    comp == :(===) && return a == b
#    (comp == :(<) || comp == :(>)) && return a == b ? false : nothing
    return nothing
end

#_do_Comparison(a::Qsym, comp::Symbol, b::Bool) = nothing

# function _do_Comparison{T}(a::Qsym, comp::SJSym, b::T)
#     return nothing
# end

@headdispatch function _do_Comparison(args...)
    symerror("No comparison for args ", args)
end

## These allow converting values returned by sympy, although we could do it differently
@builtin apprules(mx::Mxpr{:<}) = mxpr(:Comparison,mx[1],:< ,mx[2])
