using Primes

# Divide and multiply integers and rationals
# like a CAS does. Always return exact result (no floats).
# Return Int if possible. We want to avoid infection Rationals
# and putting explicit conversions everywhere. Examples:

#  12/6 --> 2, not 2.0
#  13/6 --> 13//6
#  (13//6) * 6 --> 13
rat_to_int(r::Rational{T}) where {T<:Integer} = r.den == 1 ? r.num : r

@doc """
    mmul(x,y), mpow(x,y), mplus(x,y), mminus(x), mdiv(x,y)
arithmetic functions for Symata. These are similar to `*`, `^`, `+`, etc. in Julia. But there are important differences.

- rational numbers with denominator equal to `1` are converted to an integer type.
- complex numbers with imaginary part equal to zero are converted to a real type.
- for symbolic arguments, or mixed symbolic-numeric arguments a symata expression of type `Mxpr` is constructed.
- integer factors are extracted from roots. (overzealously at the moment).
""" arithmetic

@doc (@doc arithmetic) mmul
@doc (@doc arithmetic) mplus
@doc (@doc arithmetic) mpow
@doc (@doc arithmetic) mdiv
@doc (@doc arithmetic) mminus

## Exact arithmetic does not overflow: a result too large for `Int` is a `BigInt`, as in Mma.
## A `BigInt` result that fits in `Int` becomes an `Int`, unless `BigIntInput(True)`.
## No exceptions are used: `Int` and `Rational{Int}` operations use the overflow-reporting
## intrinsics, and fall back to `Int128`, where a sum or product of two of them cannot overflow.

const SmallExact = Union{Int, Rational{Int}, Complex{Int}}
const ExactNumber = Union{Integer, Rational, Complex{<:Integer}, Complex{<:Rational}}

_fitsint(x::Integer) = typemin(Int) <= x <= typemax(Int)

# Return the narrowest of Int, Rational{Int}, Complex{Int}, ... that holds `x`.
# An Int128 that does not fit becomes a BigInt.
_narrow(x) = x
_narrow(x::BigInt) = _fitsint(x) ? Int(x) : x
_narrow(x::Int128) = _fitsint(x) ? Int(x) : BigInt(x)
_narrow(x::Rational{BigInt}) = (_fitsint(x.num) && _fitsint(x.den)) ? Rational{Int}(x) : x
_narrow(x::Rational{Int128}) = (_fitsint(x.num) && _fitsint(x.den)) ? Rational{Int}(x) : Rational{BigInt}(x)
function _narrow(x::Complex{<:Union{BigInt,Int128,Rational{BigInt},Rational{Int128}}})
    r, i = _narrow(real(x)), _narrow(imag(x))
    if r isa Union{Int,Rational{Int}} && i isa Union{Int,Rational{Int}}
        return typeof(r) === typeof(i) ? Complex(r, i) : Complex{Rational{Int}}(r, i)
    end
    Complex(_tobig(r), _tobig(i))
end
_narrowbig(x) = bigintinput() ? x : _narrow(x)

# A rational with denominator 1 is an integer.
_ratsimp(x) = x
_ratsimp(r::Rational) = r.den == 1 ? r.num : r
function _ratsimp(z::Complex{<:Rational})
    (z.re.den == 1 && z.im.den == 1) ? Complex(z.re.num, z.im.num) : z
end

_toint128(x::Int) = Int128(x)
_toint128(x::Rational{Int}) = Rational{Int128}(x)

_tobig(x::Integer) = BigInt(x)
_tobig(x::Rational) = Rational{BigInt}(x)
_tobig(x::Complex{<:Integer}) = Complex{BigInt}(x)
_tobig(x::Complex{<:Rational}) = Complex{Rational{BigInt}}(x)
_tobig(x) = x

_isbig(x) = false
_isbig(x::Union{BigInt, Rational{BigInt}, Complex{BigInt}, Complex{Rational{BigInt}}}) = true

# |parts| < 2^31: a sum or product of two Complex{Int} cannot overflow.
_small31(x::Int) = -(1 << 31) < x < (1 << 31)
_small31(z::Complex{Int}) = _small31(z.re) && _small31(z.im)
_small31(x) = false

# At least one Complex{Int} (the method for SmallReal is below). Large ones are computed in
# BigInt: in Int128, (a + b*im)^2 with a = b = typemin(Int) overflows.
function _exactop(op, x::SmallExact, y::SmallExact)
    (_small31(x) && _small31(y)) && return op(x, y)
    _ratsimp(_narrow(op(_tobig(x), _tobig(y))))
end

# Rational{Int} sums and products in Int, as in Base, but returning `nothing` on overflow
# (Base throws). Int128 is the fallback: its gcd is several times slower.
function _ratop(::typeof(+), x::Rational{Int}, y::Rational{Int})
    xd, yd = Base.divgcd(x.den, y.den)
    n1, o1 = Base.mul_with_overflow(x.num, yd)
    n2, o2 = Base.mul_with_overflow(y.num, xd)
    n, o3 = Base.add_with_overflow(n1, n2)
    d, o4 = Base.mul_with_overflow(x.den, yd)
    (o1 | o2 | o3 | o4) && return nothing
    n // d
end
function _ratop(::typeof(*), x::Rational{Int}, y::Rational{Int})
    xn, yd = Base.divgcd(x.num, y.den)
    xd, yn = Base.divgcd(x.den, y.num)
    n, o1 = Base.mul_with_overflow(xn, yn)
    d, o2 = Base.mul_with_overflow(xd, yd)
    (o1 | o2) && return nothing
    Base.unsafe_rational(n, d)        # coprime, d > 0
end
function _ratop(::typeof(+), x::Int, y::Rational{Int})
    n1, o1 = Base.mul_with_overflow(x, y.den)
    n, o2 = Base.add_with_overflow(n1, y.num)
    (o1 | o2) && return nothing
    Base.unsafe_rational(n, y.den)   # gcd(x * d + n, d) = gcd(n, d) = 1
end
_ratop(::typeof(+), x::Rational{Int}, y::Int) = _ratop(+, y, x)
function _ratop(::typeof(*), x::Int, y::Rational{Int})
    xn, yd = Base.divgcd(x, y.den)
    n, o = Base.mul_with_overflow(xn, y.num)
    o && return nothing
    Base.unsafe_rational(n, yd)
end
_ratop(::typeof(*), x::Rational{Int}, y::Int) = _ratop(*, y, x)
_ratop(op, x, y) = nothing

const SmallReal = Union{Int, Rational{Int}}
function _exactop(op, x::SmallReal, y::SmallReal)
    r = (x isa Int || y isa Int) ? _ratop(op, x, y) : _ratop(op, Rational{Int}(x), Rational{Int}(y))
    r === nothing || return _ratsimp(r)
    _ratsimp(_narrow(op(_toint128(x), _toint128(y))))
end
function _exactop(op, x::ExactNumber, y::ExactNumber)
    # Complex{Rational{Int}} is computed in BigInt. Integer types other than Int and BigInt
    # (Bool, Int32, ...) come from Julia code; leave them to Julia.
    if _isbig(x) || _isbig(y)
        return _ratsimp(_narrowbig(op(x, y)))
    elseif x isa Complex{<:Rational} || y isa Complex{<:Rational}
        return _ratsimp(_narrowbig(op(_tobig(x), _tobig(y))))
    end
    _ratsimp(op(x, y))
end

function mplus(x::Int, y::Int)
    r, o = Base.add_with_overflow(x, y)
    o ? big(x) + big(y) : r
end
function mmul(x::Int, y::Int)
    r, o = Base.mul_with_overflow(x, y)
    o ? big(x) * big(y) : r
end
mplus(x::ExactNumber, y::ExactNumber) = _exactop(+, x, y)
mmul(x::ExactNumber, y::ExactNumber) = _exactop(*, x, y)

# Oct 2016. Added generic mxpr(:Times,x,y). Does not break tests.
# Why ? This allows Compiled (ie. Julia) functions to take far more arguments.
# FIXME. Use mmul in Symata code instead of *. We want to remove undesired methods for *
mmul(x::Number, y::Number) = x * y
mmul(x,y) = mxpr(:Times, x, y)

mplus(x::Number, y::Number) = x + y
mplus(x,y) = mxpr(:Plus, x, y)

mminus(x) = mxpr(:Times,-1,x)
mminus(x::Number) = mmul(-1, x)

mminus(x,y) = mxpr(:Plus, x, mxpr(:Times,-1,y))
mminus(x::Number,y::Number) = mplus(x, mmul(-1, y))

# mdiv is apparently used in do_Rational, which seems to be the only entry point to mdiv.
mdiv(x::Integer, y::Integer) =  y == 0 ? ComplexInfinity : rem(x,y) == 0 ? div(x,y) : x // y
_mdiv_float(x, y) = y == 0 ? ComplexInfinity : div(x,y)
mdiv(x::Integer, y::AbstractFloat) = _mdiv_float(x, y)
mdiv(x::AbstractFloat, y::Integer) = _mdiv_float(x, y)
mdiv(x::AbstractFloat, y::AbstractFloat) = _mdiv_float(x, y)

mdiv(x::Integer, y::Rational) = (res = x / y; return res.den == 1 ? res.num : res )
mdiv(x::Number,y::Number) = x/y
# Should be a fixed Mxpr ?
mdiv(x,y) = mxpr(:Times, x, mxpr(:Power,y,-1))

function mpow(x,y)
#    @show (x,y)
    _mpow(x,y)
end
@headdispatch function _mpow(x::Number, y::Number)
    try
        x^y
    catch e
        println("Error computing $x^$y")
        rethrow(e)
    end
end
# x^n for Int x and n >= 0, a BigInt if it does not fit in Int.
function _ipow(x::Int, n::Int)
    -1 <= x <= 1 && return x^n
    b = 64 - leading_zeros(Base.uabs(x))    # |x| < 2^b, so |x^n| < 2^(b*n)
    (n <= 63 && b * n <= 63) && return x^n
    _narrow(big(x)^n)
end

@headdispatch function _mpow(x::Rational,y::Integer)
    y == 0 && return 1
    x == 0 && return y > 0 ? 0 : ComplexInfinity
    if y < 0
        x = inv(x)
        y = -y
    end
    if x isa Rational{Int} && y isa Int
        n, d = _ipow(x.num, y), _ipow(x.den, y)
        (n isa Int && d isa Int) && return _ratsimp(Base.unsafe_rational(n, d))   # coprime
        return _ratsimp(_narrow(Base.unsafe_rational(big(n), big(d))))
    end
    _ratsimp(_narrowbig(x^y))
end
@headdispatch function _mpow(x::Irrational, n::Number)
    n >= 0 && return x^n
    (x1,n1) = promote(x,n)
    x1^n1
end

@headdispatch _mpow(x,y) =  mxpr(:Power, x, y)

@headdispatch function _mpow(x::Integer, y::V) where V<:AbstractFloat
    x >= 0 && return convert(V,x)^y
    res = convert(Complex{V},x)^y
    imag(res) == 0 && return real(res)
    res
end

@headdispatch _mpow(x::Complex{T},y::V) where {T<:Integer,V<:AbstractFloat} = convert(Complex{V},x)^y
@headdispatch _mpow(x::Integer, y::Integer) = y >= 0 ? _narrowbig(x^y) : x == 0 ? ComplexInfinity : _ratsimp(_narrowbig(1//(x^(-y))))
@headdispatch function _mpow(x::Int, y::Int)
    y >= 0 && return _ipow(x, y)
    x == 0 && return ComplexInfinity
    p = _ipow(x, -y)
    (p isa Int && p != typemin(Int)) ? _ratsimp(1//p) : _ratsimp(_narrow(1//big(p)))
end
@headdispatch _mpow(x::AbstractFloat, y::Integer) = y >= 0 ? x^y : x == 0 ? ComplexInfinity : x^y
@headdispatch _mpow(x::Symata.Mxpr{:DirectedInfinity}, y::T) where {T<:Real} = y > 0 ? x : 0
@headdispatch _mpow(x::Symata.Mxpr{:DirectedInfinity}, y::Complex{T}) where {T<:Real} = y.re > 0 ? x : 0
# could be more efficient: cospi(exp) + im * sinpi(exp)
@headdispatch _mpow(b::T,exp::V) where {T<:AbstractFloat,V<:Number} = b < 0 ? (cospi(exp) + im * sinpi(exp)) * abs(b)^exp : b^exp

# FIXME: This code and function do_Power{T<:Integer}(mx::Mxpr{:Power},b::T,e::Rational)
# in apprules are in conflict.
# Maybe Fixed. We are using this routine.
# Note: do_Power{T<:Integer}(mx::Mxpr{:Power},b::T,e::Rational) is disabled.
# We could research how to do this instead of rolling our own. But, this seems to
# work.
# function _mpow(x::T,y::Rational{V}) where {T<:Integer, V<:Integer}
@headdispatch function _mpow(x::Integer, y::Rational{V}) where {V<:Integer}
    x == 1 && return x
    x == 0 && return y > 0 ? zero(x) : ComplexInfinity
    local gotneg::Bool
    if x < 0
        x = -x
        gotneg = true
    else
        gotneg = false
    end
    facs = factor(x)
    newfacs = newargs()
    for (fac,mul) in facs
        (q,r) = divrem(mul,y.den)
        if r == 0
            nf = fac^(q*abs(y.num))
            nf != 1 ? y.num > 0 ? push!(newfacs,nf) : push!(newfacs,1//nf) : nothing
            continue
        else
            nf = fac^q
            nf != 1 ? y.num > 0 ? push!(newfacs,nf) : push!(newfacs,1//nf) : nothing
        end
        (nf1,r1) = divrem(r*y.num,y.den)
        if nf1 != 0
            newfac = mpow(fac,nf1)
            push!(newfacs,newfac)
        end
        if r1 != 0
            newexp = r1//(y.den)
            push!(newfacs,mxpr(:Power,fac,newexp)) # Optimize. at some point, do mxprfc and test
        end
    end
    if gotneg == true  # This at least not wrong, but it's not like Mma for y < 0
        (n,r) = divrem(y.num,y.den)
        fac = y.den == 2 ? I : mxpr(:Power, -1, r//y.den)
        if iseven(n)
            push!(newfacs, fac)
        else
            push!(newfacs,mxpr(:Times, -1, fac))
        end
    end
    newfacs = mpow_test_for_integer_factors(newfacs)
    length(newfacs) == 1 && return newfacs[1]
    # We may need to doeval this to use in Julia functions. Or doeval in the function. Eg.
    # pattern to test for perfect squares
    # t = _:?(:( (x) -> typeof(mpow(x,1//2)) <: Integer ))
    expr = mxpr(:Times, newfacs...)
    expr
end

# If all factors are integers, just multiply them
function mpow_test_for_integer_factors(facs)
    allints = true
    for x in facs
        typeof(x) <: Integer && continue
        allints = false
        break
    end
    return allints ? [*(facs...)] : facs
end


# The following expression will call this method:  (-27/64)^(2/3) == 9/16*((-1)^(2/3))
# Also called by Norm([1,I/2])
@headdispatch _mpow(x::Rational{T}, y::Rational{V}) where {T<:Integer, V<:Integer} =  mxpr(:Times,mpow(x.num,y), mxpr(:Power,mpow(x.den,y), -1))

### Code below handles z^n for z complex and n real.

# Is there not an automatic way ?
_divide_pow(x::T,y::T) where {T<:AbstractFloat} = x/y
_divide_pow(x::Complex{T},y::T) where {T<:AbstractFloat} = x/y
_divide_pow(x::T,y::T) where {T<:Integer} = x//y
_divide_pow(x::Complex{T},y::T) where {T<:Integer} = x//y
_divide_pow(x::Complex{Rational{T}},y::Rational{T}) where {T<:Integer} = x//y

@headdispatch _mpow(base::Complex{T}, expt::V) where {T<:Real,V<:Union{AbstractFloat, Integer}} = _cpow(base, expt)
function _cpow(base::Complex{T}, expt::V) where {T<:Real,V<:Union{AbstractFloat, Integer}}
    expt >= 0 && return base^expt
    if expt == -one(expt)
        if base == complex(zero(real(base)),one(real(base)))
            return complex(zero(real(base)),-one(real(base)))
        else
            return _divide_pow(conj(base),abs2(base))
        end
    else
        res = _divide_pow((conj(base)^(-expt)) , abs2(base)^(-expt))
        if imag(res) == zero(imag(res))
            return real(res)
        else
            return res
        end
    end
end

# Complex{Int}^Int that may overflow is computed in BigInt. |z| <= |re| + |im| < 2^b, so the
# parts of z^n are less than 2^(b*n). A negative power also computes abs2(z)^|n| < 2^(2*b*|n|).
@headdispatch function _mpow(z::Complex{Int}, n::Int)
    b = 64 - leading_zeros(Base.uabs(z.re) + Base.uabs(z.im))
    an = Base.uabs(n)
    (an <= 62 && (n < 0 ? 2 : 1) * b * an <= 62) && return _cpow(z, n)
    _narrow(_cpow(Complex{BigInt}(z), n))
end

# Complex{Rational{Int}} powers overflow easily and are rare: compute them in BigInt.
@headdispatch _mpow(z::Complex{Rational{Int}}, n::Int) = _ratsimp(_narrow(_cpow(Complex{Rational{BigInt}}(z), n)))

#### mabs

"""
    mabs(x)

the absolute value of `x`: `abs(x)` for a number, otherwise the Symata expression `Abs(x)`.
"""
function mabs end

mabs(x::Number) = abs(x)

mabs(x) = mxpr(:Abs, x)

# TODO.  T Rational
function mabs(x::Complex{T}) where T<:Integer
    r,i = reim(x)
    sq = r*r + i*i
    x = isqrt(sq)
    if x * x == sq
        return x
    else
        res = mxpr(:Power,sq,1//2)
        setfixed(res)
        mergesyms(res,:nothing)
        return res
    end
end

# mpow for Rational is wrong often wrong.
# so this will be broken, too.
function mabs(x::Complex{Rational{T}}) where T<:Integer
    r,i = reim(x)
    sq = mplus(mmul(r,r),mmul(i,i))
    return mpow(sq,1//2)
end

## copied from base/operators, a great trick
for op = (:mplus, :mmul)
    @eval begin
        # note: these definitions must not cause a dispatch loop when +(a,b) is
        # not defined, and must only try to call 2-argument definitions, so
        # that defining +(a,b) is sufficient for full functionality.

        # ($op){T<:Number}(a::T, b::T, c::T)        = ($op)(($op)(a,b),c)
        # ($op){T<:Number}(a::T, b::T, c::T, xs::T...) = ($op)(($op)(($op)(a,b),c), xs...)

        # Oct 2016 Compiled Symata translates mxpr(:Times,x,y,z,...) to mmul(x,y,z,...).
        # In order for this to work, we allow any combination of numbers.
        ($op)(a::Number, b::Number, c::Number)        = ($op)(($op)(a,b),c)
        ($op)(a::Number, b::Number, c::Number, xs::Number...) = ($op)(($op)(($op)(a,b),c), xs...)
        # a further concern is that it's easy for a type like (Int,Int...)
        # to match many definitions, so we need to keep the number of
        # definitions down to avoid losing type information.
    end
end

## `Compile` and other functions may generate `mmul(x,y,z)` where some of the args are not numbers.
## These catch cases where some of args are not numbers.
## This may want to implement more logic for efficiency
mmul(args...) = mxpr(:Times, args...)
mplus(args...) = mxpr(:Plus, args...)
