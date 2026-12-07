###########################################################
## Canonical ordering of elements in orderless Mxpr       #
###########################################################

### !! This file has other canonicalizing code.: for Power

# There are four (more or less) steps:
# 1. Reduce sequences of numbers, leaving perhaps singletons. (We could choose to get singletons as well)
#    Doing this first is much,much faster for sums and prods with lots of numbers. May slow down
#    canoning other expressions.
# 2. Sort the terms and factors into a canonical order.
# 3. Evaluate all + and * between singleton numbers from 1., which have been sorted to beginning.
# 4. Combine
#    A. terms with same numeric coefficient
#    B. terms with same numeric power

## Comparison functions for sorting expressions to canonical order.

# Mathematica and Maxima sort terms and factors before evaluating-- it
# is difficult or impossible to hold an expression in non-canonical
# form (well, in Symata and Maxima, you have the source code.) Maple
# apparently does not sort expressions to canonical order. But Maple
# (so they say) essentially never stores multiple copies of
# expressions that are the same: a hash key is computed for each
# expression, and the key is looked-up in a data structure. If the
# expression exists, a pointer to the original expression is used in
# place of the new one. In Maple, the hash key for for AC expressions
# is invariant under permutation of terms(factors).

# We try to follow the Mma order for Orderless Heads, only Plus and Times here.

# Anything with a Blank is greater than anything without a Blank.
# This is the natural order for pattern matching.
# Blank, BlankSequence, BlankNullSequence are not less than one another

#const _jstypeorder = Dict{DataType,Int}()
# In v0.6.0, Rational is of type UnionAll
const _jstypeorder = Dict{Any,Int}()

# orderless (commutative) functions will have terms ordered from first
# to last according to this order of types. Then lex within types.
# we'd like to put PyCall object in here, but we can't. Unless we generate the table at init time.
function _mklexorder()
    i = 1   ## CAREFULL! We use literal index of Any below
    for typ in (Float64,BigFloat,Int,BigInt,Any,Rational,Symbol,SJSym,Expr, Mxpr, Qsym)
        _jstypeorder[typ] = i
        i += 1
    end
    i = 1
end

_mklexorder()

# returns ordering precedence of Type, typ
function mxtypeorder(typ::DataType)
    ! haskey(_jstypeorder,typ)  && return 5  # Any
    return _jstypeorder[typ]
end

# Return the name of the blank or ""
# For sorting, no name becomes a zero-length string.
# The "blankname" is Blank[Name], this name is the type qualifier for the match
blankname(b) = length(b) == 0 ? "" : b[1]

# Order of Blankxxx's when they have no name (i.e. do not capture a match)
@headdispatch lessblanknoname(x::Mxpr{:Blank},y::Mxpr{:BlankSequence}) = true
@headdispatch lessblanknoname(x::Mxpr{:BlankSequence},y::Mxpr{:Blank}) = false
@headdispatch lessblanknoname(x::Mxpr{:Blank},y::Mxpr{:BlankNullSequence}) = true
@headdispatch lessblanknoname(x::Mxpr{:BlankNullSequence},y::Mxpr{:Blank}) = false
@headdispatch lessblanknoname(x::Mxpr{:BlankNullSequence},y::Mxpr{:BlankSequence}) = true
@headdispatch lessblanknoname(x::Mxpr{:BlankSequence},y::Mxpr{:BlankNullSequence}) = false

@headdispatch jslexless(x::Mxpr{:Pattern}, y::Mxpr{:Pattern}) = jslexless(x[1],y[1])

for b in ("Blank","BlankSequence","BlankNullSequence")
    for b1 in ("Blank","BlankSequence","BlankNullSequence")
        @eval begin
            @headdispatch function jslexless(x::Mxpr{Symbol($b)},y::Mxpr{Symbol($b1)})
                blankname(x) == blankname(y) == "" && return lessblanknoname(x,y)
                jslexless(blankname(x),blankname(y))
            end
        end
    end
    @eval begin
        @headdispatch jslexless(x::Mxpr{Symbol($b)},y::Mxpr{:Pattern}) = true
        @headdispatch jslexless(x::Mxpr{:Pattern},y::Mxpr{Symbol($b)}) = false
    end
end

# This works, but we did not need it
# is_nameless_blankxxx(mx::BlankXXX) = blankname(mx) == ""
# # Return true if mx contains a BlankXXX at any depth
# function expr_has_blank(mx::Mxpr)
#     is_blankxxx(mx) && return true
#     for i in 1:length(mx)
#         expr_has_blank(mx[i]) && return true
#     end
#     return false
# end
# expr_has_blank(x) = false

for b in ("Blank","BlankSequence","BlankNullSequence","Pattern")
    for o in ("Times","Plus","Power")
        @eval begin
            @headdispatch jslexless(x::Mxpr{Symbol($o)},y::Mxpr{Symbol($b)}) = false
            @headdispatch jslexless(x::Mxpr{Symbol($b)},y::Mxpr{Symbol($o)}) = true
        end
    end
    @eval begin
        @headdispatch jslexless(x::Mxpr{Symbol($b)},y::SJSym) = false
        @headdispatch jslexless(x::SJSym, y::Mxpr{Symbol($b)}) = true
    end
end

# Try using Union type BlankXXX here. No, this causes ambiguity errors.
for b in ("Blank","BlankSequence","BlankNullSequence")
    @eval begin
        @headdispatch function jslexless(x::Mxpr, y::Mxpr{Symbol($b)})
            return false
        end
        @headdispatch function  jslexless(x::Mxpr{Symbol($b)},y::Mxpr)
            return true
        end
    end
end

@headdispatch jslexless(x::Mxpr, y::Mxpr{:Pattern}) = true
@headdispatch jslexless(x::Mxpr{:Pattern}, y::Mxpr) = false

@headdispatch function jslexless(x::Mxpr{:Power}, y::Mxpr{:Power})
    jslexless(base(x),base(y)) || (!jslexless(base(y),base(x))) &&  jslexless(expt(x),expt(y))
end
@headdispatch function jslexless(x::Mxpr{:Power}, y::Mxpr)
    y == base(x) && return jslexless(expt(x), 1)   # y is y^1: x^(1/2) < x < x^2
    jslexless(base(x),y)
end
@headdispatch function jslexless(x::Mxpr, y::Mxpr{:Power})
    x == base(y) && return jslexless(1, expt(y))
    jslexless(x,base(y))
end

@headdispatch function jslexless(x::Mxpr{:Power}, y::SJSym)
    y == base(x) && return jslexless(expt(x), 1)   # y is y^1: x^(1/2) < x < x^2
    jslexless(base(x),y)
end

@headdispatch function jslexless(x::SJSym, y::Mxpr{:Power})
    x == base(y) && return jslexless(1, expt(y))
    jslexless(x,base(y))
end


# Sums and products. When either side is a `Plus` or a `Times`, both are compared as sequences of
# their arguments, from the last (most significant) back; any other expression is a sequence of
# one element. If one sequence ends with the other, the shorter is less. This is Mma's order:
# a*b*c < b^2*c, x^3*y^2 < x^9*y^2, x < 2*x < 3*x < a*x, x < 1 + x < x^2.
# Before, only the last arguments were compared for some pairs, and a tie meant "equal" for
# some pairs and not for others. That is not a strict weak order, so sorting could leave like
# terms apart and they were not combined.
@inline _isplustimes(x) = x isa Mxpr && (mhead(x) === :Times || mhead(x) === :Plus)
# Rank for a complete tie between sequences of equal length (e.g. a*b and a + b).
_seqrank(x) = _isplustimes(x) ? (mhead(x) === :Times ? 1 : 2) : 0

function jslexless_seq(x, y)
    ax = _isplustimes(x) ? margs(x) : (x,)
    ay = _isplustimes(y) ? margs(y) : (y,)
    nx = length(ax)
    ny = length(ay)
    for i in 0:min(nx, ny)-1
        a = ax[nx-i]
        b = ay[ny-i]
        jslexless(a, b) && return true
        jslexless(b, a) && return false
    end
    nx == ny || return nx < ny
    return _seqrank(x) < _seqrank(y)
end

for c in ("Times", "Plus")
    @eval begin
        @headdispatch jslexless(x::Mxpr{Symbol($c)}, y::Mxpr) = jslexless_seq(x, y)
        @headdispatch jslexless(x::Mxpr, y::Mxpr{Symbol($c)}) = jslexless_seq(x, y)
        @headdispatch jslexless(x::Mxpr{Symbol($c)}, y::SJSym) = jslexless_seq(x, y)
        @headdispatch jslexless(x::SJSym, y::Mxpr{Symbol($c)}) = jslexless_seq(x, y)
        @headdispatch jslexless(x::Mxpr{Symbol($c)}, y::Mxpr{:Power}) = jslexless_seq(x, y)
        @headdispatch jslexless(x::Mxpr{:Power}, y::Mxpr{Symbol($c)}) = jslexless_seq(x, y)
    end
    for c2 in ("Times", "Plus")
        @eval @headdispatch jslexless(x::Mxpr{Symbol($c)}, y::Mxpr{Symbol($c2)}) = jslexless_seq(x, y)
    end
end

@headdispatch jslexless(x::Qsym, y::Qsym) = (x.context == y.context) ? jslexless(x.name, y.name) : jslexless(x.context, y.context)
@headdispatch function jslexless(x::T, y::Qsym) where T
    true
end
@headdispatch function jslexless(x::Qsym, y::T) where T
    false
end

# Case-insensitive comparison of C strings. The function name in ccall must be
# a literal (Julia >= 1.13 rejects a const variable holding the name).
@static if Sys.iswindows()
    _strcasecmp(a::Symbol, b::Symbol) = ccall(:_stricmp, Int32, (Ptr{UInt8}, Ptr{UInt8}), a, b)
else
    _strcasecmp(a::Symbol, b::Symbol) = ccall(:strcasecmp, Int32, (Ptr{UInt8}, Ptr{UInt8}), a, b)
end

# cmp(a::Symbol, b::Symbol) is in base/string.jl
# Mma does case insensitive ordering of symbols, we do too
casecmp(a::Symbol, b::Symbol) = round(Int,sign(_strcasecmp(a, b)))
# Same as isless(a,b) for symbols, but we do case insensitive comparison first
# *and* we invert order of upper to lower case.  we want  a < A.
jsisless(a::Symbol, b::Symbol) = (r = casecmp(a,b); r == 0 ? cmp(a,b) > 0 : r < 0)
@headdispatch jslexless(x::SJSym, y::SJSym) = jsisless(x,y)
@headdispatch jslexless(x::Number, y::SJSym) = true
@headdispatch jslexless(x::Number, y::Mxpr) = true
@headdispatch jslexless(x::Mxpr, y::Number) = false
@headdispatch jslexless(x::SJSym, y::Mxpr) = true
@headdispatch jslexless(x::Mxpr, y::SJSym) = false

# Assume args of x and y are sorted. Compare
# last (most significant) element in expressions,
# x[i], y[j] (i and j are in general different because
# x and y are of different lengths)
# If x[i] != y[j], return true or false.
# Otherwise repeat, comparing next-to-last elements, etc.
# If all terms compared are equal, the shorter of
# x and y is the least.
# Expressions with different symbol heads are ordered by head. A symbol head comes before
# a compound head, such as `f(g)` in `f(g)(x)`; two compound heads are compared as expressions.
@headdispatch function jslexless(x::Mxpr, y::Mxpr)
    hx = x.head
    hy = y.head
    if hx isa Symbol && hy isa Symbol
        hx === hy || return hx < hy
    elseif hx isa Symbol || hy isa Symbol
        return hx isa Symbol
    else
        jslexless(hx, hy) && return true
        jslexless(hy, hx) && return false
    end
    x === y && return false
    ax = margs(x)
    ay = margs(y)
    lx = length(ax)
    ly = length(ay)
    ix = lx
    iy = ly
    n = min(lx,ly)
    @inbounds for i in 1:n
        jslexless(ax[ix],ay[iy]) && return true
        if jslexless(ay[iy],ax[ix])
            return false
        end
        ix -= 1
        iy -= 1
    end
    return lx < ly
end

# Following methods will only be called on all non-Symbolic types. (not Symbol or Mxpr)
_jslexless(x::DataType, y::DataType) = x <: y
# FIXE: Delete after testing on v0.7
_jslexless(x::T,y::T) where {T} = symlexless(x,y)
#_jslexless(x::T,y::T) where {T} = isless(x, y)  # use Julia definitions
@headdispatch jslexless(x::T,y::T) where {T} =  _jslexless(x, y)
# We have defined an order for different types
@headdispatch jslexless(x::T,y::V) where {T,V} = _jslexless_mixed(x, y)
# Real numbers of different types are ordered by value, as in Mma (1/2 < 1.5 < 2); equal values
# (1 and 1.0) by type. Before, by type only, so 2 < 1/2.
_jslexless_mixed(x::Real, y::Real) = x == y ? mxtypeorder(typeof(x)) < mxtypeorder(typeof(y)) : x < y
# An Int and a BigInt of the same value are the same number (as for SameQ): neither is less.
_jslexless_mixed(x::Integer, y::Integer) = x < y
_jslexless_mixed(x, y) = mxtypeorder(typeof(x)) < mxtypeorder(typeof(y))

## Step 2. Sort expression according to jslexless.

# Order the args in orderless Mxpr.
function orderexpr!(@nospecialize(mx::Mxpr))
    ar = mx.args
    sort!(ar,lt=jslexless)
    mx
end

# Step 1. Reduce sequences of explicit numbers.
# Sum (multiply) sequence of numbers in expression before sorting.
# This only removes one consecutive run of numbers, but we repeat.
for (op,name,id) in  ((:Plus,:plusfirst!,0),(:Times,:mulfirst!,1))
    @eval begin
        function ($name)(mx::Mxpr, n0::Int)
            args = margs(mx)
            len = length(args)
            n = 0
            @inbounds for i in n0:len
                if isa(args[i],Number)
                    n = i
                    break
                end
            end
            n == 0 && return (mx,len)
            s = $(op == :Plus ? :(zero(args[n]))  :  :(one(args[n])))
            m = 0
            @inbounds for i in n:len
                x = args[i]
                if isa(x,Number)
                    s = $(op == :Plus ? :(mplus(s,x)) : :(mmul(s,x)) )
                else
                    m = i
                    break
                end
            end
            m == 0 && n == 1 &&  return (s,len)
            if m == 0 m = len + 1 end
            splice!(args,n:m-1,[s])
            return (mx,m)
        end
    end
end

# Reduce all sequences of numbers in sums and products before sorting.
# Summing numbers in sums before sorting makes a large (eg 1000x) difference
# for large sums with many (or all) numbers.
# Singleton sequences may remain and they are sorted and removed with
# compactsumlike!. Probably could analyze sum and choose a strategy.
function loopnumsfirst!(mx::Mxpr)   # head Plus or Times
    len = length(mx)
    m = 1
    while true
        (mx,m) =  numsfirst!(mx,m)
        (isa(mx,Number) || m >= len) && return mx
        nlen = length(mx)
        p = len - m
        m = nlen - p
        len = nlen
    end
end

@headdispatch numsfirst!(mx::Mxpr{:Times},n) = mulfirst!(mx,n)
@headdispatch numsfirst!(mx::Mxpr{:Plus},n) = plusfirst!(mx,n)

# Try: Assume we can mutate and reuse the same Mxpr.
# (x^n)^m --> x^(n*m) , only for real n,m
@headdispatch function mulpowers(mx::Mxpr{:Power})
    (e,b) = numeric_expt_and_base(mx)
    (e1,b1) = numeric_expt_and_base(base(mx))
    e != 1 && e1 != 1 && return mxpr(:Power,b1,mmul(e,e1))
    return mx
end
@headdispatch mulpowers(x) = x

## Distribute -1 * sum

function distribute_minus_one_b(n,terms)
    newterms = newargs(length(terms))
    @inbounds for i in 1:length(terms)
        newterms[i] = mxpr(:Times,n,terms[i])
    end
    return newterms
end
@headdispatch function distribute_minus_one_a(mx, n::Integer, sum0::Mxpr{:Plus})
    n == -1 || return mx
    return mxpr(:Plus,distribute_minus_one_b(n,margs(sum0)))
end
@headdispatch distribute_minus_one_a(mx, n, m) = mx

@headdispatch function distribute_minus_one(mx::Mxpr{:Times})
    length(mx) != 2 && return mx
    distribute_minus_one_a(mx,mx[1],mx[2])
end
@headdispatch distribute_minus_one(x) = x

#### canonexpr!


struct Times_analysis
    gotFloat::Bool
    isZero::Bool
    isIndeterminate::Bool
    isInfinity::Bool
    isComplexInfinity::Bool
end

# For Plus we don't need to search for zero. Fix this.
function analyze_operands(mx::Mxpr)   # head Plus or Times
    ma = margs(mx)
    gotFloat::Bool = false
    gotZero::Bool = false
    gotIndeterminate::Bool = false
    gotInfinity::Bool = false
    gotComplexInfinity::Bool = false
    for i in 1:length(ma)
        a = ma[i]
        if is_Indeterminate(a)
            gotIndeterminate = true
            return  Times_analysis(gotFloat,gotZero,gotIndeterminate,gotInfinity,gotComplexInfinity)
        end
        if ! gotInfinity && is_Infintity(a) gotInfinity = true
        elseif ! gotComplexInfinity && is_ComplexInfinity(a) gotComplexInfinity = true
        elseif ! gotFloat && isa(a,AbstractFloat) gotFloat = true
        elseif ! gotZero && a == 0 gotZero = true
        end
    end
    if gotZero
        if gotInfinity || gotComplexInfinity
            gotIndeterminate = true
            return  Times_analysis(false,false,gotIndeterminate,false,false)
        else
            isZero = true
            return Times_analysis(gotFloat,isZero,false,false,false)
        end
    elseif gotInfinity
        if gotComplexInfinity
            isComplexInfinity = true
            return Times_analysis(false,false,false,false,isComplexInfinity)
        else
            isInfinity = true
            return Times_analysis(false,false,false,isInfinity,false)
        end
    elseif gotComplexInfinity
        isComplexInfinity = true
        return Times_analysis(false,false,false,false,isComplexInfinity)
    end
    return Times_analysis(gotFloat,gotZero,gotIndeterminate,gotInfinity,gotComplexInfinity)
end

# TODO: What to do about overflow ?
# maybe do the julia way. caveat emptor
@headdispatch function whichinfinity(mx::Mxpr{:Times})
    ma = margs(mx)
    prod = BigInt(1)  # This won't be type stable :(
    nonum = newargs()
    for i in 1:length(ma)
        x = ma[i]
        if isa(x,Number)
            prod *= x
        elseif mhead(x) != :DirectedInfinity
            push!(nonum,x)
        end
    end
    prodsq = real(prod * conj(prod))
    fac = mpow(prodsq,-1//2)
    direction = doeval(prod*mpow(prodsq,-1//2)) # TODO: optimize
    if length(nonum) > 0
        mxpr(:Times, nonum..., mxpr(:DirectedInfinity, direction))
    else
        return mxprcf(:DirectedInfinity, direction)
    end
end

# This is not complete
@headdispatch function whichinfinity(mx::Mxpr{:Plus})
    return mxprcf(:DirectedInfinity, 1)
end

# canonexpr_orderless! works in place. The evaluation loop (meval_apply_all_rules) relies on
# this: if it returns `mx` itself with the same number of arguments, it changed nothing but
# their order (and may have replaced a number with an equal one). Every other change must merge
# arguments, or return a different object.
@headdispatch function canonexpr_orderless!(mx::Mxpr{:Times})
    length(mx) == 0 && return 1
    length(mx) == 1 && return mx[1]
    analysis = analyze_operands(mx)
    if analysis.isIndeterminate
        return Indeterminate
    end
    if analysis.isComplexInfinity return ComplexInfinity end
    if analysis.isInfinity return whichinfinity(mx) end
    if analysis.isZero return 0 end # Need to fix the type of zero
    if analysis.gotFloat orderless_convert_to_float!(mx) end
    _canonexpr_orderless!(mx)
end

@headdispatch function canonexpr_orderless!(mx::Mxpr{:Plus})
    length(mx) == 0 && return 0
    length(mx) == 1 && return mx[1]
    analysis = analyze_operands(mx)
    if analysis.isIndeterminate return Indeterminate end
    if analysis.isComplexInfinity return ComplexInfinity end
    if analysis.isInfinity return whichinfinity(mx) end
    if analysis.gotFloat orderless_convert_to_float!(mx) end
    _canonexpr_orderless!(mx)
end

function orderless_convert_to_float!(mx)
    ma = margs(mx)
    for i in 1:length(ma)
        x = ma[i]
        if (! isa(x,Number)) && is_Numeric(x)
            ma[i] = do_N(x)
        end
    end
    nothing
end

### This is not a "toplevel" function.
## Apply all steps listed at top of this file.
# We say 'sum', but this applies to Times as well
function _canonexpr_orderless!(mx)
    @mdebug(2,"entering: _canonexpr_orderless! ", mx)
    mx = loopnumsfirst!(mx)  # remove sequences of numbers
    isa(mx,Number) && return mx
    mx = distribute_minus_one(mx)
    orderexpr!(mx)  # sort terms
    if isa(mx,Mxpr)
        mx = compactsumlike!(mx) # sum numbers not gotten by loopnumsfirst.
        @mdebug(2,"_canonexpr_orderless!, returned from compactsumlik1!: ", mx)
        if isa(mx,Mxpr)
            mx = collectordered!(mx)  # collect terms differing by numeric coefficients
            @mdebug(2,"_canonexpr_orderless!, returned from collectordered!: ", mx)
            # following is rarely if ever used.
            if is_Mxpr(mx, :Power)
                mx = mulpowers(mx)
            end  # add numeric exponents when base is same
        end
    end
    setcanon(mx)
    @mdebug(2,"exiting: _canonexpr_orderless! ", mx)
    mx
end

# Put `mx` in canonical order, according to its head.
function canonexpr_mxpr!(@nospecialize(mx::Mxpr))
    h = mx.head
    (h === :Plus || h === :Times) && return canonexpr_orderless!(mx)
    h === :Power && return canonexpr_power!(mx)
    return canonexpr_generic!(mx)
end

canonexpr!(@nospecialize(mx::Mxpr)) = canonexpr_mxpr!(mx)

function canonexpr_generic!(@nospecialize(mx::Mxpr))
    if get_attribute(mx,:Orderless)
        orderexpr!(mx)
    end
    mx
end

# We set fixed here, but not for orderless above. Which one is correct ?
function canonexpr_power!(mx::Mxpr)   # head Power
    # As in Mma: Power() is 1, Power(x) is x, Power(a, b, c) is a^(b^c). Power(x) arises
    # from Power(t__) in a pattern (Shifrin p. 108).
    n = length(mx)
    n == 0 && return 1
    n == 1 && return mx[1]
    n > 2 && return mxpr(:Power, mx[1], foldr((a, b) -> mxpr(:Power, a, b), margs(mx)[2:end]))
    mx = do_canon_power!(mx,base(mx),expt(mx)) # Don't want "!" here
    if is_Mxpr(mx, :Times)
        mx = canonexpr!(mx)
    end
    setcanon(mx)
    # m = (a * b * c * d * e *f * g * h)^2  takes 2e-4 s if we don't do setfixed below
    # But, we can't do this: ex = 102^(1/2); ex^2 does not return 102 if we setfixed.
    if ! is_Mxpr(mx, :Power)
#        setfixed(mx)
    end
    return mx
end


# (expr1*expr2*....)^n --> expr1^n * expr2^n * .... for numeric n  *NO* expr1,.... must be positive as well
# Assume the product prod has already been sorted;
# the number, if present is first.
# Input is power of a product
@headdispatch function do_canon_power!(mx::PowerT,prod::TimesT, expt::Integer)
    len = length(prod)
    args = margs(prod)
    nargs = newargs(len) # we must use new args.
    if isa(args[1],Number)  # No more than the first item will be a number
        nargs[1] = mpow(args[1],expt)
    else
        nargs[1] = mxpr(:Power,args[1],expt)
    end
    @inbounds for i in 2:len
        nargs[i] = mxpr(:Power,args[i],expt)
    end
    @inbounds for i in 1:len
        setcanon(nargs[i])
    end
    mx = mxpra(:Times,nargs)
    return mx
end

@headdispatch do_canon_power!(mx,base,expt) = mx

## For expressions/objects that are not canonicalized
canonexpr!(x) = x

flatcanon!(x) = canonexpr!(maybeflatten(x))
#flatcanon!(x) = canonexpr!(x)  # These are for testing speed
#flatcanon!(x) = flatten(x)
#flatcanon!(x) = x

## Step 3.
# TODO  'compact' not a good name for this function
#################################################################
## Sum collected numerical args in :mplus, (or same for :Times)  #
#################################################################
# + and * are nary. Replace all numbers in the list of args, by one sum or product

@headdispatch compactsumlike!(mx::Mxpr{:Plus}) = compactplus!(mx)
@headdispatch compactsumlike!(mx::Mxpr{:Times}) = compactmul!(mx)

for (op,name,id) in  ((:Plus,:compactplus!,0),(:Times,:compactmul!,1))
    if op == :Times
        fop = :mmul
    else
        fop = :mplus
    end
    @eval begin
        function ($name)(mx::Mxpr)
            @mdebug(2,"In ", $name, "  ", mx)
            length(mx) < 2 && return mx
            @mdebug(3, $name, ": length(mx)>1 ", mx)
            a = margs(mx)
            @mdebug(3, $name, ": got margs: ", mx)
            isa(a[1],Number) || return mx
            sum0 = a[1]
            while length(a) > 1
                popfirst!(a)
                isa(a[1],Number) || break
                sum0 = ($fop)(sum0,a[1])
            end
            @mdebug(3, $name, ": done while loop, a=$a, sum0=$sum0")
            (length(a) == 0 || isa(a[1],Number)) && return sum0
            $(fop == :mmul ? :(sum0 == 0 && return handle_coefficient_is_zero(mx,sum0)) : :())
            sum0 != $id && pushfirst!(a, sum0)
            @mdebug(3, $name, ": checking length: ",a)
            length(a) == 1 && return a[1]
            @mdebug(3, $name, ": returning at end")
            return mx
        end
    end
end

# This is now handled earlier
function handle_coefficient_is_zero(mx,sum0)
    return sum0
end

# Get numeric coefficient of expr. It is 1 if there is none.
@headdispatch function numeric_coefficient(x::Mxpr{:Times})
    c = isa(x[1],Number) ? x[1] : 1
end
@headdispatch numeric_coefficient(x::Number) = x
@headdispatch numeric_coefficient(x) = 1

# Get numeric exponent; may be 1 (zero never encountered, I hope)
@headdispatch function numeric_expt(x::Mxpr{:Power})
    c = isa(expt(x),Number) ? expt(x) : 1
end
@headdispatch numeric_expt(x::Number) = 1
@headdispatch numeric_expt(x) = 1

# TODO: Tests fail unless we copy. But, there may be a way around this
function _rest!(mx::Mxpr)
    res=copy(mx)  # could be slow
    popfirst!(margs(res))
    return length(res) == 1 ? res[1] : res
end

# A pair or triple of values whose types are not inferred, returned by the helpers below and
# destructured by the caller like a tuple. A tuple of such values has a type that is looked up
# at run time when it is built; these have one concrete type, so the compiler can elide them
# once the helper is inlined.
struct AnyTuple2
    a1::Any
    a2::Any
end
struct AnyTuple3
    a1::Any
    a2::Any
    a3::Any
end
Base.indexed_iterate(t::Union{AnyTuple2,AnyTuple3}, i::Int, state = 1) = (getfield(t, i), i + 1)

# split product n*expr into (n,expr) with numeric n. n may be 1
@inline function numeric_coefficient_and_factor(a)
    n = numeric_coefficient(a)
    return n == 1 ? AnyTuple2(n,a) : AnyTuple2(n,_rest!(a))
end

@inline function numeric_expt_and_base(a)
    n = numeric_expt(a)
    return n == 1 ? AnyTuple2(n,a) : AnyTuple2(n,base(a))
end

# `a == b`, with a static call when both are expressions. A dynamic call to `==` searches
# Base's large method table.
@inline _termeq(a, b) = (a isa Mxpr && b isa Mxpr) ? a == b : a == b

# Test if two terms differ only by numeric coefficient,
# and return coefficient and common sub-expression.
# name is too generic.
@inline function _matchterms(a,b)
    (na,a1) = numeric_coefficient_and_factor(a)
    (nb,b1) = numeric_coefficient_and_factor(b)
    return _termeq(a1, b1) ? AnyTuple3(true,mplus(na,nb),a1) : AnyTuple3(false,0,a1)
end

# Same as above, but for products
@inline function _matchfacs(a,b)
    (na,a1) = numeric_expt_and_base(a)
    (nb,b1) = numeric_expt_and_base(b)
    return _termeq(a1, b1) ? AnyTuple3(true,mplus(na,nb),a1) : AnyTuple3(false,0,a1)
end

## Step 4.
# Replace n repeated terms expr by expr*x, and factors expr by expr^n
# This assumes that terms have been ordered so that collectable
# terms are neighboring.
# We now used newcollectmmul! below which collects exponents
# with m and or n symbolic (symbols or expressions)
# expr^n * expr^m  --> expr^(n+m)
@headdispatch collectordered!(x) = x
@headdispatch collectordered!(mx::Mxpr{:Plus}) = collectmplus!(mx)
@headdispatch collectordered!(mx::Mxpr{:Times}) = newcollectmmul!(mx)
for (op,name,matchf) in  ((:mplus,:collectmplus!, :_matchterms),
                          (:mmul,:collectmmul!,:_matchfacs))
    @eval begin
        function ($name)(mx::Mxpr)
            length(mx) < 2 && return mx
            a = margs(mx)
            n = 1
            count = 0
            coeffcount = 0
            while n < length(a)
                isa(a[n],Number) && (n += 1; continue)
                (success,coeffsum,fac) = ($matchf)(a[n],a[n+1])
                if success
                    count = 1
                    coeffcount = coeffsum
                    @inbounds for i in (n+1):(length(a)-1)
                        (success1,coeffsum1,fac1) = ($matchf)(fac,a[i+1])
                        #                        if a[i] == a[i+1]
                        if success1
                            count += 1
                            coeffcount = mplus(coeffcount, mplus(coeffsum1, -1))
                        else
                            break
                        end
                    end
                    newex = $(op== :mplus ?
                    :(coeffcount == 1 ? fac : mxpr(:Times,coeffcount,fac)) :
                    :(coeffcount == 0 ? 0 : coeffcount == 1 ? fac : mxpr(:Power,fac,coeffcount)))
                    if coeffcount == 0
                        splice!(a,n:n+count)
                    else
                        splice!(a,n:n+count,[newex])
                    end
                end
                n += 1
            end
            if  length(a) == 1
                return a[1]
            end
            if length(a) == 0
                $(op== :mplus ? :(return 0) : :(return 1))
            end
            return mx
        end
    end
end

@headdispatch function any_expt(x::Mxpr{:Power})
    expt(x)
end
@headdispatch any_expt(x::Number) = 1
@headdispatch any_expt(x) = 1

@inline function any_expt_and_base(a)
    n = any_expt(a)
    return n == 1 ? AnyTuple2(n,a) : AnyTuple2(n,base(a))
end

# Same as above, but for products
@inline function _matchfacs2a(a,b,cumterms)
    (na,a1) = any_expt_and_base(a)
    (nb,b1) = any_expt_and_base(b)
    if _termeq(a1, b1)
        push!(cumterms,na)
        push!(cumterms,nb)
        return AnyTuple2(true,a1)
    else
        return AnyTuple2(false,a1)
    end
end

@inline function _matchfacs2b(a,b,cumterms)
    (na,a1) = any_expt_and_base(a)
    (nb,b1) = any_expt_and_base(b)
    if _termeq(a1, b1)
        push!(cumterms,nb)
        return AnyTuple2(true,a1)
    else
        return AnyTuple2(false,a1)
    end
end

function newcollectmmul!(mx::Mxpr)
    length(mx) < 2 && return mx
    a = margs(mx)
    n = 1
    count = 0
    coeffcount = 0
    cumterms = Array{Any}(undef, 0)
    while n < length(a)
        isa(a[n],Number) && (n += 1; continue)
        (success,fac) = _matchfacs2a(a[n],a[n+1],cumterms)
        if success
            count = 1
            @inbounds for i in (n+1):(length(a)-1)
                (success1,fac1) = _matchfacs2b(fac,a[i+1],cumterms)
                if success1
                    count += 1
                else
                    break
                end
            end
            newex =
                length(cumterms) == 0 ? 0 : length(cumterms) == 1 ? (cumterms[1] == 1 ? fac : mxpr(:Power,fac,cumterms[1])) :
                    mxpr(:Power,fac,mxpr(:Plus, cumterms...))
            splice!(a,n:n+count,[newex])
            empty!(cumterms)
        end
        n += 1
    end
    if  length(a) == 1
        return a[1]
    end
    if length(a) == 0
        return 1
    end
    return mx
end
