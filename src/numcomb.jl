#### Number theory and combinatorics.

import Primes
import Combinatorics
import Polynomials

### BinarySearch

@mkapprule BinarySearch

@sjdoc BinarySearch """
    BinarySearch(list,item)

returns a list of the indices at which `item` appears in the sorted list `list`.
"""

@doap BinarySearch(a::ListT,x) = tolist(searchsorted(margs(a),x))

## TODO: We have a julia package that is much more efficient
## at functions related to primes and factoring. Find a way to make an optional Symata package.

### FactorInteger

@sjdoc FactorInteger """
    FactorInteger(n)

give a list of prime factors of `n` and their multiplicities.
"""
@mkapprule FactorInteger nargs => 1:2
@doap FactorInteger(x) = tolistoflistsfixed(Primes.factor(x))

### PrimeList

@sjdoc PrimeList """
    PrimeList(n)

return the list of all prime numbers `<= n`.
"""

## Convert `n` to Int to work around julia bug
@mkapprule PrimeList nargs => 1
@doap PrimeList(n::Integer) = tolistfixed(Primes.primes(convert(Int,n)))

### Prime

@sjdoc Prime """
    Prime(n)

returns the `n`th prime number.
"""
@mkapprule Prime :nargs => 1
@doap Prime(n::Integer) = pytosj(sympy.prime(n))

### PrimePi

@mkapprule PrimePi nargs => 1  """
    PrimePi(n)

returns the number of primes less than or equal to `n`.
"""

@doap PrimePi(n::Integer) = pytosj(sympy.primepi(n))

### Permutations

@mkapprule Permutations nargs => 1:2  """
    Permutations(expr)

give a list of all distinct permutations of elements in `expr`.
"""

@doap Permutations(x::Mxpr) = tolistoflistsfixed(unique(Combinatorics.permutations(margs(x))))

### Subsets

@mkapprule Subsets :nargs => 1:2  """
    Subsets(list)

all subsets of `list`, ordered by size, then by position of the elements in `list`.

    Subsets(list, n)

subsets with at most `n` elements.

    Subsets(list, [n])

subsets with exactly `n` elements.

    Subsets(list, [m, n])

subsets with `m` to `n` elements.
"""

@doap Subsets(x::Mxpr) = subsets(x, 0, length(x))
@doap Subsets(x::Mxpr, n::Integer) = subsets(x, 0, n)
@doap function Subsets(x::Mxpr, spec::Mxpr{:List})
    length(spec) == 1 && isa(spec[1], Integer) && return subsets(x, spec[1], spec[1])
    length(spec) == 2 && isa(spec[1], Integer) && isa(spec[2], Integer) && return subsets(x, spec[1], spec[2])
    mx
end

function subsets(x::Mxpr, m, n)
    h = mhead(x)
    res = newargs()
    for k in max(m, 0):min(n, length(x))
        for c in Combinatorics.combinations(margs(x), k)
            push!(res, mxpra(h, collect(Any, c)))
        end
    end
    MListA(res)
end

### IntegerPartitions

## The Mathematica "way" is not very convenient. It is clumsy to control what you
## want (regardless of the implementation here, it is clumsy for the user.) But, it
## is not clear how to avoid this kind of interface to julia `partitions`

## Setting "fixed" below increases speed by 3 or 5 times in some tests.

@mkapprule IntegerPartitions
@doap IntegerPartitions(n::Integer) = tolistoflistsfixed(Combinatorics.partitions(n))
@doap IntegerPartitions(n::Integer, m::Integer) = _integer_partitions_range(n,1,m)

function _integer_partitions_range(n,m1,m2)
    a = collect(Combinatorics.partitions(n,m1))
    for i in (m1+1):m2
        c = collect(Combinatorics.partitions(n,i))
        isempty(c) && continue
        append!(a,c)
    end
    tolistoflists(a)
end

@doap IntegerPartitions(n::Integer, ls::ListT) = listofintegersq(ls) ?  _integer_partitions_list(mx,n,margs(ls)...) : mx
_integer_partitions_list(mx,n,m) = tolistoflistsfixed(collect(Combinatorics.partitions(n,m)))
_integer_partitions_list(mx,n,m1,m2) = _integer_partitions_range(n,m1,m2)
_integer_partitions_list(mx,n,m,args...) = mx

@mkapprule NumberOfPartitions nargs => 1  """
    NumberOfPartitions(n)

gives the number of integer partitions of `n`.
"""

@doap NumberOfPartitions(n::Integer) = n <= 405 ? length(Combinatorics.partitions(n)) : bnpartitions(n)

## copied from partitions.jl. We just add the BigInt dict
## If n > 405, we need BigInt.
## We intentionally eschew type stability.
bnpartitions(n::Integer) = _bnpartitions_func(convert(Int,n))

let _bnpartitions = Dict{Int,BigInt}()
    global _bnpartitions_func
    function _bnpartitions_func(n::Int)
        if n < 0
            0
        elseif n < 2
            1
        elseif (np = get(_bnpartitions, n, 0)) > 0
            np
        else
            np = 0
            sgn = 1
            for k = 1:n
                np += sgn * (bnpartitions(n - (k * (3k - 1)) >> 1) + bnpartitions(n - (k * (3k + 1)) >> 1))
                sgn = -sgn
            end
            _bnpartitions[convert(Int,n)] = np
        end
    end
end

### Named polynomial sequences.

# Fibonacci and Lucas polynomials. These were loaded on first use with
# @runtime_include, which no longer worked. Load them with Symata instead.
include("PolynomialSequences.jl")

### Fibonacci

@mkapprule Fibonacci nargs => 1:2

@doap function Fibonacci(n::Integer)
    n < 0 && return mx
    Combinatorics.fibonaccinum(n)
end

# The choice of n <= 92 is arbitrary. This is where evaluation with x = 1 causes Int overflow
@doap function Fibonacci(n::Integer,x)
    n < 0 && return mx
    p =  n <= 92 ? fibpoly(n) :
          fibpoly(big(n))
    fromjuliaPolynomial(p,x)
end

# Fibbonaci is a misspelling, kept so that existing code continues to work.
@sjdoc Fibbonaci """
    Fibbonaci(n)

a misspelling of `Fibonacci`, kept so that existing code still works.
"""

@mkapprule Fibbonaci nargs => 1:2
@doap Fibbonaci(n) = mxpr(:Fibonacci, n)
@doap Fibbonaci(n, x) = mxpr(:Fibonacci, n, x)

### LucasL

@mkapprule LucasL nargs => 1:2

@doap function LucasL(n::Integer)
    n < 0 && return mx
    Combinatorics.lucasnum(n)
end

@doap function LucasL(n::Integer,x)
    n < 0 && return mx
    p =  n <= 90 ? lucaspoly(n) :
          lucaspoly(big(n))
    fromjuliaPolynomial(p,x)
end

### Interface to Julia Polynomials.jl

## TODO: why do we have to do mergesyms here, but not when "var" is a Mxpr, as below
## ... a method is missing in evaluation.jl ?
function fromjuliaPolynomial(p::Polynomials.Polynomial, var::Symbol)
    res = _fromjuliaPolynomial(p,var)
    mergesyms(res,var)  # force evaluation when var changes.
    if isa(res,Mxpr)
        a = margs(res)
        foreach(setfixed, a)
    end
    setfixed(res)
end

## symbols are merged correctly automatically.
## TODO: It is probably faster to merge symbols here
function fromjuliaPolynomial(p::Polynomials.Polynomial, var)
    _fromjuliaPolynomial(p,var)
end

function _fromjuliaPolynomial(p::Polynomials.Polynomial, var)
    cs = Polynomials.coeffs(p)
    nc = length(cs)
    nargs = newargs()
    if nc > 0
        if cs[1] != 0
            push!(nargs,cs[1])
        end
    end
    if nc > 1
        if cs[2] > 1
            push!(nargs, mmul(cs[2], var))
        elseif cs[2] == 1
            push!(nargs,var)
        end
    end
    for i in 3:length(cs)
        c = cs[i]
        c == 0 && continue
        n = i - 1
        push!(nargs, _monomial(var, c, n))
    end
    mxpra(:Plus,nargs)
end

## assumes n != 0,  n != 1
function _monomial(var,c,n)
    if c == 1
        mpow(var,n)
    else
        mmul(c, mpow(var, n))
    end
end
