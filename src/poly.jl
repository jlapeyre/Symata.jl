#### Sparse multivariate polynomials

# The polynomial layer behind Together, Cancel and Apart. It knows nothing about Symata
# expressions: `ratfun.jl` converts between expressions and these polynomials.
#
# An `SPoly{T}` is a polynomial in `n` variables with coefficients of type `T`, a field:
# Rational{BigInt}, Complex{Rational{BigInt}}, or a floating point type. Terms are sorted in
# decreasing lexicographic order of their exponent vectors (variable 1 most significant), have
# nonzero coefficients, and their exponent vectors are never mutated after construction.
#
# GCD works over the field of coefficients and returns a monic result (leading coefficient 1).
# Over floating point coefficients it finds only identical factors. The multivariate GCD is
# the primitive polynomial remainder sequence in the first variable that occurs, with contents
# computed recursively in the remaining variables.

struct SPoly{T}
    n::Int
    exps::Vector{Vector{Int}}
    coefs::Vector{T}
end

const PolyExact = Union{Rational{BigInt}, Complex{Rational{BigInt}}}
isexactcoef(::Type{T}) where T = T <: PolyExact

Base.zero(p::SPoly{T}) where T = SPoly{T}(p.n, Vector{Int}[], T[])
spzero(::Type{T}, n) where T = SPoly{T}(n, Vector{Int}[], T[])
spconst(::Type{T}, n, c) where T = iszero(c) ? spzero(T, n) : SPoly{T}(n, [zeros(Int, n)], T[c])
Base.one(p::SPoly{T}) where T = spconst(T, p.n, one(T))
function spvar(::Type{T}, n, i, d=1) where T
    e = zeros(Int, n)
    e[i] = d
    SPoly{T}(n, [e], T[one(T)])
end
spmonomial(::Type{T}, e::Vector{Int}, c) where T = SPoly{T}(length(e), [e], T[c])

Base.iszero(p::SPoly) = isempty(p.coefs)
Base.length(p::SPoly) = length(p.coefs)
isconstpoly(p::SPoly) = iszero(p) || (length(p) == 1 && all(iszero, p.exps[1]))
constvalue(p::SPoly{T}) where T = iszero(p) ? zero(T) : p.coefs[1]
isonepoly(p::SPoly) = isconstpoly(p) && isone(constvalue(p))

Base.:(==)(p::SPoly, q::SPoly) = p.exps == q.exps && p.coefs == q.coefs
Base.hash(p::SPoly, h::UInt) = hash(p.coefs, hash(p.exps, h))

# Leading coefficient in the lex order.
leadcoef(p::SPoly{T}) where T = iszero(p) ? zero(T) : p.coefs[1]

# Degree in variable k; -1 for the zero polynomial.
function degree_in(p::SPoly, k)
    d = -1
    for e in p.exps
        e[k] > d && (d = e[k])
    end
    return d
end

totaldegree(p::SPoly) = iszero(p) ? -1 : maximum(sum, p.exps)
hasvar(p::SPoly, k) = any(e -> e[k] != 0, p.exps)
usedvars(p::SPoly) = [k for k in 1:p.n if hasvar(p, k)]

#### Arithmetic

function Base.:+(p::SPoly{T}, q::SPoly{T}) where T
    iszero(p) && return q
    iszero(q) && return p
    exps = Vector{Int}[]
    coefs = T[]
    i, j = 1, 1
    np, nq = length(p), length(q)
    sizehint!(exps, np + nq)
    sizehint!(coefs, np + nq)
    while i <= np && j <= nq
        c = cmp(p.exps[i], q.exps[j])
        if c > 0
            push!(exps, p.exps[i]); push!(coefs, p.coefs[i]); i += 1
        elseif c < 0
            push!(exps, q.exps[j]); push!(coefs, q.coefs[j]); j += 1
        else
            s = p.coefs[i] + q.coefs[j]
            if !iszero(s)
                push!(exps, p.exps[i]); push!(coefs, s)
            end
            i += 1; j += 1
        end
    end
    while i <= np
        push!(exps, p.exps[i]); push!(coefs, p.coefs[i]); i += 1
    end
    while j <= nq
        push!(exps, q.exps[j]); push!(coefs, q.coefs[j]); j += 1
    end
    return SPoly{T}(p.n, exps, coefs)
end

Base.:-(p::SPoly{T}) where T = SPoly{T}(p.n, p.exps, T[-c for c in p.coefs])
Base.:-(p::SPoly{T}, q::SPoly{T}) where T = p + (-q)

function scale(p::SPoly{T}, c) where T
    iszero(c) && return zero(p)
    isone(c) && return p
    return SPoly{T}(p.n, p.exps, T[a * c for a in p.coefs])
end

# Multiply by the monomial c*x^e.
function mulmonomial(p::SPoly{T}, e::Vector{Int}, c) where T
    iszero(c) && return zero(p)
    return SPoly{T}(p.n, [a .+ e for a in p.exps], T[a * c for a in p.coefs])
end

function Base.:*(p::SPoly{T}, q::SPoly{T}) where T
    (iszero(p) || iszero(q)) && return zero(p)
    length(p) == 1 && return mulmonomial(q, p.exps[1], p.coefs[1])
    length(q) == 1 && return mulmonomial(p, q.exps[1], q.coefs[1])
    acc = Dict{Vector{Int},T}()
    for i in eachindex(p.coefs), j in eachindex(q.coefs)
        e = p.exps[i] .+ q.exps[j]
        acc[e] = get(acc, e, zero(T)) + p.coefs[i] * q.coefs[j]
    end
    return from_dict(T, p.n, acc)
end

function from_dict(::Type{T}, n, acc::Dict{Vector{Int},T}) where T
    exps = Vector{Int}[e for (e, c) in acc if !iszero(c)]
    sort!(exps, rev=true)
    return SPoly{T}(n, exps, T[acc[e] for e in exps])
end

function Base.:^(p::SPoly, k::Integer)
    k >= 0 || throw(DomainError(k, "negative power of a polynomial"))
    r = one(p)
    b = p
    while k > 0
        isodd(k) && (r = r * b)
        k >>= 1
        k > 0 && (b = b * b)
    end
    return r
end

# Partial derivative in variable k.
function derivative(p::SPoly{T}, k) where T
    exps = Vector{Int}[]
    coefs = T[]
    for (e, c) in zip(p.exps, p.coefs)
        e[k] == 0 && continue
        e2 = copy(e)
        e2[k] -= 1
        push!(exps, e2)
        push!(coefs, c * e[k])
    end
    # Lowering one exponent by one keeps the order of the remaining terms.
    return SPoly{T}(p.n, exps, coefs)
end

#### Division

# Divide by `b` in the lex order: `a = q*b + r` where no term of `r` is divisible by the
# leading term of `b`. In one variable this is ordinary division with remainder.
function spdivrem(a::SPoly{T}, b::SPoly{T}) where T
    iszero(b) && throw(DivideError())
    lb, cb = b.exps[1], b.coefs[1]
    qacc = Dict{Vector{Int},T}()
    rexps = Vector{Int}[]
    rcoefs = T[]
    w = a
    while !iszero(w)
        lw, cw = w.exps[1], w.coefs[1]
        if all(lw .>= lb)
            e = lw .- lb
            c = cw / cb
            qacc[e] = c
            w = w - mulmonomial(b, e, c)
        else
            push!(rexps, lw)
            push!(rcoefs, cw)
            w = SPoly{T}(w.n, w.exps[2:end], w.coefs[2:end])
        end
    end
    return (from_dict(T, a.n, qacc), SPoly{T}(a.n, rexps, rcoefs))
end

# `a/b` if `b` divides `a`, else `nothing`.
function spdivexact(a::SPoly{T}, b::SPoly{T}) where T
    iszero(b) && throw(DivideError())
    lb, cb = b.exps[1], b.coefs[1]
    qacc = Dict{Vector{Int},T}()
    w = a
    while !iszero(w)
        lw = w.exps[1]
        all(lw .>= lb) || return nothing
        e = lw .- lb
        c = w.coefs[1] / cb
        qacc[e] = c
        w = w - mulmonomial(b, e, c)
        if !isexactcoef(T) && !iszero(w) && w.exps[1] == lw
            return nothing              # leading term did not cancel in floating point
        end
    end
    return from_dict(T, a.n, qacc)
end

function divexact(a::SPoly, b::SPoly)
    q = spdivexact(a, b)
    q === nothing && error("divexact: polynomial division is not exact")
    return q
end

monic(p::SPoly) = iszero(p) ? p : scale(p, inv(leadcoef(p)))

#### Coefficients in one variable

# Coefficients of powers of variable k: c[d+1] is the coefficient of x_k^d, free of x_k.
function coeffs_in(p::SPoly{T}, k) where T
    d = degree_in(p, k)
    cs = [Pair{Vector{Vector{Int}},Vector{T}}(Vector{Int}[], T[]) for _ in 0:d]
    for (e, c) in zip(p.exps, p.coefs)
        e2 = copy(e)
        e2[k] = 0
        push!(cs[e[k]+1].first, e2)
        push!(cs[e[k]+1].second, c)
    end
    # Zeroing one exponent keeps lex order among terms with the same power of x_k.
    return [SPoly{T}(p.n, c.first, c.second) for c in cs]
end

# Leading coefficient in variable k, a polynomial free of x_k.
leadcoef_in(p::SPoly, k) = coeffs_in(p, k)[end]

# The pseudo-remainder of `a` by `b` in variable k.
function prem(a::SPoly{T}, b::SPoly{T}, k) where T
    db = degree_in(b, k)
    lb = leadcoef_in(b, k)
    r = a
    while !iszero(r)
        dr = degree_in(r, k)
        dr < db && break
        lr = leadcoef_in(r, k)
        e = zeros(Int, a.n)
        e[k] = dr - db
        r = lb * r - mulmonomial(lr * b, e, one(T))
    end
    return r
end

# Content in variable k: the monic GCD of the coefficients of powers of x_k.
function content_in(p::SPoly, k)
    g = zero(p)
    for c in coeffs_in(p, k)
        iszero(c) && continue
        g = spgcd(g, c)
        isonepoly(g) && break
    end
    return g
end

# Primitive part in variable k, made monic.
function primpart_in(p::SPoly, k)
    iszero(p) && return p
    return monic(divexact(p, content_in(p, k)))
end

#### GCD

# Monic GCD over the coefficient field.
function spgcd(a::SPoly{T}, b::SPoly{T}) where T
    iszero(a) && return monic(b)
    iszero(b) && return monic(a)
    if !isexactcoef(T)
        ma, mb = monic(a), monic(b)
        return ma == mb ? ma : one(a)
    end
    (isconstpoly(a) || isconstpoly(b)) && return one(a)
    length(a) == 1 && return monomial_gcd(a, b)
    length(b) == 1 && return monomial_gcd(b, a)
    k = findfirst(i -> hasvar(a, i) || hasvar(b, i), 1:a.n)
    da, db = degree_in(a, k), degree_in(b, k)
    da == 0 && return spgcd(a, content_in(b, k))
    db == 0 && return spgcd(content_in(a, k), b)
    ca, cb = content_in(a, k), content_in(b, k)
    gc = spgcd(ca, cb)
    pa, pb = monic(divexact(a, ca)), monic(divexact(b, cb))
    da < db && ((pa, pb) = (pb, pa))
    while !iszero(pb)
        if degree_in(pb, k) == 0
            pa = one(a)                 # pb is primitive and free of x_k: the GCD is 1
            break
        end
        r = prem(pa, pb, k)
        pa = pb
        pb = iszero(r) ? r : primpart_in(r, k)
    end
    return monic(gc * pa)
end

# GCD of the monomial m and p: the smallest power of each variable.
function monomial_gcd(m::SPoly{T}, p::SPoly) where T
    e = copy(m.exps[1])
    for pe in p.exps
        e .= min.(e, pe)
    end
    return spmonomial(T, e, one(T))
end

# Extended GCD in one variable (univariate polynomials, n may be larger but only one variable
# occurs): returns (g, s, t) with s*a + t*b = g, g monic.
function spgcdx(a::SPoly{T}, b::SPoly{T}) where T
    r0, r1 = a, b
    s0, s1 = one(a), zero(a)
    t0, t1 = zero(a), one(a)
    while !iszero(r1)
        q, r = spdivrem(r0, r1)
        r0, r1 = r1, r
        s0, s1 = s1, s0 - q * s1
        t0, t1 = t1, t0 - q * t1
    end
    c = inv(leadcoef(r0))
    return (scale(r0, c), scale(s0, c), scale(t0, c))
end

#### Squarefree decomposition

# Yun's algorithm in variable k for p primitive in x_k: returns [(f, m), ...] with p equal to
# a constant times the product of f^m, each f squarefree and monic, pairwise coprime.
function squarefree_in(p::SPoly{T}, k) where T
    out = Tuple{SPoly{T},Int}[]
    dp = derivative(p, k)
    a = spgcd(p, dp)
    b = divexact(p, a)
    c = divexact(dp, a)
    d = c - derivative(b, k)
    i = 1
    while !isconstpoly(b)
        a = spgcd(b, d)
        isconstpoly(a) || push!(out, (monic(a), i))
        b = divexact(b, a)
        c = divexact(d, a)
        d = c - derivative(b, k)
        i += 1
    end
    return out
end

# Squarefree decomposition of p in all its variables; the constant factor is dropped.
function squarefree(p::SPoly{T}) where T
    (isconstpoly(p) || !isexactcoef(T)) && return isconstpoly(p) ? Tuple{SPoly{T},Int}[] : [(monic(p), 1)]
    k = findfirst(i -> hasvar(p, i), 1:p.n)
    c = content_in(p, k)
    out = squarefree_in(divexact(p, c), k)
    append!(out, squarefree(c))
    return out
end

#### Normal form for output

# Split p into (u, q) with p = u*q, where for rational coefficients q has coprime integer
# coefficients and positive leading coefficient. For Gaussian rational coefficients the leading
# coefficient of q has positive real part and nonnegative imaginary part. Floating point: q
# is p and u is 1.
function primitive_normal(p::SPoly{T}) where T
    iszero(p) && return (zero(T), p)
    isexactcoef(T) || return (one(T), p)
    den = big(1)
    num = big(0)
    for c in p.coefs
        for x in (real(c), imag(c))
            iszero(x) && continue
            den = lcm(den, denominator(x))
            num = gcd(num, numerator(x))
        end
    end
    u = T(num // den)
    lc = leadcoef(p) / u
    if T <: Complex
        # Rotate by a unit (1, i, -1, -i) so that real(lc) > 0 and imag(lc) >= 0.
        while !(real(lc) > 0 && imag(lc) >= 0)
            u *= im
            lc /= im
        end
    elseif lc < 0
        u = -u
    end
    return (u, scale(p, inv(u)))
end

#### Linear factors over the rationals

# Rational roots of p, a polynomial in variable k only with rational coefficients, by the
# rational root test. Gives up (returns what it found) if the candidates are too many.
function rational_roots(p::SPoly{Rational{BigInt}}, k)
    cs = coeffs_in(p, k)
    all(isconstpoly, cs) || return Rational{BigInt}[]
    vals = Rational{BigInt}[constvalue(c) for c in cs]
    den = reduce(lcm, denominator.(vals))
    ints = [numerator(v * den) for v in vals]
    roots = Rational{BigInt}[]
    # Zero roots.
    lo = findfirst(!iszero, ints)
    lo > 1 && push!(roots, 0)
    ints = ints[lo:end]
    length(ints) < 2 && return roots
    a0, an = abs(ints[1]), abs(ints[end])
    (a0 > 10^12 || an > 10^12) && return roots
    d0 = divisors_big(a0)
    dn = divisors_big(an)
    length(d0) * length(dn) > 20000 && return roots
    seen = Set{Rational{BigInt}}()
    for pn in d0, qd in dn
        r = pn // qd
        r in seen && continue
        push!(seen, r)
        for s in (r, -r)
            evalpoly(s, ints) == 0 && push!(roots, s)
        end
    end
    return roots
end

function divisors_big(n::BigInt)
    ds = BigInt[1]
    for (pr, m) in Primes.factor(n)
        ds = [d * BigInt(pr)^i for d in ds for i in 0:m]
    end
    return ds
end
