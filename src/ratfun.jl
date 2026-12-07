#### Rational functions of expressions: Together, Cancel, Apart

# An expression is read as a rational function of generators: symbols and other expressions
# that are not sums, products, numbers or integer powers (`Sin(x)`, `f(a + b)`). Powers of a
# common base are read as integer powers of one generator, as Mathematica does: in
# `x^(1/2) + x^(3/2) + x` the generator is `x^(1/2)`; in `E^(-3x) + E^(2x)` it is `E^x`.
# A sum is a polynomial in the generators unless it is raised to a non-integer power somewhere
# in the expression, in which case it is a base like any other (`(1 + x)^(1/2)`).
#
# The coefficients are exact rationals, Gaussian rationals if `I` occurs, or floating point
# numbers if a float occurs (and then only identical factors cancel).
#
# A product is kept as a list of factors (`FRat`): a coefficient and monic polynomials raised
# to nonzero integer powers. Factored forms in the input are kept where nothing cancels.

#### Generators

# b^(n + r), n a rational number, is read as b^n * b^r: `x^(a + 1)` is `x*x^a`.
function ratsplitpow(e)
    is_Mxpr(e, :Power) || return nothing
    ex = expt(e)
    (is_Mxpr(ex, :Plus) && ex[1] isa Union{Integer,Rational}) || return nothing
    rest = length(ex) == 2 ? ex[2] : mxpr(:Plus, margs(ex)[2:end]...)
    return mxpr(:Times, mxpr(:Power, base(e), ex[1]), mxpr(:Power, base(e), rest))
end

# A power b^e is split as b^(c*s), c a rational number and s the rest of the exponent.
function ratpow_parts(e)
    if is_Mxpr(e, :Power)
        b, ex = base(e), expt(e)
        ex isa Union{Integer,Rational} && return (b, Rational{BigInt}(ex), 1)
        if is_Mxpr(ex, :Times) && ex[1] isa Union{Integer,Rational}
            rest = length(ex) == 2 ? ex[2] : mxpr(:Times, margs(ex)[2:end]...)
            return (b, Rational{BigInt}(ex[1]), rest)
        end
        ex isa Number && return (e, big(1)//1, 1)     # float or complex exponent: opaque
        return (b, big(1)//1, ex)
    end
    return (e, big(1)//1, 1)
end

# A family of powers of one base b with the same symbolic part s of the exponent. Its
# generator is b^(g*s), where g is the GCD of the rational parts c of the exponents.
mutable struct RatFamily
    b::Any
    s::Any
    g::Rational{BigInt}
    poly::Bool             # a sum with only integer powers: a polynomial, not a generator
    var::Int               # index of the generator
end

mutable struct RatCtx
    fams::Vector{RatFamily}
    gens::Vector{Any}
    hascomplex::Bool
    hasfloat::Bool
    hasbigfloat::Bool
end

function findfamily(ctx::RatCtx, b, s)
    for f in ctx.fams
        f.b == b && f.s == s && return f
    end
    return nothing
end

function addoccurrence!(ctx::RatCtx, b, c, s)
    f = findfamily(ctx, b, s)
    ispoly = is_Mxpr(b, (:Plus, :Times)) && s == 1 && isinteger(c)
    if f === nothing
        push!(ctx.fams, RatFamily(b, s, abs(c), ispoly, 0))
    else
        f.g = gcd(f.g, abs(c))
        f.poly &= ispoly
    end
end

function ratscan!(ctx::RatCtx, e)
    if e isa Number
        e isa Complex && (ctx.hascomplex = true)
        if e isa Union{AbstractFloat,Complex{<:AbstractFloat}}
            ctx.hasfloat = true
            real(e) isa BigFloat && (ctx.hasbigfloat = true)
        end
    elseif is_Mxpr(e, :Plus)
        addoccurrence!(ctx, e, big(1)//1, 1)
        foreach(a -> ratscan!(ctx, a), margs(e))
    elseif is_Mxpr(e, :Times)
        foreach(a -> ratscan!(ctx, a), margs(e))
    elseif (sp = ratsplitpow(e)) !== nothing
        ratscan!(ctx, sp)
    else
        (b, c, s) = ratpow_parts(e)
        addoccurrence!(ctx, b, c, s)
        # The base of an integer power of a sum or product is read as a polynomial unless
        # the base also occurs with a non-integer power (checked after the scan).
        if s == 1 && isinteger(c) && is_Mxpr(b, (:Plus, :Times))
            foreach(a -> ratscan!(ctx, a), margs(b))
        end
    end
end

function ratcontext(exprs...)
    ctx = RatCtx(RatFamily[], Any[], false, false, false)
    foreach(e -> ratscan!(ctx, e), exprs)
    filter!(f -> !f.poly, ctx.fams)
    # With a numeric exponent, the generator is b itself or b^(1/m): `x` in `x^2 + x^4`.
    for f in ctx.fams
        f.s == 1 && (f.g = gcd(f.g, 1))
    end
    # Sort the generators in canonical order: the first is the most significant in the lex
    # order, which decides the sign of each factor in the output.
    for f in ctx.fams
        f.var = 0
        ex = f.s == 1 ? (isone(f.g) ? f.b : mxpr(:Power, f.b, _ratsimp(_narrowbig(f.g)))) :
            mxpr(:Power, f.b, mxpr(:Times, _ratsimp(_narrowbig(f.g)), f.s))
        push!(ctx.gens, doeval(ex))
    end
    perm = sortperm(ctx.gens, lt=jslexless)
    ctx.gens = ctx.gens[perm]
    for (i, j) in enumerate(perm)
        ctx.fams[j].var = i
    end
    return ctx
end

function ratcoeftype(ctx::RatCtx)
    R = ctx.hasfloat ? (ctx.hasbigfloat ? BigFloat : Float64) : Rational{BigInt}
    return ctx.hascomplex ? Complex{R} : R
end

ratcoef(::Type{T}, x) where T = T(x isa Integer ? big(x) : x isa Rational ? Rational{BigInt}(x) :
                                  x isa Complex{<:Union{Integer,Rational}} ?
                                  Complex{Rational{BigInt}}(x) : x)

#### Factored rational functions

mutable struct FRat{T}
    c::T
    fs::Vector{SPoly{T}}     # monic, not constant, distinct
    es::Vector{Int}          # nonzero
end

frconst(::Type{T}, c) where T = FRat{T}(c, SPoly{T}[], Int[])

function frpoly(p::SPoly{T}) where T
    isconstpoly(p) && return frconst(T, constvalue(p))
    return FRat{T}(leadcoef(p), [monic(p)], [1])
end

function frmulfactor!(a::FRat, f, e)
    e == 0 && return a
    i = findfirst(==(f), a.fs)
    if i === nothing
        push!(a.fs, f)
        push!(a.es, e)
    else
        a.es[i] += e
        if a.es[i] == 0
            deleteat!(a.fs, i)
            deleteat!(a.es, i)
        end
    end
    return a
end

function frmul!(a::FRat, b::FRat)
    a.c *= b.c
    for (f, e) in zip(b.fs, b.es)
        frmulfactor!(a, f, e)
    end
    return a
end

function frpow(a::FRat{T}, n::Integer) where T
    n == 0 && return frconst(T, one(T))
    c = n > 0 ? a.c^n : inv(a.c)^(-n)
    return FRat{T}(c, copy(a.fs), a.es .* n)
end

Base.iszero(a::FRat) = iszero(a.c)

# The numerator as a polynomial, expanded.
frnumer(a::FRat{T}, n) where T = prod((f^e for (f, e) in zip(a.fs, a.es) if e > 0); init=spconst(T, n, a.c))

#### Expression to FRat

mutable struct RatConv{T}
    ctx::RatCtx
    n::Int
    combined::Bool           # a sum with denominators was put over a common denominator
end

function tofrat(rc::RatConv{T}, e) where T
    e isa Number && return frconst(T, ratcoef(T, e))
    sp = ratsplitpow(e)
    sp === nothing || return tofrat(rc, sp)
    if is_Mxpr(e, :Times)
        r = frconst(T, one(T))
        for a in margs(e)
            frmul!(r, tofrat(rc, a))
        end
        return r
    end
    (b, c, s) = ratpow_parts(e)
    f = findfamily(rc.ctx, b, s)
    if f !== nothing
        k = Int(c / f.g)
        return FRat{T}(one(T), [spvar(T, rc.n, f.var)], [k])
    end
    if is_Mxpr(e, :Plus)
        return together_terms(rc, [tofrat(rc, a) for a in margs(e)])
    end
    # An integer power of a sum or product read as a polynomial.
    return frpow(tofrat(rc, b), Int(c))
end

#### Common denominator

# Put a sum of FRats over a common denominator and cancel. The denominator factors are made
# squarefree and refined to pairwise coprime factors; the numerator is expanded.
function together_terms(rc::RatConv{T}, ts::Vector{FRat{T}}) where T
    n = rc.n
    any(t -> any(<(0), t.es), ts) || return frpoly(sum(t -> frnumer(t, n), ts; init=spconst(T, n, zero(T))))
    rc.combined = true
    dens = SPoly{T}[]
    for t in ts, (f, e) in zip(t.fs, t.es)
        e < 0 && push!(dens, f)
    end
    basis = coprime_basis(squarefree_parts(dens))
    # Exponent of each basis factor in each term's denominator.
    E = zeros(Int, length(basis))
    tden = Vector{Vector{Int}}(undef, length(ts))
    for (i, t) in enumerate(ts)
        v = zeros(Int, length(basis))
        for (f, e) in zip(t.fs, t.es)
            e < 0 && (v .+= (-e) .* basis_exponents(f, basis))
        end
        tden[i] = v
        E .= max.(E, v)
    end
    N = spzero(T, n)
    for (i, t) in enumerate(ts)
        m = frnumer(t, n)
        for (j, b) in enumerate(basis)
            d = E[j] - tden[i][j]
            d > 0 && (m = m * b^d)
        end
        N = N + m
    end
    iszero(N) && return frconst(T, zero(T))
    return cancel_against(N, basis, E)
end

# Cancel the polynomial N against the denominator prod(basis .^ E), splitting basis factors
# that share only part of themselves with N.
function cancel_against(N::SPoly{T}, basis, E) where T
    dfs = SPoly{T}[]
    des = Int[]
    todo = collect(zip(basis, E))
    while !isempty(todo)
        (b, e) = pop!(todo)
        while e > 0
            g = spgcd(N, b)
            isconstpoly(g) && break
            N = divexact(N, g)
            if g == b
                e -= 1
            else
                e > 1 && push!(todo, (g, e - 1))
                b = divexact(b, g)
            end
        end
        if e > 0
            push!(dfs, b)
            push!(des, -e)
        end
    end
    r = frpoly(N)
    for (f, e) in zip(dfs, des)
        frmulfactor!(r, f, e)
    end
    return r
end

function squarefree_parts(ps::Vector{SPoly{T}}) where T
    out = SPoly{T}[]
    for p in ps, (f, _) in squarefree(p)
        push!(out, f)
    end
    return out
end

# A pairwise coprime list of monic polynomials such that each of `ps` is a product of powers
# of them.
function coprime_basis(ps::Vector{SPoly{T}}) where T
    basis = SPoly{T}[]
    for p in ps
        basis_insert!(basis, p)
    end
    return basis
end

function basis_insert!(basis, p)
    isconstpoly(p) && return
    p = monic(p)
    for (i, b) in enumerate(basis)
        g = spgcd(p, b)
        isconstpoly(g) && continue
        deleteat!(basis, i)
        basis_insert!(basis, g)
        basis_insert!(basis, divexact(b, g))
        basis_insert!(basis, divexact(p, g))
        return
    end
    push!(basis, p)
end

function basis_exponents(p, basis)
    v = zeros(Int, length(basis))
    for (j, b) in enumerate(basis)
        while true
            q = spdivexact(p, b)
            q === nothing && break
            p = q
            v[j] += 1
        end
    end
    isconstpoly(p) || error("basis_exponents: not a product of the basis")
    return v
end

#### Cancel numerator factors against denominator factors

# Split factors until every numerator factor is coprime to every denominator factor; the
# common parts cancel. With `sqfree`, denominator factors are also made squarefree.
function frcancel(a::FRat{T}; sqfree=false) where T
    r = frconst(T, a.c)
    for (f, e) in zip(a.fs, a.es)
        if sqfree && e < 0
            for (g, m) in squarefree(f)
                frmulfactor!(r, g, e * m)
            end
        else
            frmulfactor!(r, f, e)
        end
    end
    isexactcoef(T) || return r
    while true
        split = false
        for i in eachindex(r.fs), j in eachindex(r.fs)
            (r.es[i] > 0 && r.es[j] < 0) || continue
            g = spgcd(r.fs[i], r.fs[j])
            isconstpoly(g) && continue
            fi, ei, fj, ej = r.fs[i], r.es[i], r.fs[j], r.es[j]
            for k in sort([i, j], rev=true)
                deleteat!(r.fs, k)
                deleteat!(r.es, k)
            end
            for (f, e) in ((g, ei + ej), (divexact(fi, g), ei), (divexact(fj, g), ej))
                isconstpoly(f) || frmulfactor!(r, f, e)
            end
            split = true
            break
        end
        split || break
    end
    return r
end

#### FRat to expression

function ratnum_to_expr(x)
    if x isa Complex
        iszero(imag(x)) && return ratnum_to_expr(real(x))
        x isa Complex{Rational{BigInt}} && return _ratsimp(_narrowbig(x))
        return x
    end
    x isa Rational{BigInt} && return _ratsimp(_narrowbig(x))
    return x
end

function poly_to_expr(p::SPoly, gens)
    terms = Any[]
    for (e, c) in zip(p.exps, p.coefs)
        facs = Any[ratnum_to_expr(c)]
        for (k, d) in enumerate(e)
            d == 0 && continue
            push!(facs, d == 1 ? gens[k] : mxpr(:Power, gens[k], d))
        end
        push!(terms, length(facs) == 1 ? facs[1] : mxpr(:Times, facs...))
    end
    isempty(terms) && return 0
    return length(terms) == 1 ? terms[1] : mxpr(:Plus, terms...)
end

# Each factor is written with coprime integer coefficients and positive leading coefficient.
# When the numerator is a single polynomial, it takes a negative sign or a non-real factor
# from the coefficient, as in Mathematica.
function frat_to_expr(a::FRat{T}, gens) where T
    iszero(a.c) && return 0
    c = a.c
    nums = Tuple{SPoly{T},Int}[]
    dens = Tuple{SPoly{T},Int}[]
    for (f, e) in zip(a.fs, a.es)
        (u, q) = primitive_normal(f)
        c /= u^(-e)
        push!(e > 0 ? nums : dens, (q, e))
    end
    if length(nums) == 1 && nums[1][2] == 1
        if !isreal(c)
            nums[1] = (scale(nums[1][1], c), 1)
            c = one(T)
        elseif real(c) < 0
            nums[1] = (-nums[1][1], 1)
            c = -c
        end
    end
    facs = Any[ratnum_to_expr(c)]
    for (q, e) in nums
        push!(facs, e == 1 ? poly_to_expr(q, gens) : mxpr(:Power, poly_to_expr(q, gens), e))
    end
    for (q, e) in dens
        push!(facs, mxpr(:Power, poly_to_expr(q, gens), e))
    end
    return doeval(mxpr(:Times, facs...))
end

#### Entry points

function rat_convert(e)
    ctx = ratcontext(e)
    T = ratcoeftype(ctx)
    rc = RatConv{T}(ctx, length(ctx.gens), false)
    return (rc, tofrat(rc, e))
end

# Together of one expression (not a list or equation).
function together_expr(e)
    (e isa Number || e isa Symbol) && return e
    (rc, fr) = rat_convert(e)
    if !is_Mxpr(e, :Plus)
        fr2 = frcancel(fr, sqfree=true)
        # Nothing combined and nothing cancelled: leave the input as written.
        (!rc.combined && fr2.fs == fr.fs && fr2.es == fr.es) && return e
        fr = fr2
    end
    return frat_to_expr(fr, rc.ctx.gens)
end

function cancel_expr(e)
    (e isa Number || e isa Symbol) && return e
    if is_Mxpr(e, :Plus)
        return doeval(mxpr(:Plus, mapmargs(cancel_expr, margs(e))))
    end
    (rc, fr) = rat_convert(e)
    return frat_to_expr(frcancel(fr), rc.ctx.gens)
end

const RATFUN_THREAD_HEADS = EXPAND_THREAD_HEADS

function ratfun_apply(f, mx, sympyfunc)
    length(mx) == 0 && return mx
    if sympyfunc !== nothing && any(a -> is_Mxpr(a, :Rule), margs(mx))
        return ratfun_sympy(mx, sympyfunc)
    end
    x = mx[1]
    if x isa Mxpr && mhead(x) in RATFUN_THREAD_HEADS
        rest = margs(mx)[2:end]
        return doeval(mxpr(mhead(x), mapmargs(a -> doeval(mxpr(mhead(mx), a, rest...)), margs(x))))
    end
    return f(mx)
end

function ratfun_sympy(mx, sympyfunc)
    kws = Dict()
    nargs = sjtopy_kw(mx, kws)
    res = isempty(kws) ? sympyfunc(nargs...) : sympyfunc(nargs...; pykws(kws)...)
    return pytosj(res)
end

@sjdoc Together """
    Together(expr)

put the terms of a sum over a common denominator, and cancel common factors.

The numerator is expanded. The denominator is a product of squarefree factors that have no
common factors; factors that are common to several terms appear once:
`Together(1/(x^2 - 1) + 1/(x - 1))` is `(2 + x)/((-1 + x)*(1 + x))`.

`Together` does not look inside functions other than sums, products and powers. Powers of a
common base are combined: `Together(1/Sqrt(x) + 1/x)` is `(1 + x^(1/2))/x`.

`Together` threads over lists, equations, inequalities and logic functions.

    Together(expr, opt => val, ...)

call SymPy's `together`, for example with `Deep => True`.
"""

@builtin apprules(mx::Mxpr{:Together}) =
    ratfun_apply(m -> length(m) == 1 ? together_expr(m[1]) : m, mx, sympy.together)

@sjdoc Cancel """
    Cancel(expr)

cancel common factors in the numerator and denominator of `expr`.

`Cancel` acts on each term of a sum separately; use `Together` to combine terms. Factors are
split only as needed: `Cancel((x^2 - 1)^2/(x - 1))` is `(-1 + x)*(1 + x)^2`.

`Cancel` threads over lists, equations, inequalities and logic functions.
"""

@builtin apprules(mx::Mxpr{:Cancel}) =
    ratfun_apply(m -> length(m) == 1 ? cancel_expr(m[1]) : m, mx, sympy.cancel)

#### Apart

frcopy(a::FRat{T}) where T = FRat{T}(a.c, copy(a.fs), copy(a.es))

# Irreducible factors over the rationals of a squarefree monic polynomial in variable k only:
# linear factors from rational roots, and SymPy's factors of a remaining factor of degree 4 or
# more (of degree 2 or 3 it is irreducible). Other coefficient types: `p` itself.
function factor_univariate(p::SPoly{T}, k, rc) where T
    (T === Rational{BigInt} && degree_in(p, k) >= 2) || return [p]
    out = SPoly{T}[]
    for r in rational_roots(p, k)
        q = spdivexact(p, spvar(T, p.n, k) - spconst(T, p.n, r))
        q === nothing && continue
        push!(out, spvar(T, p.n, k) - spconst(T, p.n, r))
        p = q
    end
    if degree_in(p, k) >= 4
        fl = pytosj(sympy.factor_list(sjtopy(poly_to_expr(p, rc.ctx.gens))))
        for fm in margs(fl[2])
            fr = tofrat(rc, fm[1])
            append!(out, fr.fs)
        end
    elseif !isconstpoly(p)
        push!(out, p)
    end
    return out
end

# Denominator factors in one variable are written factored over the rationals.
function frfactor_denominators(a::FRat{T}, rc) where T
    r = frconst(T, a.c)
    for (f, e) in zip(a.fs, a.es)
        vs = usedvars(f)
        fs = (e < 0 && length(vs) == 1) ? factor_univariate(f, vs[1], rc) : [f]
        for g in fs
            frmulfactor!(r, g, e)
        end
    end
    return r
end

# Partial fractions of `e` in the generator `var` (the last generator in canonical order if
# `nothing`). Returns `(nothing, var)` when SymPy should do it: floating point coefficients,
# or a denominator factor that involves var and other variables.
function apart_expr(e, var)
    (e isa Number || e isa Symbol) && return e
    (rc, fr) = rat_convert(e)
    T = typeof(fr.c)
    gens = rc.ctx.gens
    k = var === nothing ? length(gens) : findfirst(g -> g == var, gens)
    isexactcoef(T) || return (nothing, k === nothing || k == 0 ? var : gens[k])
    fr = frcancel(fr, sqfree=true)
    if k === nothing || k == 0
        return frat_to_expr(frfactor_denominators(fr, rc), gens)
    end
    # Not a rational function of var: some other generator depends on it (`Log(x)`).
    pat = compile_pattern(gens[k])
    if any(i -> i != k && !freeq_heads(gens[i], pat), eachindex(gens))
        return frat_to_expr(frfactor_denominators(fr, rc), gens)
    end
    n = rc.n
    K = frconst(T, fr.c)                     # factors free of var
    N = spconst(T, n, one(T))
    ps = SPoly{T}[]
    ms = Int[]
    for (f, ex) in zip(fr.fs, fr.es)
        if !hasvar(f, k)
            frmulfactor!(K, f, ex)
        elseif ex > 0
            N = N * f^ex
        elseif usedvars(f) == [k]
            for g in factor_univariate(f, k, rc)
                push!(ps, g)
                push!(ms, -ex)
            end
        else
            return (nothing, gens[k])
        end
    end
    isempty(ps) && return frat_to_expr(frfactor_denominators(fr, rc), gens)
    K = frfactor_denominators(K, rc)
    D = prod(p^m for (p, m) in zip(ps, ms))
    (Q, R) = spdivrem(N, D)
    terms = Any[]
    for (ex, c) in zip(Q.exps, Q.coefs)
        t = frmul!(frcopy(K), frpoly(spmonomial(T, ex, c)))
        push!(terms, frat_to_expr(frcancel(t), gens))
    end
    for (p, m) in zip(ps, ms)
        A = p^m
        (_, s, _) = spgcdx(divexact(D, A), A)
        Ri = spdivrem(R * s, A)[2]
        for j in 0:m-1
            (Ri, a) = spdivrem(Ri, p)
            iszero(a) && continue
            t = frmul!(frcopy(K), frpoly(a))
            frmulfactor!(t, p, -(m - j))
            push!(terms, frat_to_expr(frcancel(t), gens))
        end
    end
    return doeval(mxpr(:Plus, terms...))
end

apart_sympy(args...) = sympy.apart(map(sjtopy, args)...).doit() |> pytosj

@sjdoc Apart """
    Apart(expr)
    Apart(expr, x)

write the rational function `expr` as a sum of a polynomial and terms with denominators that
are powers of irreducible polynomials in `x`. Other variables are treated as constants.
Without `x`, the last variable in canonical order is used.

Denominators are factored over the rationals. When `expr` is not a rational function of `x`
(`Apart(1/((x^2 - 1)*Log(x)), x)`), only its denominator is factored.

`Apart` threads over lists, equations, inequalities and logic functions.
"""

@builtin function apprules(mx::Mxpr{:Apart})
    ratfun_apply(mx, nothing) do m
        any(a -> is_Mxpr(a, :Rule), margs(m)) && return apart_sympy(margs(m)...)
        (length(m) == 1 || length(m) == 2) || return m
        r = apart_expr(m[1], length(m) == 2 ? m[2] : nothing)
        r isa Tuple || return r
        var = r[2]
        return var === nothing ? apart_sympy(m[1]) : apart_sympy(m[1], var)
    end
end
