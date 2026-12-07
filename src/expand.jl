#### Expand

# Expand follows Mathematica, not SymPy. It distributes products over sums and expands positive
# integer powers of sums, at the top level only: in sums, products and powers. It does not look
# inside other heads (`f((a+b)^2)` is unchanged), does not expand denominators (negative powers),
# and does not rewrite exponentials or logarithms. SymPy's `expand` does all of these. With
# options, `Expand` still calls SymPy (see the docstring).

@sjdoc Expand """
    Expand(expr)

expand products and positive integer powers in `expr`.

`Expand` works at the top level of `expr`: on sums, products and powers. It does not expand
inside other functions, expand denominators, or rewrite exponentials and logarithms, so
`Expand(f((a+b)^2))`, `Expand(1/(a+b)^2)` and `Expand(Exp(x+y))` are unchanged.

    Expand(expr, patt)

leave unexpanded the parts of `expr` that are free of `patt`.

`Expand` threads over lists, equations, inequalities and logic functions.

    Expand(expr, opt => val, ...)

call SymPy's `expand`, with options such as `Complex => True`. SymPy also expands
inside functions and rewrites exponentials, powers of products and logarithms.
`Expand(Exp(x + y), deep => True)`, for example, gives `E^x*E^y`.
"""

const EXPAND_THREAD_HEADS = (:List, :Equal, :Unequal, :Less, :LessEqual, :Greater,
                             :GreaterEqual, :And, :Or, :Not, :Xor)

@builtin function apprules(mx::Mxpr{:Expand})
    n = length(mx)
    n == 0 && return mx
    any(a -> is_Mxpr(a, :Rule), margs(mx)) && return expand_sympy(mx)
    n > 2 && return mx
    x = mx[1]
    if x isa Mxpr && mhead(x) in EXPAND_THREAD_HEADS
        rest = margs(mx)[2:end]
        return doeval(mxpr(mhead(x), mapmargs(a -> doeval(mxpr(:Expand, a, rest...)), margs(x))))
    end
    pat = n == 2 ? compile_pattern(mx[2]) : nothing
    return expand_sum(expand_terms(x, pat))
end

function expand_sympy(mx)
    kws = Dict()
    nargs = sjtopy_kw(mx, kws)
    res = isempty(kws) ? sympy.expand(nargs...) : sympy.expand(nargs...; pykws(kws)...)
    return pytosj(res)
end

# `ExpandA` was a partial Julia version of `Expand`, kept as an alias.
@sjdoc ExpandA """
    ExpandA(expr)

the same as `Expand(expr)`. Kept for compatibility.
"""
@builtin apprules(mx::Mxpr{:ExpandA}) = doeval(mxpr(:Expand, margs(mx)...))

# The expanded terms of `x`, each one evaluated. `pat` is a compiled pattern, or `nothing`; a
# part free of `pat` is not expanded.
function expand_terms(x, pat)
    x isa Mxpr || return Any[x]
    h = mhead(x)
    (h === :Plus || h === :Times || h === :Power) || return Any[x]
    (pat !== nothing && freeq_heads(x, pat)) && return Any[x]
    if h === :Plus
        terms = Any[]
        for t in margs(x)
            append!(terms, expand_terms(t, pat))
        end
        return terms
    elseif h === :Times
        return expand_product(x, pat)
    else
        return expand_power(x, pat)
    end
end

# Distribute the product over the terms of its factors. The sums are multiplied one at a time,
# combining like terms after each, which keeps the intermediate lists short. Factors that are
# not sums multiply each term at the end.
function expand_product(x, pat)
    rest = Any[]
    sums = Vector{Any}[]                # term lists of the factors that expand to sums
    changed = false
    for f in margs(x)
        fterms = expand_terms(f, pat)
        if length(fterms) == 1
            fterms[1] === f || (changed = true)
            push!(rest, fterms[1])
        else
            changed = true
            push!(sums, fterms)
        end
    end
    changed || return Any[x]
    isempty(sums) && return Any[expand_times(rest)]
    terms = sums[1]
    for i in 2:length(sums)
        prods = Any[expand_times(Any[a, b]) for a in terms for b in sums[i]]
        # The caller combines the last product's terms.
        terms = i < length(sums) ? sum_terms(expand_sum(prods)) : prods
    end
    isempty(rest) && return terms
    return Any[expand_times(push!(copy(rest), t)) for t in terms]
end

sum_terms(s) = is_Mxpr(s, :Plus) ? copy(margs(s)) : Any[s]

expand_times(facs) = length(facs) == 1 ? facs[1] : doeval(mxpr(:Times, facs))

function expand_sum(terms)
    isempty(terms) && return 0
    length(terms) == 1 && return terms[1]
    return doeval(mxpr(:Plus, terms))
end

# Expand b^n for a positive integer n by the multinomial theorem.
function expand_power(x, pat)
    n = expt(x)
    (n isa Integer && n > 1) || return Any[x]
    bterms = expand_terms(base(x), pat)
    length(bterms) == 1 && return Any[x]
    m = length(bterms)
    terms = Any[]
    ks = zeros(Int, m)
    multinomial_terms!(terms, bterms, ks, 1, Int(n), big(1), Int(n))
    return terms
end

# Fill ks[i:end] with all ways to place `left` among the bases i..m; `coef` is the
# multinomial coefficient of the choices so far.
function multinomial_terms!(terms, bterms, ks, i, left, coef, n)
    m = length(bterms)
    if i == m
        ks[m] = left
        facs = Any[_narrowbig(coef)]
        for j in 1:m
            k = ks[j]
            k == 0 && continue
            push!(facs, k == 1 ? bterms[j] : mxpr(:Power, bterms[j], k))
        end
        push!(terms, doeval(mxpr(:Times, facs)))
        return
    end
    for k in left:-1:0
        ks[i] = k
        multinomial_terms!(terms, bterms, ks, i + 1, left - k, coef * binomial(big(left), k), n)
    end
end
