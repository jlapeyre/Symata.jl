#### Collect

@sjdoc Collect """
    Collect(expr, x)

collect together terms of `expr` that involve the same power of objects matching `x`. The
parts of `expr` that contain `x` are expanded first.

    Collect(expr, [x, y, ...])

collect in `x`, then collect each coefficient in `y`, and so on.

    Collect(expr, x, h)

apply `h` to each coefficient.

`Collect` maps over a list in its first argument.

`x` may be a product: `Collect(a*x*Log(x) + b*x*Log(x), x*Log(x))` is `(a + b)*x*Log(x)`.
If `x` is a power `b^e`, powers `b^g` with `g/e` an integer are collected as powers of `x`:
`Collect(a*Exp(2x) + b*Exp(2x), Exp(x))` is `(a + b)*E^(2x)`.
"""

@builtin function apprules(mx::Mxpr{:Collect})
    (length(mx) == 2 || length(mx) == 3) || return mx
    h = length(mx) == 3 ? mx[3] : nothing
    if is_Mxpr(mx[1], :List)
        return mxpr(:List, mapmargs(e -> collect_expr(e, mx[2], h), margs(mx[1])))
    end
    return collect_expr(mx[1], mx[2], h)
end

function collect_expr(expr, target, h)
    if is_Mxpr(target, :List)
        isempty(target) && return expr
        rest = length(target) == 1 ? nothing : mxpr(:List, margs(target)[2:end])
        return collect_one(expr, target[1], (c -> rest === nothing ? collect_apply(h, c) : collect_expr(c, rest, h)))
    end
    return collect_one(expr, target, c -> collect_apply(h, c))
end

collect_apply(h, c) = h === nothing ? c : doeval(mxpr(h, c))

# Collect `expr` in `target`; `fcoef` is applied to each collected coefficient, and to the part
# free of `target`.
function collect_one(expr, target, fcoef)
    pat = compile_pattern(target)
    e = doeval(mxpr(:Expand, expr, collect_expand_pattern(target)))
    keys = Any[]
    coefs = Vector{Any}[]
    free = Any[]
    for t in (is_Mxpr(e, :Plus) ? margs(e) : (e,))
        (k, c) = collect_split(t, target, pat)
        if k === nothing
            push!(free, t)
            continue
        end
        i = findfirst(x -> x == k, keys)
        if i === nothing
            push!(keys, k)
            push!(coefs, Any[c])
        else
            push!(coefs[i], c)
        end
    end
    terms = Any[]
    isempty(free) || push!(terms, fcoef(expand_sum(free)))
    for (k, cs) in zip(keys, coefs)
        push!(terms, doeval(mxpr(:Times, fcoef(expand_sum(cs)), k)))
    end
    return expand_sum(terms)
end

# Expand only the parts that contain the objects whose powers are collected.
function collect_expand_pattern(target)
    if is_Mxpr(target, :Times)
        return mxpr(:Alternatives, mapmargs(collect_power_base, margs(target)))
    end
    return collect_power_base(target)
end
collect_power_base(x) = is_Mxpr(x, :Power) ? base(x) : x

# Split a term into (power of target, coefficient), or (nothing, t) if it has no power of target.
function collect_split(t, target, pat)
    is_Mxpr(target, :Times) && return collect_split_product(t, target)
    facs = is_Mxpr(t, :Times) ? margs(t) : (t,)
    k = Any[]
    c = Any[]
    for f in facs
        push!(collect_is_power(f, target, pat) ? k : c, f)
    end
    isempty(k) && return (nothing, t)
    return (expand_times(k), isempty(c) ? 1 : expand_times(c))
end

function collect_is_power(f, target, pat)
    cmatch(f, pat) && return true
    is_Mxpr(f, :Power) && cmatch(base(f), pat) && return true
    if is_Mxpr(target, :Power) && is_Mxpr(f, :Power) && base(f) == base(target)
        r = doeval(mxpr(:Times, expt(f), mxpr(:Power, expt(target), -1)))
        return r isa Integer
    end
    return false
end

# A product target: the term contains target^k for the largest k >= 1 such that every factor
# of the target occurs in the term with at least k times its (numeric) exponent.
function collect_split_product(t, target)
    tf = collect_exponents(t)
    k = typemax(Int)
    for (b, e) in collect_exponents(target)
        i = findfirst(p -> p[1] == b, tf)
        i === nothing && return (nothing, t)
        te = tf[i][2]
        (te isa Real && e isa Real && e > 0) || return (nothing, t)
        k = min(k, floor(Int, te / e))
    end
    k >= 1 || return (nothing, t)
    key = doeval(mxpr(:Power, target, k))
    return (key, doeval(mxpr(:Times, t, mxpr(:Power, key, -1))))
end

collect_exponents(x) = [is_Mxpr(f, :Power) ? (base(f), expt(f)) : (f, 1)
                        for f in (is_Mxpr(x, :Times) ? margs(x) : (x,))]

#### CoefficientList

@sjdoc CoefficientList """
    CoefficientList(poly, x)

return the list of coefficients of powers of `x` in `poly`, starting with `x^0`.

    CoefficientList(poly, [x, y, ...])

return an array of the coefficients of `x^i*y^j*...`, padded with zeros.

`poly` must be a polynomial in the variables; otherwise `CoefficientList` returns unevaluated.
"""

@builtin function apprules(mx::Mxpr{:CoefficientList})
    length(mx) == 2 || return mx
    vars = is_Mxpr(mx[2], :List) ? collect(margs(mx[2])) : Any[mx[2]]
    isempty(vars) && return mx
    cl = coefficient_lists(mx[1], vars)
    cl === nothing && return mx
    dims = Int[]
    coeflist_dims!(dims, cl, 1)
    return coeflist_mxpr(cl, dims, 1)
end

# Nested Julia vectors of coefficients, or nothing if `p` is not a polynomial in `vars`.
function coefficient_lists(p, vars)
    cl = coefficient_list(p, vars[1])
    (cl === nothing || length(vars) == 1) && return cl
    out = Any[]
    for c in cl
        sub = coefficient_lists(c, vars[2:end])
        sub === nothing && return nothing
        push!(out, sub)
    end
    return out
end

function coefficient_list(p, x)
    pat = compile_pattern(x)
    e = doeval(mxpr(:Expand, p, x))
    e == 0 && return Any[]
    bydeg = Dict{Int,Vector{Any}}()
    for t in (is_Mxpr(e, :Plus) ? margs(e) : (e,))
        d = 0
        c = Any[]
        for f in (is_Mxpr(t, :Times) ? margs(t) : (t,))
            if f == x
                d += 1
            elseif is_Mxpr(f, :Power) && base(f) == x && expt(f) isa Integer && expt(f) >= 0
                d += Int(expt(f))
            elseif freeq_heads(f, pat)
                push!(c, f)
            else
                return nothing
            end
        end
        push!(get!(bydeg, d, Any[]), isempty(c) ? 1 : expand_times(c))
    end
    return Any[haskey(bydeg, d) ? expand_sum(bydeg[d]) : 0 for d in 0:maximum(keys(bydeg))]
end

# Largest length at each level of nesting.
function coeflist_dims!(dims, cl, level)
    length(dims) < level && push!(dims, 0)
    dims[level] = max(dims[level], length(cl))
    for c in cl
        c isa Vector{Any} && coeflist_dims!(dims, c, level + 1)
    end
end

# Build the List, padding each level with zeros to the size in dims.
function coeflist_mxpr(cl, dims, level)
    args = newargs()
    for i in 1:dims[level]
        c = i <= length(cl) ? cl[i] : (level < length(dims) ? Any[] : 0)
        push!(args, level < length(dims) ? coeflist_mxpr(c, dims, level + 1) : c)
    end
    return mxpr(:List, args)
end
