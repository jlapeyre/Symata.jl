#### D and Derivative

# Differentiation follows Mathematica. `D(f(x), x)` for an `f` with no known derivative is
# `Derivative(1)(f)(x)`; a partial derivative of a function of several arguments is
# `Derivative(0, 1)(f)(x, y)`, and so on. `Derivative(n...)(f)` evaluates to a pure function when
# the derivative of `f` is known (a builtin in the table below, a pure function, or a symbol
# whose definition gives an expression free of `f`), so `Derivative(1)(Sin)(x)` is `Cos(x)`.

@sjdoc D """
    D(expr, x)

give the partial derivative of `expr` with respect to `x`. `x` may be a symbol or another
expression, such as `f(t)`.

    D(expr, [x, n])

give the `n`th derivative.

    D(expr, x, y, ...)

give the mixed derivative.

    D(expr, [[x, y, ...]])

give the gradient: the list of derivatives with respect to `x`, `y`, ....

The derivative of a function `f` with no known derivative is `Derivative(1)(f)(x)`, as in
Mathematica. `D` maps over lists and equations.
"""

@sjdoc Derivative """
    Derivative(n1, n2, ...)(f)

represents the derivative of `f` taken `n1` times with respect to the first argument, `n2` times
with respect to the second, and so on. If the derivative is known, it evaluates to a pure
function: `Derivative(1)(Sin)` is `Function(Cos(Slot(1)))`.
"""

const D_THREAD_HEADS = (:List, :Equal, :Unequal, :Less, :LessEqual, :Greater, :GreaterEqual)

@builtin function apprules(mx::Mxpr{:D})
    length(mx) == 0 && return mx
    e = mx[1]
    for spec in margs(mx)[2:end]
        e = d_spec(e, spec)
        e === nothing && return mx
    end
    return e
end

# Apply one specification: x, [x, n], or [[x, y, ...]]. Return `nothing` if it is not valid.
function d_spec(e, spec)
    if is_Mxpr(spec, :List)
        if length(spec) == 1 && is_Mxpr(spec[1], :List)
            return mxpr(:List, mapmargs(v -> d_spec(e, v), margs(spec[1])))
        end
        length(spec) == 2 || return d_invalid(spec)
        (x, n) = (spec[1], spec[2])
        (n isa Integer && n >= 0) || return d_invalid(spec)
        d_valid_var(x) || return d_invalid(x)
        for _ in 1:n
            e = d_deriv(e, x)
        end
        return e
    end
    d_valid_var(spec) || return d_invalid(spec)
    return d_deriv(e, spec)
end

d_valid_var(x) = !(x isa Number) && !is_Mxpr(x, :List)
function d_invalid(x)
    @symwarn("D: $(wrapout(x)) is not a valid variable.")
    return nothing
end

# The derivative of `e` with respect to `x`, evaluated.
function d_deriv(e, x)
    e == x && return 1
    d_free(e, x) && return 0
    e isa Mxpr || return 0
    h = mhead(e)
    if h === :Plus
        return doeval(mxpr(:Plus, mapmargs(t -> d_deriv(t, x), margs(e))))
    elseif h === :Times
        return d_product(e, x)
    elseif h === :Power
        return d_power(e, x)
    elseif h in D_THREAD_HEADS
        return doeval(mxpr(h, mapmargs(t -> d_deriv(t, x), margs(e))))
    end
    return d_function(e, x)
end

# True if `e` does not contain `x`, as an expression or a head.
function d_free(e, x)
    e == x && return false
    e isa Mxpr || return true
    d_free(mhead(e), x) || return false
    for a in margs(e)
        d_free(a, x) || return false
    end
    return true
end

function d_product(e, x)
    args = margs(e)
    terms = Any[]
    for i in eachindex(args)
        d_free(args[i], x) && continue
        facs = Any[args[j] for j in eachindex(args) if j != i]
        push!(facs, d_deriv(args[i], x))
        push!(terms, doeval(mxpr(:Times, facs)))
    end
    return expand_sum(terms)
end

function d_power(e, x)
    (b, n) = (base(e), expt(e))
    if d_free(n, x)            # n*b^(n-1)*b'
        return doeval(mxpr(:Times, n, mxpr(:Power, b, mxpr(:Plus, n, -1)), d_deriv(b, x)))
    elseif d_free(b, x)        # b^n*Log(b)*n'
        return doeval(mxpr(:Times, e, mxpr(:Log, b), d_deriv(n, x)))
    end
    # b^n*(n'*Log(b) + n*b'/b)
    return doeval(mxpr(:Times, e, mxpr(:Plus, mxpr(:Times, d_deriv(n, x), mxpr(:Log, b)),
                                        mxpr(:Times, n, d_deriv(b, x), mxpr(:Power, b, -1)))))
end

# Chain rule for f(u1, u2, ...): sum over i of (partial i of f)(u...) * D(ui, x).
function d_function(e, x)
    args = margs(e)
    terms = Any[]
    for i in eachindex(args)
        d_free(args[i], x) && continue
        push!(terms, doeval(mxpr(:Times, d_partial(e, i), d_deriv(args[i], x))))
    end
    return expand_sum(terms)
end

# The partial derivative of f(args...) with respect to argument i, evaluated.
function d_partial(e, i)
    h = mhead(e)
    n = length(e)
    if h isa Symbol
        t = d_table_entry(h, n, i)
        t === nothing || return doeval(fillslots(t, margs(e)))
    elseif is_Mxpr(h) && is_Mxpr(mhead(h), :Derivative) && length(h) == 1 && length(mhead(h)) == n
        # Derivative(n1, ...)(f)(args): add 1 to ni
        ns = Any[mhead(h)[j] + (j == i ? 1 : 0) for j in 1:n]
        return doeval(mxpr(mxpr(mxpr(:Derivative, ns), h[1]), margs(e)))
    end
    ns = Any[j == i ? 1 : 0 for j in 1:n]
    return doeval(mxpr(mxpr(mxpr(:Derivative, ns), h), margs(e)))
end

# Derivative(n1, ...)(f): a pure function if the derivative of f is known.
@headdispatch function do_GenHead(mx, head::Mxpr{:Derivative})
    length(mx) == 1 || return mx
    ns = margs(head)
    all(n -> n isa Integer && n >= 0, ns) || return mx
    f = mx[1]
    k = length(ns)
    all(iszero, ns) && return f
    slots = Any[mxpr(:Slot, j) for j in 1:k]
    if f isa Symbol
        g = doeval(mxpr(f, slots))
        if is_Mxpr(g) && mhead(g) === f
            # Not rewritten by a definition: known only for arguments in the table.
            all(j -> ns[j] == 0 || d_table_entry(f, k, j) !== nothing, 1:k) || return mx
        elseif !d_free(g, f)
            return mx
        end
    elseif is_Mxpr(f, :Function)
        g = doeval(mxpr(f, slots))
    else
        return mx
    end
    for j in 1:k, _ in 1:ns[j]
        g = d_deriv(g, slots[j])
    end
    return mxpr(:Function, g)
end

## Table of partial derivatives of builtin functions, in terms of Slot(1), Slot(2), ...
## Each entry: head => one expression per argument (nothing if not known). Entries are keyed
## by (head, number of arguments).

const D_TABLE_SRC = [
    # trigonometric and hyperbolic
    (:Sin, ["Cos(Slot(1))"]), (:Cos, ["-Sin(Slot(1))"]), (:Tan, ["Sec(Slot(1))^2"]),
    (:Cot, ["-Csc(Slot(1))^2"]), (:Sec, ["Sec(Slot(1))*Tan(Slot(1))"]),
    (:Csc, ["-Cot(Slot(1))*Csc(Slot(1))"]),
    (:ArcSin, ["1/Sqrt(1 - Slot(1)^2)"]), (:ArcCos, ["-1/Sqrt(1 - Slot(1)^2)"]),
    (:ArcTan, ["1/(1 + Slot(1)^2)"]), (:ArcCot, ["-1/(1 + Slot(1)^2)"]),
    (:ArcSec, ["1/(Slot(1)^2*Sqrt(1 - Slot(1)^(-2)))"]),
    (:ArcCsc, ["-1/(Slot(1)^2*Sqrt(1 - Slot(1)^(-2)))"]),
    (:Sinh, ["Cosh(Slot(1))"]), (:Cosh, ["Sinh(Slot(1))"]), (:Tanh, ["Sech(Slot(1))^2"]),
    (:Coth, ["-Csch(Slot(1))^2"]), (:Sech, ["-Sech(Slot(1))*Tanh(Slot(1))"]),
    (:Csch, ["-Coth(Slot(1))*Csch(Slot(1))"]),
    (:ArcSinh, ["1/Sqrt(1 + Slot(1)^2)"]),
    (:ArcCosh, ["1/(Sqrt(-1 + Slot(1))*Sqrt(1 + Slot(1)))"]),
    (:ArcTanh, ["1/(1 - Slot(1)^2)"]), (:ArcCoth, ["1/(1 - Slot(1)^2)"]),
    (:ArcSech, ["-1/(Slot(1)*(1 + Slot(1))*Sqrt((1 - Slot(1))/(1 + Slot(1))))"]),
    (:ArcCsch, ["-1/(Slot(1)^2*Sqrt(1 + Slot(1)^(-2)))"]),
    # logarithm; Log(b, x) is the logarithm of x to base b
    (:Log, ["1/Slot(1)"]),
    (:Log, ["-Log(Slot(2))/(Slot(1)*Log(Slot(1))^2)", "1/(Slot(2)*Log(Slot(1)))"]),
    # error functions and integrals
    (:Erf, ["2*E^(-Slot(1)^2)/Sqrt(Pi)"]), (:Erfc, ["-2*E^(-Slot(1)^2)/Sqrt(Pi)"]),
    (:Erfi, ["2*E^(Slot(1)^2)/Sqrt(Pi)"]),
    (:ExpIntegralEi, ["E^Slot(1)/Slot(1)"]), (:Ei, ["E^Slot(1)/Slot(1)"]),
    (:LogIntegral, ["1/Log(Slot(1))"]),
    (:SinIntegral, ["Sin(Slot(1))/Slot(1)"]), (:CosIntegral, ["Cos(Slot(1))/Slot(1)"]),
    (:SinhIntegral, ["Sinh(Slot(1))/Slot(1)"]), (:CoshIntegral, ["Cosh(Slot(1))/Slot(1)"]),
    (:FresnelS, ["Sin(Pi*Slot(1)^2/2)"]), (:FresnelC, ["Cos(Pi*Slot(1)^2/2)"]),
    # gamma and related
    (:Gamma, ["Gamma(Slot(1))*PolyGamma(0, Slot(1))"]),
    (:Gamma, [nothing, "-E^(-Slot(2))*Slot(2)^(Slot(1) - 1)"]),
    (:LogGamma, ["PolyGamma(0, Slot(1))"]),
    (:PolyGamma, ["PolyGamma(1, Slot(1))"]),
    (:PolyGamma, [nothing, "PolyGamma(1 + Slot(1), Slot(2))"]),
    (:Factorial, ["Gamma(1 + Slot(1))*PolyGamma(0, 1 + Slot(1))"]),
    (:CatalanNumber, ["CatalanNumber(Slot(1))*(Log(4) + PolyGamma(0, 1/2 + Slot(1)) - PolyGamma(0, 2 + Slot(1)))"]),
    (:PolyLog, [nothing, "PolyLog(Slot(1) - 1, Slot(2))/Slot(2)"]),
    # Bessel and Airy
    (:BesselJ, [nothing, "(BesselJ(Slot(1) - 1, Slot(2)) - BesselJ(Slot(1) + 1, Slot(2)))/2"]),
    (:BesselY, [nothing, "(BesselY(Slot(1) - 1, Slot(2)) - BesselY(Slot(1) + 1, Slot(2)))/2"]),
    (:BesselI, [nothing, "(BesselI(Slot(1) - 1, Slot(2)) + BesselI(Slot(1) + 1, Slot(2)))/2"]),
    (:BesselK, [nothing, "-(BesselK(Slot(1) - 1, Slot(2)) + BesselK(Slot(1) + 1, Slot(2)))/2"]),
    (:AiryAi, ["AiryAiPrime(Slot(1))"]), (:AiryAiPrime, ["Slot(1)*AiryAi(Slot(1))"]),
    (:AiryBi, ["AiryBiPrime(Slot(1))"]), (:AiryBiPrime, ["Slot(1)*AiryBi(Slot(1))"]),
    # other special functions
    (:ProductLog, ["ProductLog(Slot(1))/(Slot(1)*(1 + ProductLog(Slot(1))))"]),
    (:LambertW, ["LambertW(Slot(1))/(Slot(1)*(1 + LambertW(Slot(1))))"]),
    (:HeavisideTheta, ["DiracDelta(Slot(1))"]),
    (:EllipticK, ["(EllipticE(Slot(1)) - (1 - Slot(1))*EllipticK(Slot(1)))/(2*Slot(1)*(1 - Slot(1)))"]),
    (:EllipticE, ["(EllipticE(Slot(1)) - EllipticK(Slot(1)))/(2*Slot(1))"]),
    # orthogonal polynomials, derivative in x
    (:HermiteH, [nothing, "2*Slot(1)*HermiteH(Slot(1) - 1, Slot(2))"]),
    (:LegendreP, [nothing, "Slot(1)*(Slot(2)*LegendreP(Slot(1), Slot(2)) - LegendreP(Slot(1) - 1, Slot(2)))/(Slot(2)^2 - 1)"]),
    (:ChebyshevT, [nothing, "Slot(1)*ChebyshevU(Slot(1) - 1, Slot(2))"]),
    (:ChebyshevU, [nothing, "((1 + Slot(1))*ChebyshevT(1 + Slot(1), Slot(2)) - Slot(2)*ChebyshevU(Slot(1), Slot(2)))/(Slot(2)^2 - 1)"]),
]

# Built on first use: the parsed expressions are Mxpr, made at run time, not precompile time.
const D_TABLE = Dict{Tuple{Symbol,Int},Vector{Any}}()

function d_table_entry(h::Symbol, n::Int, i::Int)
    isempty(D_TABLE) && d_build_table!()
    v = get(D_TABLE, (h, n), nothing)
    v === nothing && return nothing
    return v[i]
end

function d_build_table!()
    for (h, srcs) in D_TABLE_SRC
        D_TABLE[(h, length(srcs))] = Any[s === nothing ? nothing : extomx(Meta.parse(s)) for s in srcs]
    end
end
