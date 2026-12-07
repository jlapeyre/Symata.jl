### Documentation of functions that wrap a Julia or SymPy function.
#
# These functions are not in Mathematica. Their names follow the Julia or SymPy function they call.
# The functions themselves are defined from tables in math_functions.jl and by
# @make_simplify_func in sympy_application.jl.

#### Julia numeric functions

# Each of these evaluates only for floating-point arguments (real or complex), unless noted.
# Otherwise the expression is returned unevaluated.

const _julia_numeric_docs = [
    (:SinD, "SinD(x)", "the sine of `x`, with `x` in degrees.", :sind),
    (:CosD, "CosD(x)", "the cosine of `x`, with `x` in degrees.", :cosd),
    (:TanD, "TanD(x)", "the tangent of `x`, with `x` in degrees.", :tand),
    (:SecD, "SecD(x)", "the secant of `x`, with `x` in degrees.", :secd),
    (:CscD, "CscD(x)", "the cosecant of `x`, with `x` in degrees.", :cscd),
    (:CotD, "CotD(x)", "the cotangent of `x`, with `x` in degrees.", :cotd),
    (:ArcSinD, "ArcSinD(x)", "the inverse sine of `x`, in degrees.", :asind),
    (:ArcCosD, "ArcCosD(x)", "the inverse cosine of `x`, in degrees.", :acosd),
    (:ArcTanD, "ArcTanD(x)", "the inverse tangent of `x`, in degrees.", :atand),
    (:ArcTan2, "ArcTan2(y, x)", "the angle of the point `(x, y)`, in radians. Note the order of the arguments, which is that of Julia's `atan(y, x)`.", :atan),
    (:ASinh, "ASinh(x)", "the inverse hyperbolic sine. For symbolic arguments use `ArcSinh`.", :asinh),
    (:ACosh, "ACosh(x)", "the inverse hyperbolic cosine. For symbolic arguments use `ArcCosh`.", :acosh),
    (:ATanh, "ATanh(x)", "the inverse hyperbolic tangent. For symbolic arguments use `ArcTanh`.", :atanh),
    (:Cosc, "Cosc(x)", "the derivative of the normalized sinc function, `cos(Pi*x)/x - sin(Pi*x)/(Pi*x^2)`.", :cosc),
    (:Log1p, "Log1p(x)", "`Log(1 + x)`, accurate for small `x`.", :log1p),
    (:Expm1, "Expm1(x)", "`Exp(x) - 1`, accurate for small `x`.", :expm1),
    (:Exp2, "Exp2(x)", "`2^x`.", :exp2),
    (:Exp10, "Exp10(x)", "`10^x`.", :exp10),
    (:Abs2, "Abs2(x)", "the square of the absolute value of `x`.", :abs2),
    (:Erfcx, "Erfcx(x)", "the scaled complementary error function `Exp(x^2)*Erfc(x)`.", :erfcx),
    (:Dawson, "Dawson(x)", "Dawson's function `Sqrt(Pi)/2 * Exp(-x^2) * Erfi(x)`.", :dawson),
    (:Digamma, "Digamma(x)", "the digamma function. A symbolic argument gives `PolyGamma(0, x)`.", :digamma),
    (:Trigamma, "Trigamma(x)", "the trigamma function, the derivative of `Digamma`.", :trigamma),
    (:InverseDigamma, "InverseDigamma(x)", "the inverse of the digamma function. Real arguments only.", :invdigamma),
    (:LogFactorial, "LogFactorial(x)", "`Log(Factorial(x))`.", :logfactorial),
    (:LogBeta, "LogBeta(x, y)", "the logarithm of the absolute value of `Beta(x, y)`.", :logbeta),
    (:Hypot, "Hypot(x, y)", "`Sqrt(x^2 + y^2)`, avoiding overflow and underflow.", :hypot),
    (:BesselJ0, "BesselJ0(x)", "`BesselJ(0, x)`.", :besselj0),
    (:BesselJ1, "BesselJ1(x)", "`BesselJ(1, x)`.", :besselj1),
    (:BesselY0, "BesselY0(x)", "`BesselY(0, x)`.", :bessely0),
    (:BesselY1, "BesselY1(x)", "`BesselY(1, x)`.", :bessely1),
    (:BesselJx, "BesselJx(nu, x)", "the scaled Bessel function `BesselJ(nu, x) * Exp(-Abs(Im(x)))`.", :besseljx),
    (:BesselYx, "BesselYx(nu, x)", "the scaled Bessel function `BesselY(nu, x) * Exp(-Abs(Im(x)))`.", :besselyx),
    (:BesselIx, "BesselIx(nu, x)", "the scaled modified Bessel function `BesselI(nu, x) * Exp(-Abs(Re(x)))`.", :besselix),
    (:BesselKx, "BesselKx(nu, x)", "the scaled modified Bessel function `BesselK(nu, x) * Exp(x)`.", :besselkx),
    (:HankelH1x, "HankelH1x(nu, x)", "the scaled Hankel function `HankelH1(nu, x) * Exp(-I*x)`.", :hankelh1x),
    (:HankelH2x, "HankelH2x(nu, x)", "the scaled Hankel function `HankelH2(nu, x) * Exp(I*x)`.", :hankelh2x),
]

for (sym, usage, text, jf) in _julia_numeric_docs
    sjdocfun(sym, """
        $usage

    $text

    Calls Julia's `$jf`. Evaluates for floating-point arguments only.
    """)
end

@sjseealso_group(SinD, CosD, TanD, SecD, CscD, CotD, ArcSinD, ArcCosD, ArcTanD)
@sjseealso_group(BesselJx, BesselYx, BesselIx, BesselKx, HankelH1x, HankelH2x)
@sjseealso_group(BesselJ0, BesselJ1, BesselY0, BesselY1)
@sjseealso_group(Log1p, Expm1, Exp2, Exp10)

#### Julia integer functions

@sjdoc ISqrt """
    ISqrt(n)

the integer square root of `n`: the largest integer `m` with `m^2 <= n`. Calls Julia's `isqrt`.
"""

@sjdoc IsPow2 """
    IsPow2(n)

return `True` if `n` is a power of two. Calls Julia's `ispow2`.
"""

@sjdoc NextPow2 """
    NextPow2(n)

the smallest power of two not less than `n`. Calls Julia's `nextpow(2, n)`.
"""

@sjdoc PrevPow2 """
    PrevPow2(n)

the largest power of two not greater than `n`. Calls Julia's `prevpow(2, n)`.
"""

@sjseealso_group(IsPow2, NextPow2, PrevPow2)

@sjdoc NDigits """
    NDigits(n)
    NDigits(n, b)

the number of digits of the integer `n` in base 10, or in base `b`. Calls Julia's `ndigits`.
"""

@sjdoc SignBit """
    SignBit(x)

return `True` if the sign bit of the number `x` is set, that is, if `x` is negative (including `-0.0`).
Calls Julia's `signbit`.
"""

@sjdoc DivRem """
    DivRem(m, n)

return `[q, r]` for integers `m` and `n`, where `q` is the quotient of `m` and `n` rounded toward zero
and `r = m - q*n`. Calls Julia's `divrem`.
"""

#### SymPy functions

# These pass options as SymPy keyword arguments: `PowSimp(expr, Force => True)` calls `powsimp(expr, force=True)`.

const _sympy_simplify_docs = [
    (:PowSimp, "PowSimp(expr)", "combine powers with the same base or the same exponent.", :powsimp),
    (:PowDenest, "PowDenest(expr)", "rewrite powers of powers, such as `(x^a)^b`, as single powers where valid. `Force => True` ignores assumptions.", :powdenest),
    (:LogCombine, "LogCombine(expr)", "combine sums and multiples of logarithms into one logarithm, where valid. `Force => True` ignores assumptions.", :logcombine),
    (:ExpandLog, "ExpandLog(expr)", "expand logarithms of products and powers, where valid. `Force => True` ignores assumptions.", :expand_log),
    (:ExpandTrig, "ExpandTrig(expr)", "expand trigonometric functions of sums and multiples.", :expand_trig),
    (:ExpTrigSimp, "ExpTrigSimp(expr)", "simplify expressions that mix exponential, trigonometric and hyperbolic functions.", :exptrigsimp),
    (:SeparateVars, "SeparateVars(expr)", "factor `expr` into a product of factors each depending on fewer variables, if possible.", :separatevars),
    (:BesselSimp, "BesselSimp(expr)", "simplify expressions containing Bessel functions.", :besselsimp),
    (:HyperSimp, "HyperSimp(expr, n)", "simplify the ratio of consecutive terms `expr(n+1)/expr(n)` of a hypergeometric term `expr` in `n`.", :hypersimp),
    (:HyperExpand, "HyperExpand(expr)", "rewrite hypergeometric functions (`HypergeometricPFQ`) in terms of named functions, where possible.", :hyperexpand),
    (:CombSimp, "CombSimp(expr)", "simplify expressions containing factorials and binomial coefficients.", :combsimp),
    (:SqrtDenest, "SqrtDenest(expr)", "denest square roots of square roots, such as `Sqrt(5 + 2*Sqrt(6))`.", :sqrtdenest),
    (:NSimplify, "NSimplify(x)", "find a simple exact expression whose value is close to the number `x`.", :nsimplify),
    (:Div, "Div(p, q)", "polynomial division: return `[quotient, remainder]`. This is not Mathematica's `Div` (divergence).", :div),
    (:Cse, "Cse(expr)", "common subexpression elimination. Return `[reduced, rules]`, where `rules` is a `List` of rules `x0 => subexpr, ...` that turn `reduced` back into `expr`. `expr` may be a `List`.", :cse),
]

for (sym, usage, text, pf) in _sympy_simplify_docs
    sjdocfun(sym, """
        $usage

    $text

    Calls SymPy's `$pf`. Options are passed to it as keyword arguments.
    """)
end

@sjseealso_group(Simplify, TrigSimp, RatSimp, RadSimp, PowSimp, CombSimp, ExpTrigSimp, BesselSimp)
@sjseealso_group(PowSimp, PowDenest, SqrtDenest)
@sjseealso_group(LogCombine, ExpandLog)

@sjdoc CoefficientSympy """
    CoefficientSympy(expr, x)
    CoefficientSympy(expr, x, n)

the coefficient of `x`, or of `x^n`, in `expr`, computed by SymPy's `coeff` method.
Kept to compare with `Coefficient`.
"""

@sjdoc Singularities """
    Singularities(expr, x)

the singular points of `expr` as a function of `x`, as a `List` of rules `x => x0`.
Calls SymPy's `singularities`.
"""

@sjdoc SwinnertonDyer """
    SwinnertonDyer(n, x)

the `n`th Swinnerton-Dyer polynomial in `x`. Calls SymPy's `swinnerton_dyer_poly`.
"""

@sjdoc DivisorCount """
    DivisorCount(n)

the number of positive divisors of `n`. Calls SymPy's `divisor_count`.
"""

@sjdoc LeviCivita """
    LeviCivita(i, j, k, ...)

the Levi-Civita symbol: `1` or `-1` if the arguments are an even or odd permutation of `1, ..., n`,
otherwise `0`. Calls SymPy's `LeviCivita`.
"""

@sjdoc Ei """
    Ei(x)

the exponential integral. Same as `ExpIntegralEi`. Calls SymPy's `Ei`.
"""

@sjdoc PolarLift """
    PolarLift(x)

SymPy's `polar_lift`: `x` as a number on the Riemann surface of the logarithm.
"""

@sjdoc ExpPolar """
    ExpPolar(x)

SymPy's `exp_polar`, which sometimes appears in SymPy results. Symata evaluates it as `Exp(x)`.
"""

const _sympy_transform_docs = [
    (:SineTransform, "sine", :sine_transform),
    (:CosineTransform, "cosine", :cosine_transform),
    (:InverseSineTransform, "inverse sine", :inverse_sine_transform),
    (:InverseCosineTransform, "inverse cosine", :inverse_cosine_transform),
]

for (sym, name, pf) in _sympy_transform_docs
    sjdocfun(sym, """
        $sym(expr, x, k)

    the unitary $name transform of `expr` from `x` to `k`. Calls SymPy's `$pf`.
    """)
end

@sjseealso_group(SineTransform, CosineTransform, InverseSineTransform, InverseCosineTransform, FourierTransform)

#### Names that are not functions

for (sym, jt) in ((:Int, "Int"), (:Int64, "Int64"), (:Float64, "Float64"), (:BigInt, "BigInt"),
                  (:BigFloat, "BigFloat"), (:AbstractString, "AbstractString"))
    sjdocfun(sym, """
        $sym

    the Julia type `$jt`. Use it in patterns, `_$sym`, and with `Isa`.
    """)
end

@sjdoc Float """
    Float

in a pattern, `_Float` matches any floating-point number (Julia `AbstractFloat`).
"""

@sjdoc System """
    System

the context of the builtin symbols.
"""

@sjdoc Main """
    Main

the default context for user symbols.
"""

@sjseealso_group(System, Main, Context, Contexts, ContextSymbols, CurrentContext)

@sjdoc Force """
    Force => True

option to some SymPy functions, such as `PowDenest`, `LogCombine` and `ExpandLog`: apply the
transformation without checking that it is valid for all values of the variables.
"""

@sjdoc Binary """
    Binary => True

option to `Precision`: give the precision in bits rather than in decimal digits.
"""

@sjdoc PrintTests """
    PrintTests => True

option to `Tests`: print each test before running it.
"""

@sjdoc UnicodeForm """
    UnicodeForm

an output style: one-line text with Unicode symbols. See `OutputStyle`.
"""

@sjdoc JupyterForm """
    JupyterForm

an output style: in Jupyter, typeset mathematics. See `OutputStyle`.
"""

@sjdoc SymataSyntax """
    SymataSyntax

the Julia package that provides `MmaSyntax` and `Mathics`.
"""
