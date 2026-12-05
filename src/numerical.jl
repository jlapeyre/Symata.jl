import QuadGK: quadgk

### NIntegrate

@mkapprule NIntegrate

@sjdoc NIntegrate """
    NIntegrate( expr, [x,x0,xf])

Integrate the Symata expression `expr` numerically  between `x0` and `xf`.

    NIntegrate( expr , [x,x0,x1,...,xf])

Specify singular points between the limitx `x0` and `xf`.

    NIntegrate( f, [x0,xf])
    NIntegrate( f , [x0,x1,...,xf])

Integrate the compiled function `f` numerically.

NIntegrate returns `[result, err]`.

!!! note
    Giving an uncompiled expression is slower than giving a compiled function. But, for
    many purposes, the difference in efficiency is not important.
    `f = Compile(expr)` compiles `expr` to the function `f`.
"""

# Limits may be symbolic, eg `Pi` or `Infinity`. `N` converts them to numbers.
function integration_limit(x)
    y = doeval(mxpr(:N, x))
    y == Infinity && return Inf
    y == MinusInfinity && return -Inf
    isa(y, Real) || symerror("NIntegrate: the limit ", x, " is not a real number")
    float(y)
end

quadgklist(f,args) = mxprcf(:List, quadgk(f, map(integration_limit, args)...)...)

@doap function NIntegrate(expr, range::Mxpr{:List})
    r = margs(range)
    (sym,x0,x1) = length(r) == 3 ? (r...,) : length(r) == 2 ? (:x,r...,) : symerror(range, " is not a valid integration ranges")
    f = doeval(expr)
    # `f` may be made by Compile, and may refer to a global made by SetJ, in the same
    # evaluation. Julia >= 1.12 requires invokelatest to see these.
    isa(f,Function) && return quadgklist(x -> Base.invokelatest(f, x), (x0,x1))
    quadgklist(wrap_symata(expr,sym), (x0,x1))
end
