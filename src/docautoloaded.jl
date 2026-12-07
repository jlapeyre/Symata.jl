import Symata: unprotect, protect, @sjdoc

## These macro calls are also valid Symata. But, we do not include them in the
## autoloaded Symata code, because we want the text to be searchable before it
## is loadable. e.g. h"interval"

@sjdoc ExpToTrig """
    ExpToTrig(expr)

replace exponentials with trigonometric functions in `expr`.
"""

protect(:ExpToTrig)

@sjdoc Subdivide """
    Subdivide(n)

return a list that divides the unit interval into `n` intervals of equal length.

    Subdivide(xmax,n)

divide the interval `(0,xmax)` into `n` intervals

    Subdivide(xmin,xmax,n)

divide the interval `(xmin,xmax)` into `n` intervals.
"""

@sjdoc TakeDrop """
    TakeDrop(expr, seq)

returns `[Take(expr,seq), Drop(expr,seq)]`.
"""

protect(:TakeDrop)


@sjdoc UpTo """
    Take(expr, UpTo(n))

return `expr` keeping only the first `n` elements, or all elements
is there are less than `n` of them.
"""

protect(:UpTo)

@sjdoc ArrayDepth """
    ArrayDepth(m)

return the depth to which `m` is an array. If `m` is viewed as
a tensor, this is the tensor rank.

`ArrayDepth(m)` is equivalent to `Length(Dimensions(m))`.
"""

@sjdoc TensorRank """
    TensorRank(m)

return the depth to which `m` is an array. If `m` is viewed as
a tensor, this is the tensor rank.
"""


@sjdoc Divide """
    Divide(x,y)

is equivalent to `x * y^(-1)`.
"""

@sjdoc ExpandSin """
    ExpandSin(expr)

expand sines of sums in `expr` with the angle-addition formula. Repeats until no sine of a sum is left.
"""

@sjdoc ExpandCos """
    ExpandCos(expr)

expand cosines of sums in `expr` with the angle-addition formula. Repeats until no cosine of a sum is left.
"""

@sjdoc ExpandSinCos """
    ExpandSinCos(expr)

expand both sines and cosines of sums in `expr`. Uses `ExpandSinRule` and `ExpandCosRule`.
"""

@sjdoc ExpandSinRule """
    ExpandSinRule

the rule `Sin(a + b) :> Cos(b)*Sin(a) + Cos(a)*Sin(b)`, used by `ExpandSin`.
"""

@sjdoc ExpandCosRule """
    ExpandCosRule

the rule `Cos(a + b) :> Cos(a)*Cos(b) - Sin(a)*Sin(b)`, used by `ExpandCos`.
"""

@sjseealso_group(ExpandSin, ExpandCos, ExpandSinCos, ExpandSinRule, ExpandCosRule, ExpandTrig)
