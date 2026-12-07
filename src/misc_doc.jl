## Documentation not attached to an Symata Head with apprules

# FIXME: All means other things as well
@sjdoc All """
   All

a symbol used in options.
"""

@sjdoc Regex """
    r\"expr\"

create a regular expression (PCRE). This is a Julia `DataType`.
"""

@sjdoc macros """
macros

If Symata encounters a macro call in input, it first Julia-evaluates all the
arguments then Julia-evaluates the macro and inserts it into the Symata expression
tree. For instance, big numbers and regular expressions are constructed this way.
"""

@sjdoc ans """
    ans

holds the result of the most recent evaluation.
"""

@sjdoc Sequence """
    Sequence

represents a sequence of arguments to be spliced into function arguments.
"""

@sjexamp(Sequence,
         ("f(a,b,Sequence(c,d),e,g)", "f(a,b,c,d,e,g)"))


@sjdoc bf """
    bf"str"

convert string `str` to a `BigFloat`.
"""

@sjdoc BF """
 BF(str)

converts `str` to type `BigFloat`.
"""

@sjdoc bi """
    bi"str"

the value of the Julia expression `str`, with its integer literals converted to `BigInt`.
For example `bi"2^100"` and `bi"10^30 + 1"`. With only digits, convert `str` to a `BigInt`.
"""

@sjdoc BI "
    bI(n)

converts `n` type `BigInt`.
"

@sjdoc Unicode_Input """
Unicode characters may be input at the Symata REPL just as they are in Julia. Eg. \\alpha [TAB] will enter the greek letter α.
"""

@sjseealso_group(ReturnSymPy,ToSymPy,ToSymata,ShowSymPyDocs)


@sjdoc Reals """
    Reals

represents the real numbers.
"""

@sjdoc Integers """
    Integers

represents the integer numbers.
"""

@sjdoc Complexes """
    Complexes

represents the complex numbers.
"""

@sjdoc Rationals """
    Rationals

represents the rational numbers.
"""

@sjdoc Primes """
    Primes

represents the prime numbers.
"""

@sjdoc Booleans """
    Booleans

represents the set of boolean values, `True` and `False`.
"""

@sjdoc Algebraics """
    Algebraics

represents the algebraic numbers.
"""

@sjdoc Repeated """
    Repeated
"""

@sjdoc RepeatedNull """
    RepeatedNull
"""

@sjdoc Condition """
    Condition(cond,expr)

a pattern that matches only if `cond` is true.
"""

@sjdoc Optional """
    Optional(pat, default)
    Optional(pat)

a pattern for an argument that may be absent. If it is absent, the name in `pat` is bound to
`default`. In a head with attribute `OneIdentity`, such as `Times`, the pattern also matches when
only one argument remains: `ReplaceAll(x^10, Optional(a_, 1)*x^y_ :> [a, y])` gives `[1, 10]`.

`Optional(pat)` takes the default of its position: `0` in `Plus`, `1` in `Times` and in the
exponent of `Power`. Elsewhere it matches only an argument that is present. Mathematica's
`Default`, which sets the default for other heads, is not implemented.
"""

@sjdoc Except """
    Except(expr)

a pattern than fails to match if `expr` matches.
"""
