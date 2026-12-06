# Shifrin survey

Examples from L. Shifrin, *Mathematica Programming: An Advanced Introduction* (2008), run in
Symata. Plan and conventions: `plan.md`. Working examples become tests in
`symata_test/integration/shifrin_ch4.sj` (and later files per chapter).

Translation notes: `f[x]` is `f(x)`, `{a, b}` is `[a, b]`, `x_ /; c` is `Condition(x_, c)`,
`_?p` is `` _`p` ``, `x : p` is `x::p`, `p ..` is `Repeated(p)`, `#1 != 0 &` is
`Function([x, y], x != 0)`. In the text extracted from the PDF, `->` and `:>` look the
same; when a rule's right-hand side must not be evaluated early, the book means `:>`.

## Done

Ch. IV pp. 121-138 (4.2.8-4.4.1).

Fixed (branch `fix-sameq-mod`, merged 2026-12-06):
- `SameQ(f(x), f(x))` and `SameQ([], [])` were `False` (identity, not structure). Since 2016.
- `Mod(9, 3)` was `3` (`mod1`).
- `Split(list, test)` ignored the test.
- `Cases(expr, x_ :> f(x))` returned `[]`.
- `FreeQ` ignored heads.
- `Union`, `Intersection`, `Complement` did not sort.
- `Sort(list, p)` was not implemented.

## Open

Added (branch `builtins-shifrin`): `MemberQ`, `FromDigits`, `RealDigits`, the fourth argument
of `Cases`, `DeleteCases` with a level specification. `RealDigits` of a float gives the digits
Julia prints, which can be one or two more than Mma gives (`RealDigits(N(Pi, 20))`: 21 digits).

Also fixed there: `Transpose` of a list of lists of lists; `Take` out of range threw a Julia error.
The book's p. 136 result `[998]` comes from rounding in `N(Pi, 1000)`; the test uses exact digits.

Missing features:
- `Unequal` of lists: `[4] != []` stays unevaluated; Mma gives `True` (p. 126).

Differences from Mathematica:
- `_Matrix` tests for the Julia type `Matrix`, so it never matches an expression with head
  `Matrix` (p. 134). The same holds for any head that is also a Julia type name.
- Canonical order of products with several factors: Symata gives `x^9*y^2 + x^3*y^2`,
  Mma `x^3 y^2 + x^9 y^2`. Changes the order of `Cases` and `Position` results (p. 127).
  Recorded in `core.md`, section 9, "Other known problems".

## Next

Ch. IV from 4.4.2 (p. 139): function definitions, parameter passing, Module/Block/With,
attributes, pure functions, options. Much of this is scoping, which stage E changes.
