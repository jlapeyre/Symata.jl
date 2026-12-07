# Shifrin survey

Examples from L. Shifrin, *Mathematica Programming: An Advanced Introduction* (2008), run in
Symata. Plan and conventions: `plan.md`. Working examples become tests in
`symata_test/integration/shifrin_chN.sj`, one file per chapter.

Translation notes: `f[x]` is `f(x)`, `{a, b}` is `[a, b]`, `x_ /; c` is `Condition(x_, c)`,
`_?p` is `` _`p` ``, `x =!= y` is `UnsameQ(x, y)`, `?a` is `Help(a)`, Mma's `Print` is `Println` (Symata's `Print`, as in Julia, adds no newline), `x : p` is `x::p`, `p ..` is `Repeated(p)`, `#1 != 0 &` is
`(x, y) -> x != 0`, `f[x] =.` is `Unset(f(x))`, `<>` is `StringJoin`, `Attributes[f] = {a}` is `Attributes(f) = [a]`, `#1^2 &` is `x -> x^2` or `Function(Slot(1)^2)`, `##` is `SlotSequence()`; `end` is a Julia keyword and cannot be a variable. The body of `Module` with several
statements needs parentheses, `Module([y], (a; b))`: in a call, Julia reads `;` as the start of keyword arguments. In the text extracted from the PDF, `->` and `:>` look the
same; when a rule's right-hand side must not be evaluated early, the book means `:>`.

## Done

Ch. I-III and Ch. IV pp. 92-120 (2026-12-07, branch `shifrin-early`), in `shifrin_ch1.sj` to
`shifrin_ch4.sj`. These replace `symata_test/shifrin_test.sj`, which covered pp. 26-27, 66, 79
and 101-121 in part. Checked against the book: all its expected values agreed with the book,
but two FIXME comments were wrong (p. 79: the book's `movingAverage` is correct, since
`Apply(Plus, listOfLists)` adds the lists elementwise; p. 110: the `Optional` example is
ordinary Mma) and the p. 120 test used data not from the book.

Fixed or added there: `Equal` of an exact numeric quantity and an approximate number,
`Pi/2 == Pi/2.` (p. 48); `Range` and `Table` with a float step accumulated error, and the
number of elements depended on `BigIntInput` (p. 59); `Part` assignment with `All` (p. 69),
`Extract(list, n)` (p. 66), `Ordering`, `Insert`, `Union` with `SameTest` (pp. 76-88);
`Unset` of SubValues, `ValueQ`, `Help(a)` with `a` assigned (pp. 35-39); `Power(x)` from
`Power(t__)` (p. 108); `Optional(a_, 1)*x^y_` did not match `x^10`, and `Optional(a_)` with
the built-in defaults (p. 110); out-of-range part assignment raised a Julia error. `Module`
copied the whole body to rename locals, so a large list argument lost its evaluated mark and
was evaluated again at each use in a loop: `movingAverageProc(Range(10000), 10)` (p. 80) took
71 s, now 1.2 s.

Not fixed (pp. 26-120): `TreeForm`, `Remove`, `SubValues` are not implemented; `Head` of a
number is the Julia type (`Int64`, not `Integer`); `AppendTo(Range(5), a)` stays unevaluated
without a message; `Clear(a(b))` gives no message. Of the 1.2 s above, part assignment takes
0.2 s (20 us each); the rest is the interpreted inner loop, about 5 us per iteration of
`For(..., sum = sum + x[j])`. Ch. VI work. `ValueQ` has the legacy
Mma meaning (does evaluation change the expression), not Mma 12's (does it have a value).

Ch. IV, pp. 121-210 (4.2.8-4.12): the rest of the chapter is about options and is not
runnable code. Ch. V, pp. 214-354 (the whole chapter), in `shifrin_ch5.sj`.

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

Fixed (branch `set-unset-pipe`): `Set` on a protected head raised an error that aborted
evaluation (p. 146); `Unset` did not exist (p. 143); `x |> f` was not translated (p. 149).

Fixed or added (branch `fix-part-take-lambda`): `Part` out of range, `Take`/`Drop` with a bad
specification raised Julia errors (p. 159, 162); `(u, v) -> body` (p. 129, 165); `IntegerPart`,
`FractionalPart` (p. 152), `Pick`, `StringMatchQ` (p. 164). Mma's `<>` is `StringJoin`; `*`
between strings is `Times`.

Fixed or added (branch `rules-reap-outer`): rule order with tests (p. 174), replacing a rule
with renamed pattern variables (p. 175), `Unset(f(args))` (p. 176), `Set(Unevaluated(lhs), v)`
and a `Sequence` in the lhs of `Set` (p. 179), `Reap`, `Sow`, `Outer` (p. 166-167).

Fixed or added (branch `block-attributes`): `Block` did not exist (p. 181); a listable function
on lists of unequal length raised an error (p. 184); stored values were not evaluated again
after `SetAttributes(f, Flat)` (p. 187); `f(x_) := Condition(...)` was replaced by a later
`f(x_) := ...` (p. 190); `Attributes(f) = list` (p. 193).

Fixed or added (branch `pure-functions`): `Function(x, body, attrs)` overflowed the stack in a
rule and ignored its attributes (p. 203-204); `Function(body)` with slots (Mma's `#`, `&`); a
variable of an outer `Function` in the head of an inner application was not replaced (p. 204);
rules whose rhs is `False` never applied (p. 209); `Options`, `SetOptions`, `OptionQ` (p. 207-210).

Fixed or added (branch `shifrin-map`, Ch. V pp. 214-248): `Append`, `Prepend`, `AppendTo`,
`PrependTo` did not exist (p. 220); `Subsets` (p. 218); `Map` on an atom and at levels; `MapAt` in
Julia (bad position, repeated positions, p. 227-230); `MapAll`, `Scan`, `MapIndexed`, `Tally`,
`Det`, `Dispatch` (p. 232-243); `Replace` at levels bottom-up (p. 235); `c[i] += 1` (p. 242).

Fixed or added (branch `shifrin-apply`, Ch. V pp. 248-282): `Part` with `All` and lists of
indices (p. 252, 263); `Apply` at levels (p. 255); `Subtract`, `RotateRight`, `Inner`,
`NonNegative`, `StringTake` did not exist; `Equal` of 3 or more arguments (p. 257); a compound
pattern `f_(x__List)` in `Condition` broke rule ordering (p. 257); `Sequence` in `And` (p. 273);
`ReplacePart(expr, new, n)` (p. 270); `Dot(vector, matrix)`.

Fixed or added (branch `shifrin-nest`, Ch. V pp. 282-300): `Distribute`, `Delete` did not exist;
`Position(expr, pat, lev, n)`; `Expand` of a list (p. 297); SubValues `f(a_)(x_) := ...` (p. 295);
a definition with a `Condition` on the rhs is put before the same unconditional one (p. 299).

Fixed or added (branch `shifrin-fold`, Ch. V pp. 300-318): `NestWhile` and `NestWhileList` applied
`f` before the first test and had no `m`, `max`, `n` arguments (p. 301-303, 318); now in Julia.
`Array(f, [n])` evaluated `f` once, so the book's `randomNumsOrdered` looped ~30000 times
(360 s, p. 308); `Array` is now in Julia. `Permutations` returned duplicates (p. 313);
`Count(expr, pat, levelspec)` (p. 316); `Range(1, 5, -1)` raised a Julia error (p. 312);
`Hold(Plus(x))` was printed as `Hold(x)` (p. 303).

Fixed or added (branch `shifrin-fixedpoint`, Ch. V pp. 319-330): negative level specifications
counted from the depth of the whole expression, not from each part (p. 329, linked lists);
`Level`, `Cases`, `Count` gave parents before their parts (Mma: parts first); `Switch` did not
exist (p. 326); `Differences`. The level code in `src/level_specification.jl` is rewritten:
one range type with possibly negative bounds and a depth-first traversal.

Fixed or added (branch `shifrin-fold2`, Ch. V pp. 330-354): `Sqrt(0)` and `0^(1/3)` stayed
unevaluated (p. 331); `FixedPoint(f, x, n)` applied `f` `n + 1` times, `FixedPointList` did not
exist (p. 342); `SameQ` compared machine floats exactly, so `FixedPoint` of the square-root
iteration with `5.0` alternated between two neighboring floats forever (p. 344): now floats
differing in at most the last seven binary digits are the same, as in Mma; a product with a
compound head, `Sin(x)*Power(Cos, -1)(x)` from `Through`, raised a Julia error (p. 350).

Fixed in stage E (branch `stage-e`): `Function` substitutes its arguments instead of binding
renamed locals, so `Map(a -> Unevaluated(f(a)), [1])` (p. 179), `incrementByN` with `HoldFirst`
(p. 203) and `Function(t, Hold(t))(2)` work; free symbols in arguments are not captured.

Missing features:
- `Interpolation`, `Plot3D` (p. 283).
- `Unequal` of lists: `[4] != []` stays unevaluated; Mma gives `True` (p. 126).

- SubValues: `g(1)(x_) := x^3` raises a Julia `MethodError` (p. 151).
- `SetDelayed` on a protected head still raises an error that aborts evaluation (`Set` warns).

Differences from Mathematica:
- `nestedF(3)` is `Function(y, 3 + y)`; Mma renames the inner variable even without a conflict,
  `Function(y$, 3 + y$)`. Symata renames only when an argument contains the variable (p. 203).
- Substitution of rule parameters is hygienic, by decision (stage E, 2026-12-06): a parameter is
  not substituted inside a `Module`, `With` or `Function` in the right-hand side that binds the
  same name. With `fM(x_) := Module([x = 10], Print(x))`, Mma substitutes textually, giving
  `Module([5 = 10], ...)` and an error for `fM(5)`; Symata prints 10 (p. 192-194).
- `iterSort([sorted_List, []])` is put before `iterSort([sorted_List, unsorted_List])`: Symata ranks
  `[]` as more specific. In the book (Mma 5/6) it was put after and never tried (p. 298).
- SubValues are stored and listed with the `DownValues` of the innermost head symbol.
- A pure function returned by a function, `iterFun(2)`, is shown as `z$((z + 2*z^(-1))*2^(-1))` (p. 295).
- `Sort(list, p)` keeps elements that are equal under `p` in their original order. Mma reversed
  them in the book's example (p. 252); the book says the order is not guaranteed.
- `SetAttributes(Plus, ...)` is an error: Plus is Protected (p. 269). The book's `listsEqualQNew1`,
  which clears `Listable` on `Plus` and `Subtract`, is not tested.
- `1/Sqrt(3)` is `3^(-1/2)`, but `Tan(Pi/6)` is `(1/3)*3^(1/2)`; the two do not compare equal (p. 282).
- The `Heads` option of `Map`, `MapIndexed`, `Scan` etc. is not implemented (p. 256).
- `Sqrt(385)` is shown as `5^(1/2)*7^(1/2)*11^(1/2)`: square roots of integers are split
  into prime factors (p. 245).
- `Return(x)` in a pure function returns `x` from the function (stage C.4); in Mma it returns
  from the enclosing `Scan`, `Do`, etc. `Scan` stops when the function it applies returns,
  so the book's examples work (p. 236).
- Mma's `x++` inside a list or call is not valid Julia syntax: write `Increment(x)`.
- Reaching the iteration limit (4096, not settable; Mma's `$IterationLimit`) unwinds the whole
  top-level evaluation: `r = f(x)` with `f(x_) := g(x); g(x_) := f(x)` returns `Hold(g(x))`
  and does not assign `r`. In Mma only that subexpression becomes `Hold(...)` (p. 156).
- `Trace()` switches tracing of evaluation on and off; Mma's `Trace(expr)` returns the list of
  evaluation steps (p. 139).
- Mma's prefix `f @ x` has no Symata form; postfix `x // f` is `x |> f`.
- `Unique()` gives Julia gensyms, printed as `var"##142"`; Mma gives `$142` (p. 312). Decided
  (2026-12-06): keep the Julia form for now; revisit if it gets in the way.
- `Sin(x)/Cos(x)` is not rewritten as `Tan(x)` (p. 350).
- Slow, for later (Ch. VI performance work): `randomOrthogonal(50)` (Gram-Schmidt with `Fold`)
  takes 0.96 s; the book (2008 hardware) gives 0.12 s (p. 338). `localMaxList` (`Union(Rest(FoldList(Max,
  -Infinity, x)))`) on 5000 integers takes 0.3 s, 15 times slower than the procedural version;
  the book has it 3 times faster (p. 340). `fibProcList(1000)`, a `For` loop with part
  assignment, takes 0.1 s (p. 317). `Flatten` of a linked list 20000 deep takes 2.7 s (p. 329;
  Mma: too fast to measure); probably quadratic. Functions other than `Level`, `Cases`, `Count`,
  `Map` compute the depth of each part separately when a level bound is negative, which is
  quadratic on deep expressions.
- `Position` lists heads (`[1, 0]`, `[0]`) and puts a part after its own parts, as Mma does, but
  orders positions differently: `Position(f(g(a), b), _)` gives `[[1,1],[1,0],[1],[2],[0],[]]`,
  Mma `[[0],[1,0],[1,1],[1],[2],[]]`.
- `_Matrix` tests for the Julia type `Matrix`, so it never matches an expression with head
  `Matrix` (p. 134). The same holds for any head that is also a Julia type name.
- Canonical order of products with several factors: Symata gives `x^9*y^2 + x^3*y^2`,
  Mma `x^3 y^2 + x^9 y^2`. Changes the order of `Cases` and `Position` results (p. 127).
  Recorded in `core.md`, section 9, "Other known problems". FIXED 2026-12-06 (canonical-times).

Ch. VI, pp. 355-394 (2026-12-07, branch `shifrin-ch6`), in `shifrin_ch6.sj`: all four case
studies (diagonal test, matrix diagonals, Wishart matrices, mapping on members). 80 tests, all
pass. The book's random data is replaced by small fixed matrices and lists.

Fixed or added there: `OrderedQ` (missing; the binary search on p. 383 looped forever);
`PadLeft`, `PadRight` (p. 371); symbols named `row`, `ref`, `vcat`, ... were translated to
`List` or `Part` (p. 364 uses `row` as a pattern variable).

Not fixed:
- Lists are shared, not copied: after `copy = x`, `copy[i] = v` also changes `x`, also for a
  `Module` local initialized from an argument (pp. 382-388: `mapOnMembersProc`,
  `fastMapAtSimpleList`). Mma copies on write. Recorded in `test/known_bugs_test.jl`; the test
  file resets its list after each such call. Needs copy-on-write in Set or part assignment.
- The book's `diagonalQNew20` returns `True` for a non-diagonal matrix: `Return` inside `Scan`
  exits only the `Scan`. Symata does the same as Mma, so the test records the book's result.

Timings (Symata, Julia 1.13; the book used 400x400 and 500x500 matrices and Mma 6 in 2008):
- `diagonalQ` variants on a 100x100 identity matrix: procedural 60 ms, `MapIndexed` 25 ms,
  `Fold`/`Throw` (`diagonalQNew21`) 2 ms, `Delete`/`Total` (`diagonalQNew4`) 12 ms. Same
  ranking as the book.
- All right diagonals of a 200x200 matrix: structural (`matrixRightDiagonals`) 13 ms,
  `Extract`-based 1.1 s, procedural 4.3 s. The `Extract`-based version spends little in
  `Extract` (0.02 ms per diagonal) or the position lists (0.2 ms); most of the 1.1 s is
  elsewhere, probably substituting the 200x200 matrix into the pure function at each call.
  Worth profiling.
- Mapping on members, lists of 4000 and 2001: binary search 1.5 s, `Map`/`MemberQ` 1.6 s,
  `MatchQ` with a 2001-way `Alternatives` 3.9 s. `Position(list, Alternatives(...))` with 2001
  alternatives takes 1.2 s for 4000 elements: matching tries the alternatives one by one.
  A hashed test for alternatives of literals (as Mma probably does) would make the book's
  fast versions fast here too. Repeated timings of the same input can hit the evaluation
  cache, so only first-run numbers are given.

## Next

Ch. I-VI are done. The interpretive overhead of `For` loops (about 5 us per iteration) and
the items above are candidates for performance work.
