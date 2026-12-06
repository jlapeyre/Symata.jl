# The Symata core: structure and state

This describes the part of Symata that every computation passes through: the expression and symbol
types, the evaluation loop, builtin dispatch, rules and pattern matching, canonical ordering, and
scoping. It says how each part works, how it differs from Mathematica (Mma), and what state it is
in. The last section lists candidate redesigns.

Written 2026-12-05 against master `aabbe3e`. Timings are from Julia 1.13 on one machine; use
them to compare, not as absolutes. Line numbers will drift; function names will not.

## 1. The pipeline

```
input line
  -> Julia parser (Meta.parse)                    Expr
  -> extomx                 AST_translation.jl    Mxpr
  -> symataevaluate         evaluation.jl         doc query, counters, Out/ans/history
  -> trysymataevaluate                            catches ArgCheckErr, RecursionLimitError
  -> doeval -> infseval -> meval (recursive)      evaluation.jl
  -> wrapout / Output.jl                          printing
```

Symata syntax is Julia syntax. The Julia parser produces an `Expr`; `extomx` rewrites it to an
`Mxpr` (`a - b` becomes `Plus(a, Times(-1, b))`, `x_` becomes `Pattern(x, Blank())`, and so on).
Most of the core is `doeval` and what it calls.

## 2. Data structures

### Expressions: `Mxpr{T}` (mxpr.jl)

```julia
mutable struct Mxpr{T}
    head::Any
    args::Any          # MxprArgT = Any. Always a Vector{Any} in practice.
    fixed::Bool        # "at fixed point in the current environment"
    canon::Bool        # "already in canonical order"
    syms::Dict{Symbol,Bool}   # free symbols, used to decide whether re-evaluation is needed
    age::UInt64        # timestamp, set at creation and by setfixed
    key::UInt64        # hash cache. Only used by the disabled hash-consing code.
    typ::DataType      # unused
end
```

- If the head is a `Symbol`, `T` is that symbol: `f(x)` is an `Mxpr{:f}`. Any other head (an
  `Mxpr`, a Julia function) gives `Mxpr{GenHead}`. The head is also stored in `head`.
- So the head cannot be changed in place; `mxprnewhead` builds a new object.
- Every `mxpr(...)` call allocates the struct, the args vector, and an empty `Dict` for `syms`, and
  increments the global timestamp.
- `args` is declared `Any`, so `margs(mx)` is not inferred anywhere. The intended type,
  `MxprArgs = Vector{Any}`, is defined but not used in the field.

### Symbols (mxpr.jl)

- A Symata symbol's name is a Julia `Symbol`. Its data is an `SSJSym` in a symbol table:
  value (`val`, a one-element vector), attributes (`Dict{Symbol,Bool}`), downvalues, upvalues,
  `age`, and `definition` (the `Set`/`SetDelayed` expression, for printing definitions).
- A symbol that has no value is bound to itself. `meval(s::Symbol) = symval(s)`. Looking up an
  unknown symbol creates its table entry.
- Symbol tables are per context (`SYMTABLES`). There are two in use: `System` and `Main`.
  `sjimportall(:System, :Main)` copies `System`'s entries into `Main`, sharing the `SSJSym`
  objects. Lookups go through `CurrentContext`. Qualified symbols (`Qsym`) are an unfinished
  experiment.
- Downvalues and upvalues are vectors of `RuleDelayed(HoldPattern(lhs), rhs)`. Downvalues are
  kept sorted by `isless_patterns` (sortpattern.jl), which only roughly orders specific before
  general (its loop recomputes the same thing `n` times and ignores `i`).

### Global state (mxpr.jl, kernelstate.jl)

- `evalage`: one counter, incremented by every `mxpr()` and every `setsymval`.
- `MEVAL`: recursion depth counter, trace flags, downvalue/upvalue try counters, localization
  counter.
- `FLOWFLAGS`: `breakflag`, `throwflag`. `Break`, `Throw` set them; loops and `doeval` poll them.
- `Kerneloptions`, `Output` history, `LineNumber`, `DOWNVALUEDEFDICT`/`UPVALUEDEFDICT`
  (definitions keyed by the rule's lhs, for printing).

## 3. The evaluation sequence (evaluation.jl)

### `infseval`: the fixed-point loop

`doeval(x)` returns `x` if the throw flag is set, otherwise calls `infseval(x)`.

For an `Mxpr`:

1. If any free symbol in `mx.syms` is newer than `mx.age`, clear `mx.fixed`
   (`checkdirtysyms`). An empty `syms` counts as dirty.
2. If `mx.fixed`, return `mx`. This is the cache hit.
3. `mx = meval(mxin)`. If the result is fixed, or `== mxin` (a full structural comparison), set
   fixed on both and return.
4. Otherwise loop: `mx1 = meval(mx)` until `mx1` is fixed or `== mx`. More than 10 extra passes
   throws `RecursionLimitError`.

For a `Symbol`: `meval` it (look up its value); if that changed, `infseval` the value. Numbers,
strings and other atoms are returned as is, except that `Complex` with zero imaginary part,
`Rational` with denominator 1, and `±Inf` are normalized.

### `meval`: one evaluation step

`meval(mx::Mxpr)` increments the depth counter (limit 1024), then:

1. **`meval_arguments`**
   - Evaluate the head with `doeval`.
   - Evaluate the arguments according to the head's attributes: `HoldFirst`, `HoldRest`,
     `HoldAll` (but `Evaluate(x)` inside is evaluated), `HoldAllComplete`. `Unevaluated(x)` is
     not evaluated and is unwrapped afterwards unless held.
   - Splice `Sequence(...)` into the argument list unless `SequenceHold`/`HoldAllComplete`.
   - `List` has its own method, which also deletes `Nothing` elements.
2. **Free symbols**: `setfreesyms(nmx, revisesyms(mx))` copies the input's free-symbol set,
   replacing symbols that have changed since `mx` was made by the free symbols of their values.
3. **`meval_apply_all_rules`**
   1. `Flat`: `flatten`.
   2. `Listable`: `threadlistable`, `f([a,b],c) -> [f(a,c), f(b,c)]`.
   3. Canonicalize: `canonexpr_mxpr!`. For `Plus` and `Times` this sorts the arguments, combines
      numbers, collects like terms, and handles `0`, `Infinity`, `Indeterminate`. For `Power` it
      distributes numeric powers over products. For other `Orderless` heads it only sorts.
      Arithmetic on `Plus`/`Times` lives here, not in builtin rules.
   4. **Builtin rule**: `apprules(res)` (section 4). If the result is not an `Mxpr`, return it.
   5. **User upvalues**: for each free symbol of `res` (sorted), if it has upvalues, try them;
      stop after the first symbol that has any.
   6. **User downvalues**: try the head's downvalues in order; the first match wins.
   7. Merge argument free-symbol sets into `res.syms` if it is still empty.

The result goes back to `infseval`, which decides whether to call `meval` again.

### Comparison with Mma's standard evaluation

| Step | Mma | Symata |
|---|---|---|
| Head, then args, Hold attributes, `Evaluate`, `Unevaluated` | yes | yes |
| Splice `Sequence` | yes | yes |
| `Flat`, `Orderless`, `Listable` | Flat, Orderless, then Listable | Flat, Listable, then sort |
| Rule order | user upvalues, builtin upvalues, user downvalues, builtin downvalues | builtin, user upvalues, user downvalues |
| Re-evaluation | evaluate the result of any rule that fires, until nothing changes | repeat `meval` on the whole expression until `==` the previous result |
| Avoiding re-evaluation | internal "evaluated" flag and timestamps | `fixed` bit, `age`, free-symbol `Dict` |

Builtins running first means a user rule cannot refine a builtin's behavior for particular
arguments (builtins return the input unchanged when they do nothing, so user rules do run after
them, but only on what the builtin left).

Example, `g(0)=1; g(n_) := n*g(n-1)`, then `g(3)`: 13 `meval` calls. `n-1` is translated to
`Plus(n, Times(-1, 1))`, so every step also evaluates `Times(-1,1)` to `-1`. `g(50)` takes 1.6 ms
and allocates 530 kB, about 30 µs and 10 kB per level.

## 4. Builtins: `@mkapprule` and `@doap` (apprules_core.jl)

```julia
@mkapprule Cos nargs => 1        # defines apprules(mx::Mxpr{:Cos}) = do_Cos(mx, margs(mx)...)
                                 # plus a fallback do_Cos(mx::Mxpr{:Cos}, args...) = mx
@doap Cos(x::Number) = cos(x)    # defines do_Cos(mx::Mxpr{:Cos}, x::Number)
```

- `@mkapprule` also sets the symbol `Protected`, registers it as a system symbol, records a doc
  string, generates an argument-count check (`nargs`), and handles options (`options => Dict(...)`,
  converted from trailing `Rule`s to Julia keyword arguments).
- `apprules(x) = x` for heads with no builtin rule.
- Dispatch is on the head (through the type parameter), then on argument types, by Julia multiple
  dispatch. There are 269 `@mkapprule` calls, 492 `apprules` methods and 451 `do_*` functions.
- Non-symbol heads go to `do_GenHead(mx, head)`. Methods exist for `Function(...)` heads
  (function.jl), operator forms (`Map(f)(list)`, via `@curry_first` etc.), and Julia functions
  (`invokelatest`).
- A Python exception from SymPy is caught in `apprules_catch_python`, reported, and the
  expression returned unevaluated.

**State.** The macro layer works and is easy to use. The cost is in the dispatch: argument types
are `Any` and the head is a type parameter, so every `apprules` and `do_*` call is a runtime
dispatch over a large method table, and each new head compiles new code. The evaluation loop is now
`@nospecialize`, which removed per-head compilation of the loop itself (0.3 s for each new head) but
not the dynamic dispatch.

## 5. The fixed-point cache: `fixed`, `canon`, `age`, `syms`

The goal: avoid re-evaluating an expression whose value cannot have changed. An expression is
marked fixed when evaluation leaves it unchanged. It stays valid until some free symbol in it is
assigned (its `age` becomes newer than the expression's).

**State.**
- Correctness depends on every builtin and every helper setting and clearing the bits correctly.
  The code has `unsetfixed` and `setfixed` calls placed to fix particular bugs (`do_Set`,
  `applyupvalues`, `Part` assignment, `canonexpr!(::Power)` has a commented-out `setfixed` with a
  counterexample). `mxprcf` creates expressions pre-marked fixed and canonical, on trust.
- It costs a `Dict` per expression, a timestamp increment per expression, a structural `==` after
  each `meval`, and walks over free-symbol sets.
- Whether it saves more than it costs is not measured. A first experiment: disable it (always
  dirty, never fixed) and compare the test suite's time and results.
- `canon` is checked in `meval_apply_all_rules`, but a newly built `Mxpr` always has it false;
  if it were true, `res` would be undefined there (latent bug).

## 6. Rules and pattern matching (pattern.jl, sortpattern.jl)

### Definitions

- `f(x_) := rhs` (`setdelayed`) stores `RuleDelayed(HoldPattern(f(x_)), rhs)` in `f`'s
  downvalues, replacing a rule whose lhs is `==` (numbers compared with `===`, so `f(1)` and
  `f(1.0)` differ), then re-sorts all of them. Defining a one-rule function takes 125 µs.
- `f(args) = rhs` (`do_Set` for an `Mxpr` lhs) evaluates the head and arguments of the lhs, then
  stores a rule the same way.
- `x = v` and `x := v` both store into the symbol's value; `:=` stores it unevaluated, and the
  fixed-point loop evaluates it on each use. There are no OwnValue rules with patterns.
- `g(f(x_)) ^= rhs` (`UpSet`) stores the rule in the upvalues of each head among the lhs's
  arguments.

### Applying a rule

`trysymbolrule` -> `match_and_replace`:

1. `patterntoBlank(lhs)` rebuilds the whole lhs, converting `Blank` to `BlankT` and resolving
   blank heads (`_Integer` -> `Int`). This happens on **every attempt**, for every rule.
2. `match_and_capt` walks pattern and expression together (`ematch` dispatches on the pattern
   node type) and fills a `Dict` of captures.
3. A `Condition` on the rhs: deep-copy the condition, substitute captures, evaluate.
4. Deep-copy the rhs and substitute captures (`patsubst!`).

### The matcher

Supported: `Blank` with head, `BlankSequence`, `BlankNullSequence`, `Pattern`, `PatternTest`,
`Condition`, `Alternatives`, `Except`, `Optional`, `Repeated`, `RepeatedNull`, `HoldPattern`.

**State.** It is greedy and never backtracks, and it ignores `Flat` and `Orderless`. Verified
wrong results:

| Input | Result | Correct |
|---|---|---|
| `MatchQ(f(1,2,4), f(x__, 3))` | `True` | `False` |
| `MatchQ(f(1), f(x_, y___))` | `False` | `True` |
| `ReplaceAll(f(1,2,3), f(x__,y_) => [[x],y])` | `[[1,2,3], y]` | `[[1,2],3]` |
| `MatchQ(a*b, b*x_)` | `False` | `True` |
| `ReplaceAll(a+b+c, x_ + y_ => [x,y])` | unchanged | `[a, b+c]` |

Other limits:
- `Optional`, `Repeated` and the plain case are three separate code paths; they do not combine.
- `PatternTest` is not applied to each element of a sequence.
- Substitution is by symbol name and not hygienic: a pattern variable that also appears bound
  inside the rhs (in a `Function` or `Module`) is replaced there too.
- Rules are tried by a linear scan; there is no indexing by head or first argument.
- `pattern2.jl` is an abandoned start on a new matcher (not included in the build).

For a rule-based language this is the largest functional gap. Algebraic rules (`a*x_ + b*x_`)
mostly fail because of the missing `Orderless`/`Flat` matching.

## 7. Canonical ordering and arithmetic (sortorderless.jl, lexcmp.jl, arithmetic.jl)

`Plus` and `Times` are evaluated by `canonexpr_orderless!`, called from the evaluation loop
before builtin rules:

1. Check for `0`, infinities, `Indeterminate`; convert numeric subexpressions to floats if any
   argument is a float.
2. Combine runs of numbers (`loopnumsfirst!`).
3. Distribute `-1` over a `Plus` in `Times(-1, Plus(...))`.
4. Sort (`orderexpr!`), following Mma's order: numbers first, then by type, then lexically.
5. Combine remaining numbers, then collect terms that differ by a numeric coefficient or
   exponent (`collectordered!`).

`mmul`, `mplus`, `mpow` do exact arithmetic (`12/6 -> 2`, `13/6 -> 13//6`, integer factors out of
roots).

**State.** Works and is tested heavily through the test suite. It is special-cased code rather
than rules, which is also how Mma does it. It is a candidate for later performance work, not
redesign.

## 8. Scoping and control flow

- `Module([a], body)` (module.jl): rename each local to `a!n` (a new global symbol with
  `Temporary`), substitute into the body, wrap in `LModule`. `LModule` evaluates the body and then
  deletes the symbols. Localization happens when a `SetDelayed` stores the rule, so every call of
  that function reuses the same names: recursive or nested calls share locals. The doc string says
  so.
- `Function(x, body)(arg)` (function.jl): localize `x`, `setsymval` it to the argument (a global
  assignment), evaluate the body.
- Iterators are scoped two different ways. `Table` saves the iterator symbol's value, assigns
  each value, and restores it (dynamic scope, like Mma's `Block`). `Do` renames the iterator to a
  new global symbol, substitutes it into a deep copy of the body, and deletes it afterwards
  (lexical, like `Module`). There is no user-level `Block`.
- `Return`, `Break`, `Continue`, `Throw`: `Return(x)` and `Continue()` are returned as values and
  checked by the enclosing construct; `Break` and `Throw` set global flags that are polled.

**State.** Lexical scoping is unsound for recursion. All locals live in the global symbol table,
which also bumps `evalage` and invalidates fixed-point caches.

## 9. Assessment and candidate work

Roughly in the order I would do them. Each stage should leave the test suite passing.

### A. Small, safe fixes (no design change)

1. Type the `args` field as `Vector{Any}` (and consider `head::Union{Symbol,Any}` handling).
   Check first that nothing stores another container in `args`.
2. Remove the unused `typ` field and the disabled hash-consing (`key`, `EXPRDICT`, `checkhash`),
   unless hash-consing is wanted later.
3. Run `patterntoBlank` once when a rule is stored, not on every attempt.
4. Translate `n - 1` to `Plus(n, -1)` when the subtrahend is a number.
5. Fix `isless_patterns`; fix the `res` undefined path in `meval_apply_all_rules`.
6. Add tests for the matcher cases in section 6 (marked broken until B is done).

### B. New pattern matcher

The highest-value core change. Requirements:
- Backtracking over sequence patterns (`__`, `___`, `Repeated`, `Optional` in any combination).
- `Orderless` and `Flat` matching (with `OneIdentity`), with the search pruned by heads and
  literal arguments.
- Patterns compiled once at definition time into a tree of typed nodes; captures in a vector
  indexed by variable number rather than a `Dict`.
- `Condition` and `PatternTest` evaluated during matching, so a failing test causes backtracking.
- Hygienic substitution into the rhs.
- Rules indexed by head (and possibly first argument), with specificity ordering done properly.

This can be built alongside the old matcher behind one entry point (`match_and_replace`), and
switched over when the test suite passes.

### C. Evaluation loop

1. Measure the fixed-point cache (section 5). Depending on the result, drop it or replace the
   per-expression `Dict` with something cheaper (a bitset or a hash of free symbols, computed
   lazily).
2. Re-evaluate only where something changed: evaluate the result of a rule that fired, instead of
   re-running `meval` on the whole expression and comparing with `==`.
3. Decide the rule order (user rules before builtins, as in Mma, or not) and document it.
4. Replace the break/throw flags with Julia exceptions or explicit return values.

### D. Expression representation and builtin dispatch

Stop putting the head in the type: `Mxpr` with `head` and `args` fields only. Builtins are
looked up in a table from head symbol to handler (stored in the `SSJSym`, next to attributes and
downvalues), and the handler dispatches on argument types as now.

- Gains: no per-head types or compilation, heads can change in place, one code path for symbol and
  non-symbol heads, builtin rules become data that can be listed and overridden.
- Cost: `Mxpr{:X}` appears 473 times in `src/` as a dispatch type, plus the `@doap` signatures.
  `@mkapprule`/`@doap` can keep their surface syntax and register into the table, so most builtin
  definitions would not change. Internal methods that dispatch on `Mxpr{:X}` arguments need
  `if head(x) === :X` or a small helper.
- Can be staged: first route the loop's `apprules` call through a table (keeping `Mxpr{T}`), then
  remove the type parameter.

### E. Scoping and symbols

Real lexical scoping for `Module` and `Function` (fresh names per call, or an environment
stack), a `Block` construct, and locals that do not touch the global symbol table or timestamps.
Depends on C (how the cache treats symbol changes).

### Order

A first, as a cleanup release. Then B, since it fixes visible wrong answers and does not depend on
the others. C and D touch the same code and are best planned together; C.1 (measurement) can come
any time and informs both. E last.

## File map

| File | Contents |
|---|---|
| `mxpr.jl` | `Mxpr`, `SSJSym`, symbol tables, contexts, up/downvalue storage, free-symbol bookkeeping |
| `evaluation.jl` | `symataevaluate`, `doeval`, `infseval`, `meval`, argument evaluation, Listable, Sequence |
| `apprules_core.jl` | `@mkapprule`, `@doap`, `do_GenHead`, currying |
| `attributes.jl` | attribute storage, `isHoldAll` etc. |
| `pattern.jl` | matcher, rule application, `ReplaceAll`, `ReplaceRepeated` |
| `sortpattern.jl` | ordering of downvalues |
| `symbols.jl` | `Set`, `SetDelayed`, `UpSet`, `Clear`, attributes builtins |
| `sortorderless.jl`, `lexcmp.jl` | canonical order, `Plus`/`Times`/`Power` evaluation |
| `arithmetic.jl` | `mmul`, `mplus`, `mpow` |
| `flatten.jl` | `Flat` |
| `module.jl`, `function.jl`, `flowcontrol.jl`, `table_dyn.jl` | scoping, control flow, iteration |
| `AST_translation.jl`, `AST_translation_tables.jl` | `Expr` -> `Mxpr` |
| `kernelstate.jl` | counters, flags, options, history |
| `alteval.jl` | `meval1`, a stripped-down evaluator used for timing experiments |
| `pattern2.jl` | abandoned start on a new matcher (not loaded) |
