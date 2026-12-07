## TODO: Reorganize this. Migrate most of the Heads handled here elsewhere.
## Which heads should be here ?

### Apply

@mkapprule Apply nodefault => true """
    Apply(f,expr)   f .% expr

replace the `Head` of `expr` with `f`.

`Apply` also works with some
Julia objects. For example `Apply(Plus, :( [1:10] ))` returns `55`. `Apply` can be used
in operator form. For example

```
m = Apply(Plus)
m(f(a,b,c))
```
"""

@curry_first Apply

@doap Apply(f,g) = mx

# The arguments are copied: evaluation of the result may sort and combine them in place
# (Plus, Times, Orderless heads), which must not change `mxa`.
@doap  function Apply(head::SJSym,mxa::Mxpr)
    head == :Plus && return _apply_plus(mxa)
    if head == :Times # 4 or 5 times faster for plus on numbers, don't evaluate
        mx = mxpra(head,copy(margs(mxa)))
        mx = canonexpr!(mx)
        setcanon(mx)
    else
        mx = mxpra(head,copy(margs(mxa)))
    end
    isa(mx,Mxpr) && isempty(mx) && return 0   # do this instead. fixes bug Apply(Times, [DirectedInfinity(),0]) --> 0
    mx
end

function _apply_plus(mxa::Mxpr)
    mx = mxpra(:Plus, copy(margs(mxa)))
    mx = canonexpr!(mx)
    setcanon(mx)
    return isa(mx, Mxpr) && isempty(mx) ? 0 : mx
end

@doap Apply(h,mxa::Mxpr) = mxpra(h,copy(margs(mxa)))

# Apply(f, expr, levelspec): replace the heads of the parts at the given levels.
@doap Apply(f, expr::Mxpr, inspec) = deepunsetfixed!(applylevels(f, expr, make_level_specification(expr, inspec)))
@doap Apply(f, expr, inspec) = expr

function applylevels(f, ex, spec, l = 0)
    isa(ex, Mxpr) || return ex
    d = nodedepth(spec, ex)
    ex = mxpra(mhead(ex), mapmargs(a -> applylevels(f, a, spec, l + 1), margs(ex)))
    inlevel(spec, l, d) ? mxpra(f, margs(ex)) : ex
end

@doap function Apply(h::SJSym,arr::AbstractArray{T}) where T<:Number
    h == :Plus && return convert(T,sum(arr))
    h == :Times && return convert(T,prod(arr))
    mx
end

### Hash

@mkapprule Hash nargs => 1
@doap Hash(x) = hash(x)

### Head

@sjdoc Head """
    Head(expr)

return the `Head` of `expr`.

`expr` may be a Symata expression or object of any Julia type.

!!! note
    The `Head` of a Julia expression is `Expr`, for instance,
    `Head( :( :( a = 1) ))` returns `Expr`. Note we have to quote twice, because one level of
    a quoted Julia expression is evaluated so that we can embed Julia code.
"""
@mkapprule Head  nargs =>  1
@doap Head(x) = head(x)
head(x::Mxpr) = mhead(x)
head(x) = typeof(x)
# FIXME consider making :Symbol evaluate to Symbol, as, for instance, Int64
head(s::SJSym) = :Symbol

## `Function` is the head of Symata pure functions. So we use a different head for Julia functions
# Unclear what to do here.
# typeof( (x) -> x) in
# Julia v0.4 : Function
# Julia v0.5 and later : a hash key or something

@sjdoc CompiledFunction """
    CompiledFunction

is the head of compiled functions.

Compiled functions can be written directly in the host language, Julia.
```
f = J( x -> x^2 )
```

They may also be compiled from Symata expressions

```
f = Compile([x], x^2)
```
"""
@doap Head(f::T) where {T<:Function} = :CompiledFunction

### Isa

@sjdoc Isa """
    Isa(x,type)

return `True` if `x` is of type `type`.
"""
@mkapprule Isa  nargs => 2

@doap Isa(x,T::DataType) = isa(x,T)
@doap Isa(x,T::Symbol) = isa(x,eval(T))
@doap Isa(x,T) = mx

#const Float = AbstractFloat

### ReleaseHold

#typealias Holds Union{Mxpr{:Hold}, Mxpr{:HoldForm}, Mxpr{:HoldPattern}, Mxpr{:HoldComplete}}

@mkapprule ReleaseHold nargs => 1

@sjdoc ReleaseHold """
    ReleaseHold(expr)

removes the outer layer of `Hold`, `HoldForm`, `HoldPattern`, and `HoldComplete` from `expr`.
"""

@doap function ReleaseHold(mxa::Holds)
#    length(margs(mxa)) == 0 && return mxpr(:Sequence)  ## delete theses lines after a while
    isempty(mxa) && return mxpr(:Sequence)
    length(mxa) > 1 && return  mxpra(:Sequence,margs(mxa))
#    length(margs(mxa)) > 1 && return  mxpra(:Sequence,margs(mxa))
    return mxa[1]
end

@doap ReleaseHold(ex) = ex

### Reverse

function Base.reverse(mx::Mxpr)
    mx1 = copy(mx)
    Base.reverse!(margs(mx1))
    return mx1
end

@sjdoc Reverse """
    Reverse(expr)

reverse the order of the arguments in `expr`.
"""

@mkapprule Reverse nargs => 1
@doap function Reverse(ex::Mxpr)
    isOrderless(ex) && return ex
    setfixed(mxpra(mhead(ex),reverse(margs(ex))))
end
@doap Reverse(ex::AbstractArray) = reverse(ex)

### Distribute

@mkapprule Distribute :nargs => 1:2

@sjdoc Distribute """
    Distribute(f(x1, x2, ...), g)

distribute `f` over `g` in the arguments: `Distribute(f(a + b, c + d))` is
`f(a, c) + f(a, d) + f(b, c) + f(b, d)`. The default for `g` is `Plus`.
"""
@doap function Distribute(ex::Mxpr, g = :Plus)
    args = margs(ex)
    any(a -> isa(a, Mxpr) && mhead(a) == g, args) || return ex
    choices = [(isa(a, Mxpr) && mhead(a) == g) ? collect(Any, margs(a)) : Any[a] for a in args]
    # Iterators.product varies the first index fastest; Mma varies the last fastest.
    terms = Any[mxpr(mhead(ex), Any[c[i] for i in 1:length(c)]...) for c in _lastfastest(choices)]
    mxpr(g, terms...)
end
@doap Distribute(x, g = :Plus) = x

_lastfastest(choices) = (reverse(t) for t in Iterators.product(reverse(choices)...))

### Subtract

@mkapprule Subtract :nargs => 2

@sjdoc Subtract """
    Subtract(a, b)

`a - b`.
"""
@doap Subtract(a, b) = doeval(mxpr(:Plus, a, mxpr(:Times, -1, b)))

### PadLeft, PadRight

@sjdoc PadLeft """
    PadLeft(list, n)
    PadLeft(list, n, x)

pad `list` on the left with `0`, or with `x`, to length `n`. If `list` is longer than `n`,
keep its last `n` elements. `list` may have any head.
"""

@sjdoc PadRight """
    PadRight(list, n)
    PadRight(list, n, x)

pad `list` on the right with `0`, or with `x`, to length `n`. If `list` is longer than `n`,
keep its first `n` elements. `list` may have any head.
"""

@mkapprule PadLeft :nargs => 2:3
@mkapprule PadRight :nargs => 2:3

# Cyclic padding with a list `x`, and padding of nested lists, are not implemented.
function _pad(ex::Mxpr, n::Integer, x, left::Bool)
    args = margs(ex)
    len = length(args)
    n < 0 && return nothing
    nargs = if n <= len
        left ? args[len-n+1:end] : args[1:n]
    else
        pad = Any[x for _ in 1:(n - len)]
        left ? vcat(pad, args) : vcat(args, pad)
    end
    return mxpra(mhead(ex), copy(nargs))
end

@doap function PadLeft(ex::Mxpr, n::Integer, x = 0)
    is_Mxpr(x, :List) && return mx
    res = _pad(ex, n, x, true)
    res === nothing ? mx : res
end

@doap function PadRight(ex::Mxpr, n::Integer, x = 0)
    is_Mxpr(x, :List) && return mx
    res = _pad(ex, n, x, false)
    res === nothing ? mx : res
end

### RotateLeft, RotateRight

@mkapprule RotateLeft :nargs => 1:2
@mkapprule RotateRight :nargs => 1:2

@sjdoc RotateLeft """
    RotateLeft(expr, n)

cycle the elements of `expr` `n` places to the left. The default for `n` is 1.
"""

@sjdoc RotateRight """
    RotateRight(expr, n)

cycle the elements of `expr` `n` places to the right. The default for `n` is 1.
"""
@doap RotateLeft(ex::Mxpr, n::Integer = 1) = mxpra(mhead(ex), circshift(copy(margs(ex)), -n))
@doap RotateRight(ex::Mxpr, n::Integer = 1) = mxpra(mhead(ex), circshift(copy(margs(ex)), n))

@sjdoc Reverse! """
    Reverse!(expr)

reverse the arguments of `expr` in place and return `expr`. Expressions with an `Orderless` head
are returned unchanged.
"""

@mkapprule Reverse! nargs => 1
@doap function Reverse!(ex::Mxpr)
    isOrderless(ex) && return ex
    reverse!(margs(ex))
    ex
end
@doap Reverse!(ex::AbstractArray) = reverse!(ex)

### Map

@mkapprule Map nargs => 1:3  """
    Map(f,expr)   f % expr

return `f` applied to each element in a `expr`.

    Map(f,expr,levelspec)

map at levels specified by `levelspec`.

`levelspec` is a standard level specification.

- `n`       levels `0` through `n`.
- `[n]`     level `n` only.
- `[n1,n2]` levels `n1` through `n2`

Negative indices count backwards from the deepest level.
`Infinity` specifies the deepest level.

`expr` is copied first. `f` can be a Symata object or a Julia function.

`Map` can be used in an operator form. For example `Map(f)(expr)`.
"""

@doap function Map(f::Function,expr::Mxpr)
    args = margs(expr)
    nargs = newargs(args)
    @inbounds for i in 1:length(args)
        nargs[i] = Base.invokelatest(f,args[i]) # Probably need more evaluation
    end
    mxpra(mhead(expr),nargs)
end

# Should we return an Array or a List ? We choose List now.
@doap function Map(f::Function, a::AbstractArray)
    nargs = newargs(length(a))
    @inbounds for i in 1:length(a)
        nargs[i] = Base.invokelatest(f,a[i])
    end
    mxpra(:List,nargs)
end

# We create one Mxpr outside the loop. Old
# code (commented out) created Mxpr every time.
# This saves 30 percent of time and allocation in some tests.
@doap Map(f,expr::Mxpr) =  _Map_one(f,expr::Mxpr)

function _Map_one(f,expr::Mxpr)
    args = margs(expr)
    nargs = newargs(args)
    mx1 = mxpr(f,0) # reserve one argument
    @inbounds for i in 1:length(args)
        mx1.args[1] = args[i]  # map f of one argument
        nargs[i] = doeval(mx1)
    end
    mxpra(mhead(expr),nargs)
end

## Optimize for a very special case.
## There are many such optimizations to do.
@doap function Map(sym::Symbol, expr::PlusT)
    sym != :Length && return _Map_one(sym,expr)
    sum(x -> symlength(x), expr)
end

mutable struct MapData
    action
end

## A bug in meaning of level spec of `2` is not caught because we check if p is Null below.
## level spec 2 should mean  from 1 to 2, but the level spec code interpreted it as 0 through 2.
@doap function Map(f,expr::Mxpr, inlevspec)
    levelspec = make_level_specification(expr, inlevspec)
    ex = recursive_copy(expr)
    data = MapData(nothing)
    action = LevelAction(data,
                         function (data,expr)
                         p = data.action.parent
                           if p != Null
                             p[data.action.subind] = mxpr(f,expr)
                           end
                         end)
    data.action = action
    zero = inlevelzero(levelspec, ex)
    traverse_levels!(action, levelspec, ex)
    if zero
        ex = mxpr(f,ex)
    end
    # The copied parts are marked evaluated; the new f(...) inside them must be evaluated.
    deepunsetfixed!(ex)
end

# An atom has no parts: Map(f, a) is a
@doap Map(f, x) = x

@curry_first Map

### MapAt

@mkapprule MapAt :nargs => 2:3  """
    MapAt(f, expr, n)

apply `f` to the part at position `n` in `expr`. Negative `n` counts from the end.

    MapAt(f, expr, [i, j, ...])

apply `f` to the part at position `[i, j, ...]`.

    MapAt(f, expr, [[i, j, ...], [k, l, ...], ...])

apply `f` to the parts at several positions, as returned by `Position`. If a position occurs
more than once, `f` is applied that many times.

    MapAt(f, positions)

an operator that applies `f` at `positions`.
"""

@doap function MapAt(f, expr::Mxpr, spec)
    posns = mapat_positions(spec)
    posns === nothing && return mx
    # Deeper positions first, so that applying `f` does not move the parts still to be done.
    sort!(posns, by = length, rev = true, alg = Base.Sort.DEFAULT_STABLE)
    res = expr
    for p in posns
        r = mapat1(f, res, p, 1)
        if r === NOMATCH
            @symwarn("MapAt: part $(wrapout(MListA(collect(Any, p)))) of $(wrapout(expr)) does not exist")
            return mx
        end
        res = r
    end
    res
end

function mapat_positions(spec)
    isa(spec, Integer) && return [[spec]]
    is_Mxpr(spec, :List) || return nothing
    all(x -> isa(x, Integer), margs(spec)) && return [collect(Int, margs(spec))]
    all(p -> is_Mxpr(p, :List) && all(x -> isa(x, Integer), margs(p)), margs(spec)) || return nothing
    [collect(Int, margs(p)) for p in margs(spec)]
end

# `ex` with `f` applied to the part at `p[k:end]`, or NOMATCH if there is no such part.
function mapat1(f, ex, p, k)
    k > length(p) && return mxpr(f, ex)
    isa(ex, Mxpr) || return NOMATCH
    n = length(ex)
    i = p[k] < 0 ? n + 1 + p[k] : p[k]
    if i == 0
        h = mapat1(f, mhead(ex), p, k + 1)
        return h === NOMATCH ? h : mxpra(h, copy(margs(ex)))
    end
    1 <= i <= n || return NOMATCH
    a = mapat1(f, ex[i], p, k + 1)
    a === NOMATCH && return a
    args = copy(margs(ex))
    args[i] = a
    mxpra(mhead(ex), args)
end

@curry_split MapAt


### MapIndexed

@mkapprule MapIndexed :nargs => 2:3  """
    MapIndexed(f, expr)

apply `f` to each element of `expr`, giving the position of the element as the second
argument: `f(e, [i])`.

    MapIndexed(f, expr, levelspec)

apply `f` to the parts at the levels in `levelspec`, as `f(part, [i, j, ...])`.
"""
@doap MapIndexed(f, expr::Mxpr) = mapindexed(f, expr, LevelSpecAtDepth(1))
@doap MapIndexed(f, expr::Mxpr, spec) = mapindexed(f, expr, make_level_specification(expr, spec))
@doap MapIndexed(f, x) = x

function mapindexed(f, ex, spec, pos = Int[])
    d = nodedepth(spec, ex)
    if isa(ex, Mxpr)
        args = newargs(length(ex))
        for (i, a) in enumerate(margs(ex))
            args[i] = mapindexed(f, a, spec, [pos; i])
        end
        ex = mxpra(mhead(ex), args)
    end
    inlevel(spec, length(pos), d) ? mxpr(f, ex, MListA(collect(Any, pos))) : ex
end

### MapAll

@mkapprule MapAll :nargs => 2  """
    MapAll(f, expr)

apply `f` to every part of `expr`, and to `expr`, innermost parts first. The same as
`Map(f, expr, [0, Infinity])`.
"""
@doap MapAll(f, expr) = mapall(f, expr)
mapall(f, ex) = mxpr(f, isa(ex, Mxpr) ? mxpra(mhead(ex), mapmargs(a -> mapall(f, a), margs(ex))) : ex)

### Scan

@mkapprule Scan :nargs => 2:3  """
    Scan(f, expr)

evaluate `f(e)` for each element `e` of `expr`, for its side effects, and return `Null`.
`Return(x)` in `f` stops the scan, which returns `x`.

    Scan(f, expr, levelspec)

evaluate `f` on the parts at the levels in `levelspec`, innermost parts first.
"""
@doap Scan(f, expr::Mxpr) = scan(f, expr, LevelSpecAtDepth(1))
@doap Scan(f, expr::Mxpr, spec) = scan(f, expr, make_level_specification(expr, spec))
@doap Scan(f, x) = Null

struct ScanStop
    val::Any
end

function scan(f, expr, spec)
    r = _scan(f, expr, spec, 0)
    isa(r, ScanStop) ? r.val : Null
end

function _scan(f, ex, spec, l)
    if isa(ex, Mxpr)
        for a in margs(ex)
            r = _scan(f, a, spec, l + 1)
            r === nothing || return r
        end
    end
    inlevel(spec, l, nodedepth(spec, ex)) || return nothing
    FUNCTION_RETURNED[] = false
    r = doeval(mxpr(f, ex))
    is_unwinding() && return ScanStop(r)
    FUNCTION_RETURNED[] && return ScanStop(r)
    is_Mxpr(r, :Return) && return ScanStop(length(r) == 0 ? Null : r[1])
    nothing
end

### Tally

@mkapprule Tally :nargs => 1  """
    Tally(list)

a list of `[e, n]`, where `n` is the number of times `e` occurs in `list`, in the order of
first occurrence. Elements are compared with `SameQ`.
"""
@doap function Tally(lst::Mxpr{:List})
    elts = Any[]
    counts = Int[]
    index = Dict{Any,Int}()
    for x in margs(lst)
        k = LitKey(x)
        i = get(index, k, 0)
        if i == 0
            push!(elts, x)
            push!(counts, 1)
            index[k] = length(elts)
        else
            counts[i] += 1
        end
    end
    MListA(Any[MList(e, c) for (e, c) in zip(elts, counts)])
end

### Dispatch

@mkapprule Dispatch :nargs => 1  """
    Dispatch(rules)

the list of rules `rules`. Mma uses `Dispatch` to make applying many rules fast; Symata
returns the rules unchanged.
"""
@doap Dispatch(rules) = rules

### ToExpression

@sjdoc ToExpression """
    ToExpression(str)

convert string `str` to an expression.
"""

@mkapprule ToExpression nargs => 1:3
@doap ToExpression(s::String) = symataevaluate(Meta.parse(s), EvaluateJuliaSyntaxSimple())
@doap ToExpression(x) = x
set_sysattributes("ToExpression")

### Count

@sjdoc Count """
    Count(expr,pattern)

return the number of arguments in `expr` than match `pattern`.

    Count(expr, pattern, levelspec)

count the subexpressions at the levels given by `levelspec` that match `pattern`.

`Count(pattern)` can be used as the head of an expression,
as an operator. For instance, `cop = Count(_^2)` defines a function that counts
the number of arguments that have the form of a square.

`Count` also works when `expr` is a Julia `Dict`.
"""

@sjexamp( Count,
         ("Count(Range(10), _Integer)", "10"),
         ("Count(_Integer)(Range(10))", "10"),
         ("Count(Range(10), 2)", "1"))

set_sysattributes(:Count)

@mkapprule Count nargs => 1:3

@doap function Count(expr,pat)
    jp = compile_pattern(pat)
    count(x -> cmatch(x, jp), margs(expr))
end

@doap function Count(arr::AbstractArray, pat)
    jp = compile_pattern(pat)
    count(x -> cmatch(x, jp), arr)
end

## julia count is much faster than an explicit loop
@doap Count(expr::Mxpr,pat::Union{Number,Symbol,String}) = count(x -> x == pat, margs(expr))

# Count(expr, pat, levelspec)
@doap function Count(expr, pat, inlevelspec)
    levelspec = make_level_specification(expr, inlevelspec)
    data = CasesData(0, compile_pattern(pat))   # new_args holds the count
    action = LevelAction(data, (data, ex) -> (cmatch(ex, data.jp) && (data.new_args += 1); nothing))
    traverse_levels!(action, levelspec, expr; zero = true)
    data.new_args
end

@curry_last Count

### Cases

@sjdoc Cases """
    Cases(expr,pattern)

return the elements in `expr` that match `pattern`.

    Cases(expr,pattern,levelspec)

return the elements in `expr` on levels specified by `levelspec` that match `pattern`.

The head of the returned object is the same as that of `expr`.

`Cases(pattern)` can be used as the `Head` of an expression, as an operator.
For example, `getints = Cases(_Integer)`.
"""

@sjexamp( Cases,
         ("Cases([1,2.0,3,\"dog\"], _Integer)", "[1,3]"))

@mkapprule Cases nargs => 1:4

@doap function Cases(expr,pat)
    jp = compile_pattern(pat)
    MListA(filter(x -> cmatch(x, jp), margs(expr)))
end

@doap function Cases(expr,pat::RulesT)
    jp = compile_rule(pat)
    a = margs(expr)
    r = Array{eltype(a)}(undef, 0) ## same as newargs
    for ai in a
        (gotmatch,res) = replace_ptob(ai,jp)
        if gotmatch
            push!(r, res)
        end
    end
    return MListA(r)
end

## maybe better that pat be anything but Mxpr
@doap Cases(expr,pat::Union{Number,Symbol,String}) = mxpra(mhead(expr),filter(x -> x == pat, margs(expr)))

@doap function Cases(expr,pat,inlevelspec)
    levelspec = make_level_specification(expr, inlevelspec)
    _doCases(levelspec,expr,pat)
end

# Cases(expr, pat, levelspec, n): stop after `n` results.
@doap function Cases(expr, pat, inlevelspec, n::Integer)
    levelspec = make_level_specification(expr, inlevelspec)
    _doCases(levelspec, expr, pat, n)
end

mutable struct CasesData
    new_args
    jp
end

function _doCases(levelspec::LevelSpec, expr, pat, nmax = typemax(Int))
    new_args = newargs()
    nmax <= 0 && return mxpra(:List, new_args)
    if is_Mxpr(pat, (:Rule, :RuleDelayed))
        data = CasesData(new_args,compile_rule(pat))
        action = LevelAction(data, function (data, expr)
                             (gotmatch,res) = replace_ptob(expr,data.jp)
                             gotmatch && push!(data.new_args,res)
                             length(data.new_args) >= nmax && (action.levelbreak = true)
                             end)
    else
        data = CasesData(new_args,compile_pattern(pat))
        action = LevelAction(data, function (data, expr)
                             cmatch(expr,data.jp) && push!(data.new_args,sjcopy(expr))
                             length(data.new_args) >= nmax && (action.levelbreak = true)
                             end)
    end
    traverse_levels!(action, levelspec, expr; zero = true)
    mxpra(:List,new_args)
end

@curry_last Cases

### DeleteCases

@sjdoc DeleteCases """
    DeleteCases(expr,pattern)

deletes the elements in `expr` that match `pattern`.

The head of the returned object is the same as that of expr.

    DeleteCases(expr,pattern,levelspec)

deletes the parts on levels given by `levelspec` that match `pattern`.

`DelteCases(pattern)` can be used as the head of an expression, as an operator.
For example `noints = DeleteCases(_Integer)`.
"""

@sjexamp( DeleteCases,
         ("DeleteCases([1,2.0,3,\"dog\"], _Integer)", "[2.0,\"dog\"]"))


@mkapprule DeleteCases nargs => 1:4

@doap function DeleteCases(expr,pat)
    args = margs(expr)
    new_args = newargs()
    jp = compile_pattern(pat)
    @inbounds for i in 1:length(args)
        cmatch(args[i],jp) ? nothing : push!(new_args,sjcopy(args[i])) # The difference from Cases
    end
    rmx = mxpra(mhead(expr),new_args)
    return rmx
end

@doap function DeleteCases(expr, pat, inlevelspec)
    levelspec = make_level_specification(expr, inlevelspec)
    deletecases(expr, compile_pattern(pat), levelspec, 0)
end

# Delete parts at levels in `spec` that match `jp`. `l` is the level of `expr`.
function deletecases(expr, jp, spec, l)
    expr isa Mxpr || return expr
    new_args = newargs()
    for a in margs(expr)
        inlevel(spec, l + 1, nodedepth(spec, a)) && cmatch(a, jp) && continue
        push!(new_args, deletecases(a, jp, spec, l + 1))
    end
    return mxpra(mhead(expr), new_args)
end

@curry_last DeleteCases


### Push!

@sjdoc Push! """
    Push!(a,val)

pushes `val` onto the expression that `Symbol` `a` evaluates to.

!!!  note
   Typically, computer algebra systems follow the principle that expressions should be immutable.
   Rather than modify an expression, a copy is modified. `Push!` violates this principle. It could
   interact poorly with other parts of Symata.
"""

@sjexamp( Push!,
         ("ClearAll(a,b)",""),
         ("a = []",""),
         ("For(i=1, i < 1000, Increment(i), Push!(a,Symbol(\"b\$i\")))",""))

set_sysattributes(["Push!"],[:HoldFirst])
@builtin apprules(mx::Mxpr{:Push!}) = do_Push(mx,margs(mx)...)
do_Push(mx,args...) = mx
do_Push(mx,x::SJSym,val) = do_Push1(mx,symval(x),val)
do_Push1(mx,x,val) = mx
do_Push1(mx,x::Mxpr,val) = (push!(x.args,val); x)

### Pop!

@sjdoc Pop! """
    Pop!(expr)

pops a value from the arguments of `expr`.

`Pop!` mutates `expr`.
"""

@mkapprule Pop!

@doap function Pop!(mx1::Mxpr)
    length(mx1) < 1 && return mx1 # and warn or error
    pop!(mx1.args)
end

@doap Pop!(x) = x

@sjseealso_group(Pop!, Push!)


### ComposeList

@sjdoc ComposeList """
    ComposeList([f1,f2,...],x)

returns `[f1(x),f2(f1(x)),...]`.
"""
@mkapprule ComposeList nargs => 2

@doap function ComposeList(list::ListT,x)
    ops = reverse(margs(list))
    mout = mxpr(ops[1],x)
    nargs = newargs(1)
    nargs[1] = mout
    for i in 2:length(ops)
        mout = mxpr(ops[i],mout)
        push!(nargs,mout)
    end
    mxpra(:List,nargs)
end

@headdispatch evalifdelayed(r::Mxpr{:Rule}) = rhs(r)
@headdispatch evalifdelayed(r::Mxpr{:RuleDelayed}) = doeval(rhs(r))

### ReplacePart

@mkapprule ReplacePart  nargs => 1:3  """
    ReplacePart(expr, i => repl)

returns a copy of `expr` with the `i`th part replaced by `repl`

    ReplacePart(expr, repl, i)

is the same as `ReplacePart(expr, i => repl)` (an older Mathematica form).
"""

@doap ReplacePart(expr::Mxpr, new, pos) = doeval(mxpr(:ReplacePart, expr, mxpr(:Rule, pos, new)))

@doap ReplacePart(expr::Mxpr,arg::Union{RulesT,ListT}) = replacepart1(mx,expr,arg)

@curry_second ReplacePart

function replacepart1(mx,expr,arg)
    nexpr = deepunsetfixed(recursive_copy(expr)) ## Mma must use some kind of lazy copying
    replacepart(mx,nexpr,arg)
end

@headdispatch function replacepart(mx,expr,rule::RulesT)
    _rhs = evalifdelayed(rule)
    if listofpredq(lhs(rule), integerq)
       expr = replaceonepart(mx,expr,lhs(rule),evalifdelayed(rule))
    elseif listq(lhs(rule)) # lhs is a List
        foreach( x -> (expr = replaceonepart(mx,expr,x,_rhs)), lhs(rule))
    else
       expr = replaceonepart(mx,expr,lhs(rule),_rhs)
    end
    expr
end

@headdispatch function replacepart(mx,expr,arg::ListT)
    if listofpredq(arg,ruleq)
        foreach( r -> (expr = replaceonepart(mx,expr,lhs(r),evalifdelayed(r))), arg)
    end
    expr
end

@headdispatch function replaceonepart(mx,expr,_lhs::Integer,_rhs)
    if _lhs == 0
        expr = mxprnewhead(expr,_rhs)
    else
        expr[posnegi(expr,_lhs)] = _rhs
    end
    expr
end

@headdispatch function replaceonepart(mx,expr,_lhs::ListT,_rhs)
    if ! listofpredq(_lhs,integerq)
        @symwarn("$_lhs is not a part specification")
        return mx
    end
    setpart2!(expr, _rhs,margs(_lhs)...)
    expr
end

### Level

@mkapprule Level nargs => 2:3

@sjdoc Level """
    Level(expr,levelspec)

returns a list of all parts at `levelspec`.

    Level(expr,levelspec,f)

applies `f` to each part in the returned list.

`Level` traverses the expression breadth first. Negative indices count from the
depth of the entire expression, rather than from each leaf.
"""


mutable struct LevelData
    levellist
    action
end


@doap function Level(expr, inlevelspec)
    levelspec = make_level_specification(expr,inlevelspec)
    nargs = newargs()
    data = LevelData(nargs,nothing)
    action = LevelAction(data,
                         function(data,expr)
#                         act = data.action
                           push!(data.levellist,expr)
                         end)
    data.action = action
    traverse_levels!(action, levelspec, expr; zero = true)
    mxpra(:List,nargs)
end

@doap function Level(expr, inlevelspec, f)
    levelspec = make_level_specification(expr,inlevelspec)
    nargs = newargs()
    data = LevelData(nargs,nothing)
    action = LevelAction(data,
                         function(data,expr)
                           push!(data.levellist,mxpr(f,expr))
                         end)
    data.action = action
    traverse_levels!(action, levelspec, expr; zero = true)
    mxpra(:List,nargs)
end

