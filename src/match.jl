## Pattern matcher
##
## A pattern is compiled once (`compile_pattern`) into a tree of `PNode`s. Each pattern
## name gets a slot number; captures are stored in a vector indexed by slot.
##
## Matching is depth first with backtracking. Each match function takes a continuation `k`,
## a function of no arguments that matches the rest of the pattern and returns `true` on
## success. A match function returns `k()` once it has matched its part, and tries its other
## alternatives if `k()` returns `false`. A binding made before calling `k()` is undone if
## `k()` fails, so on success the slots hold the captures of the whole match.
##
## Sequence patterns (`__`, `___`, `Repeated`, `Optional`) are matched against runs of
## arguments of varying length. Expressions whose head has the attribute `Orderless` are
## matched against all arrangements of their arguments, and expressions whose head is `Flat`
## allow a pattern to match a run of arguments wrapped in the head.

abstract type PNode end

# An atom, or an expression with no pattern constructs. Compared with `litmatch`.
struct PLit <: PNode
    val::Any
end

# `Blank`. `head` is `:All`, a symbol (an `Mxpr` head), or a Julia type.
struct PBlank <: PNode
    head::Any
end

# `BlankSequence` (`min == 1`) or `BlankNullSequence` (`min == 0`)
struct PSeq <: PNode
    head::Any
    min::Int
end

# `Pattern(name, pat)`
struct PNamed <: PNode
    name::Symbol
    slot::Int
    pat::PNode
end

# `PatternTest(pat, test)`
struct PTest <: PNode
    pat::PNode
    test::Any
end

# `Condition(pat, cond)`
struct PCond <: PNode
    pat::PNode
    cond::Any
end

# `Alternatives(alts...)`. When `alts[i]` matches, the slots in `unbound[i]`, which occur only
# in the other alternatives, are bound to `Sequence()`.
struct PAlt <: PNode
    alts::Vector{PNode}
    unbound::Vector{Vector{Int}}
end

# `Except(no)` or `Except(no, yes)`
struct PExcept <: PNode
    no::PNode
    yes::Union{PNode,Nothing}
end

# `Optional(pat, default)`. `Optional(pat)` with no known default has default `NoDefault()`:
# it matches only if the argument is present.
struct NoDefault end
struct POptional <: PNode
    pat::PNode
    default::Any
end

# `Repeated` or `RepeatedNull`
struct PRepeated <: PNode
    pat::PNode
    min::Int
    max::Int
end

# An expression containing pattern constructs.
# `isseq[i]` is true if `args[i]` can match a sequence of arguments.
# `minsuf[i]` is the least number of arguments that `args[i:end]` can match, and
# `maxsuf[i]` the greatest.
# `olorder` is the order in which arguments are matched when the head is `Orderless`:
# literals, then other single patterns, then sequence patterns. `olminsuf` and `olmaxsuf`
# are the corresponding suffix bounds.
struct PExpr <: PNode
    head::PNode
    args::Vector{PNode}
    isseq::Vector{Bool}
    minsuf::Vector{Int}
    maxsuf::Vector{Int}
    olorder::Vector{Int}
    olminsuf::Vector{Int}
    olmaxsuf::Vector{Int}
    # If the head has OneIdentity and every argument but one is an Optional, the index of that one,
    # else 0. Then the pattern also matches what that argument matches, with the defaults bound.
    oneid::Int
end

"""
    CPattern

a compiled pattern: the root `PNode` and the pattern names, indexed by slot. `subpats` caches
the pattern that matches part of the arguments of a `Flat`, `Orderless` head (see `subset_pattern`).
"""
struct CPattern
    root::PNode
    names::Vector{Symbol}
    subpats::Base.RefValue{Any}
end

CPattern(root::PNode, names::Vector{Symbol}) = CPattern(root, names, Ref{Any}(nothing))

Base.show(io::IO, cp::CPattern) = print(io, "CPattern(", cp.root, ")")

#### Compiling

# This dict translates the requested Head to match in a Blank.
# We allow both Float and Real for AbstractFloat. In Mma, 'Real' means
# real floating point number.
const blank_head_dict = Dict(:String => :AbstractString,
                             :Float => :AbstractFloat,
                             :Real => :AbstractFloat)

# Nov 2016, added isa(head,Symbol) in order to handle [x__Integer]
# added UnionAll for Rational
function process_blank_head(inhead)
    head = get(blank_head_dict, inhead, inhead)
    ehead = (isa(head,Symbol) &&  Core.isdefined(Symata, head)) ? eval(head) : head  # Symbol may eval to DataType
    head = (isa(ehead, Symbol) || isa(ehead, Union{DataType, UnionAll})) ? ehead : head
end

const pattern_heads = (:Blank, :BlankSequence, :BlankNullSequence, :Pattern, :PatternTest,
                       :Condition, :Alternatives, :Except, :Optional, :Repeated,
                       :RepeatedNull, :HoldPattern)

has_pattern_construct(x) = false
function has_pattern_construct(mx::Mxpr)
    h = mhead(mx)
    isa(h, Symbol) && h in pattern_heads && return true
    has_pattern_construct(h) && return true
    for a in margs(mx)
        has_pattern_construct(a) && return true
    end
    false
end

"""
    compile_pattern(pat)::CPattern

compile the pattern expression `pat` for matching.
"""
function compile_pattern(pat)
    slots = Dict{Symbol,Int}()
    names = Symbol[]
    root = compile_node(pat, slots, names)
    CPattern(root, names)
end

compile_pattern(cp::CPattern) = cp

function getslot!(slots, names, name::Symbol)
    haskey(slots, name) && return slots[name]
    push!(names, name)
    slots[name] = length(names)
end

blank_head(mx) = symlength(mx) == 0 ? :All : process_blank_head(mx[1])

function compile_node(x, slots, names)
    isa(x, Mxpr) || return PLit(x)
    has_pattern_construct(x) || return PLit(x)
    h = mhead(x)
    n = symlength(x)
    if h === :HoldPattern
        n == 1 || sjthrow(ExactNumArgsErr("HoldPattern", n, 1))
        return compile_node(x[1], slots, names)
    elseif h === :Blank
        return PBlank(blank_head(x))
    elseif h === :BlankSequence
        return PSeq(blank_head(x), 1)
    elseif h === :BlankNullSequence
        return PSeq(blank_head(x), 0)
    elseif h === :Pattern
        n == 2 || sjthrow(ExactNumArgsErr("Pattern", n, 2))
        name = x[1]
        isa(name, Symbol) || symerror("Pattern: name $name is not a symbol")
        slot = getslot!(slots, names, name)
        return PNamed(name, slot, compile_node(x[2], slots, names))
    elseif h === :PatternTest
        n == 2 || sjthrow(ExactNumArgsErr("PatternTest", n, 2))
        return PTest(compile_node(x[1], slots, names), x[2])
    elseif h === :Condition
        n == 2 || sjthrow(ExactNumArgsErr("Condition", n, 2))
        return PCond(compile_node(x[1], slots, names), x[2])
    elseif h === :Alternatives
        alts = PNode[compile_node(a, slots, names) for a in margs(x)]
        altslots = [Int[slots[nm] for nm in unique(get_pattern_names(a))] for a in margs(x)]
        allslots = unique(reduce(vcat, altslots; init = Int[]))
        unbound = [setdiff(allslots, s) for s in altslots]
        return PAlt(alts, unbound)
    elseif h === :Except
        (n == 1 || n == 2) || sjthrow(TwoNumArgsErr("Except", 1:2, n))
        no = compile_node(x[1], slots, names)
        yes = n == 2 ? compile_node(x[2], slots, names) : nothing
        return PExcept(no, yes)
    elseif h === :Optional
        (n == 1 || n == 2) || sjthrow(TwoNumArgsErr("Optional", 1:2, n))
        return POptional(compile_node(x[1], slots, names), n == 2 ? x[2] : NoDefault())
    elseif h === :Repeated || h === :RepeatedNull
        (rmin, rmax) = repeat_range(x, h === :Repeated ? 1 : 0)
        return PRepeated(compile_node(x[1], slots, names), rmin, rmax)
    end
    hnode = compile_node(h, slots, names)
    args = PNode[compile_node(builtin_default(h, i, n, a), slots, names) for (i, a) in enumerate(margs(x))]
    return make_pexpr(hnode, args)
end

# Return (min, max) number of repeats for Repeated or RepeatedNull
function repeat_range(p, default_min)
    name = default_min == 0 ? "RepeatedNull" : "Repeated"
    n = symlength(p)
    (n == 1 || n == 2) || sjthrow(TwoNumArgsErr(name, 1:2, n))
    n == 1 && return (default_min, typemax(Int))
    rspec = p[2]
    if is_Mxpr(rspec, :List) && length(rspec) == 1 && isa(rspec[1], Integer)
        return (Int(rspec[1]), Int(rspec[1]))   # exactly n repeats
    elseif is_Mxpr(rspec, :List) && length(rspec) == 2 && isa(rspec[1], Integer) && isa(rspec[2], Integer)
        return (Int(rspec[1]), Int(rspec[2]))
    elseif isa(rspec, Integer)   # 0 or 1 through n, for RepeatedNull, Repeated resp.
        return (default_min, Int(rspec))
    end
    symerror("Expecting a number or a List of one or two numbers for range specification for ", name)
end

satadd(a::Int, b::Int) = (a == typemax(Int) || b == typemax(Int)) ? typemax(Int) : a + b

isseqnode(p::PNode) = false
isseqnode(p::Union{PSeq,PRepeated,POptional}) = true
isseqnode(p::Union{PNamed,PTest,PCond}) = isseqnode(p.pat)

nodemin(p::PNode) = 1
nodemin(p::PSeq) = p.min
nodemin(p::PRepeated) = p.min
nodemin(p::POptional) = 0
nodemin(p::Union{PNamed,PTest,PCond}) = nodemin(p.pat)

nodemax(p::PNode) = 1
nodemax(p::PSeq) = typemax(Int)
nodemax(p::PRepeated) = p.max
nodemax(p::POptional) = 1
nodemax(p::Union{PNamed,PTest,PCond}) = nodemax(p.pat)

# Try longer runs first? Blank sequences try the shortest run first, as in Mma.
seqgreedy(p::PNode) = false
seqgreedy(p::Union{PRepeated,POptional}) = true
seqgreedy(p::Union{PNamed,PTest,PCond}) = seqgreedy(p.pat)

function suffix_bounds(args, order)
    n = length(order)
    minsuf = zeros(Int, n + 1)
    maxsuf = zeros(Int, n + 1)
    for i in n:-1:1
        p = args[order[i]]
        minsuf[i] = minsuf[i+1] + nodemin(p)
        maxsuf[i] = satadd(maxsuf[i+1], nodemax(p))
    end
    (minsuf, maxsuf)
end

olrank(p::PNode) = isseqnode(p) ? 2 : isa(p, PLit) ? 0 : 1

function make_pexpr(hnode, args)
    isseq = Bool[isseqnode(a) for a in args]
    (minsuf, maxsuf) = suffix_bounds(args, 1:length(args))
    olorder = sortperm(map(olrank, args))   # sortperm is stable
    (olminsuf, olmaxsuf) = suffix_bounds(args, olorder)
    PExpr(hnode, args, isseq, minsuf, maxsuf, olorder, olminsuf, olmaxsuf, oneid_index(hnode, args))
end

function oneid_index(hnode, args)
    (isa(hnode, PLit) && isa(hnode.val, Symbol) && get(getssym(hnode.val).attr, :OneIdentity, false)) || return 0
    opt = findall(a -> isa(a, POptional), args)
    (length(args) >= 2 && length(opt) == length(args) - 1) || return 0
    findfirst(a -> ! isa(a, POptional), args)
end

# Mma takes the default of `Optional(pat)` from `Default(f, i, n)`. Symata has no `Default`;
# the built-in defaults are 0 in Plus, 1 in Times and 1 for the exponent of Power.
function builtin_default(h, i, n, a)
    (is_Mxpr(a, :Optional) && length(a) == 1) || return a
    d = h === :Plus ? 0 : h === :Times ? 1 : (h === :Power && i == 2 && n == 2) ? 1 : nothing
    d === nothing ? a : mxpr(:Optional, a[1], d)
end


#### Pattern names

# Walk a (pattern) expression collecting all of the Pattern names
function get_pattern_names(ex)
    names = Symbol[]
    _get_pattern_names(names,ex)
    return names
end

@headdispatch _get_pattern_names(names,x) = nothing

@headdispatch function _get_pattern_names(names, b::Mxpr{:Pattern})
    push!(names,b[1])
    symlength(b) > 1 && _get_pattern_names(names, b[2])
end

@headdispatch function _get_pattern_names(names,mx::Mxpr)
    for arg in margs(mx)
        _get_pattern_names(names,arg)
    end
end

#### Match state

struct Unbound end
const UNBOUND = Unbound()

struct MState
    capt::Vector{Any}
    names::Vector{Symbol}
end

# A pattern with no names never writes to the state, so all such patterns share one.
const _nostate = MState(Any[], Symbol[])
MState(cp::CPattern) = isempty(cp.names) ? _nostate : MState(fill!(Vector{Any}(undef, length(cp.names)), UNBOUND), cp.names)

ktrue() = true

# Bind `slot` to `v` and continue, or check `v` against an earlier binding.
function bindslot(st::MState, slot::Int, v, k)
    cur = st.capt[slot]
    if cur === UNBOUND
        st.capt[slot] = v
        k() && return true
        st.capt[slot] = UNBOUND
        return false
    end
    return _sjeq(cur, v) && k()
end

"""
    captdict(st::MState)

return the bound captures as a `Dict` from pattern name to value.
"""
function captdict(st::MState)
    d = Dict{SJSym,Any}()
    for i in eachindex(st.capt)
        v = st.capt[i]
        v === UNBOUND || (d[st.names[i]] = v)
    end
    d
end

# Substitute the current captures into `cond`, evaluate, and test for `True`.
evalcond(cond, st::MState) = doeval(substcopy(cond, st)) === true

#### Matching a single expression

# Literal atoms. Integers compare with `==`. Other numbers must be identical,
# except that floats compare with `==` among floats.
# Literals compare as in Mma's SameQ: `1` does not match `1.0`. See `litequal`.
const litmatch = litequal

# For instance, in x_Integer, we match Integer.
# The head is usually not inferred, so we branch rather than dispatch.
@inline function match_head(head, ex)
    isa(head, Symbol) && return head === :All || (isa(ex, Mxpr) && mhead(ex) === head)
    isa(head, Type) && return isa(ex, head)
    isa(ex, Mxpr) && _sjeq(mhead(ex), head)
end

pmatch(p::PLit, ex, st::MState, k) = litmatch(p.val, ex) && k()

pmatch(p::PBlank, ex, st::MState, k) = match_head(p.head, ex) && k()

# A sequence pattern in a position that holds a single expression matches a sequence of length one.
function pmatch(p::Union{PSeq,PRepeated,POptional}, ex, st::MState, k)
    (nodemin(p) <= 1 <= nodemax(p)) || return false
    matchseqnode(p, Any[ex], 1, 1, st, k)
end

function pmatch(p::PNamed, ex, st::MState, k)
    pat = p.pat
    isa(pat, PBlank) && return match_head(pat.head, ex) && bindslot(st, p.slot, ex, k)   # fast path
    isseqnode(pat) && return matchseqnode(p, Any[ex], 1, 1, st, k)
    pmatch(pat, ex, st, () -> bindslot(st, p.slot, ex, k))
end

function pmatch(p::PTest, ex, st::MState, k)
    pat = p.pat
    isa(pat, PBlank) && return match_head(pat.head, ex) && run_pattern_test(p.test, ex) && k()   # fast path
    isseqnode(pat) && return matchseqnode(p, Any[ex], 1, 1, st, k)
    pmatch(pat, ex, st, () -> run_pattern_test(p.test, ex) && k())
end

function pmatch(p::PCond, ex, st::MState, k)
    isseqnode(p.pat) && return matchseqnode(p, Any[ex], 1, 1, st, k)
    pmatch(p.pat, ex, st, () -> evalcond(p.cond, st) && k())
end

function pmatch(p::PAlt, ex, st::MState, k)
    for i in eachindex(p.alts)
        pmatch(p.alts[i], ex, st, () -> bind_empty(st, p.unbound[i], 1, k)) && return true
    end
    false
end

# Bind unbound slots among `slots[i:end]` to `Sequence()`
function bind_empty(st::MState, slots, i, k)
    i > length(slots) && return k()
    s = slots[i]
    st.capt[s] === UNBOUND || return bind_empty(st, slots, i + 1, k)
    bindslot(st, s, mxpr(:Sequence), () -> bind_empty(st, slots, i + 1, k))
end

# Does `p` match `ex`? Captures made while testing are undone.
function matches_isolated(p::PNode, ex, st::MState)
    saved = copy(st.capt)
    res = pmatch(p, ex, st, ktrue)
    copyto!(st.capt, saved)
    res
end

function pmatch(p::PExcept, ex, st::MState, k)
    matches_isolated(p.no, ex, st) && return false
    p.yes === nothing ? k() : pmatch(p.yes, ex, st, k)
end

function pmatch(p::PExpr, ex, st::MState, k)
    if isa(p.head, PLit)   # the usual case. No need for a closure
        isa(ex, Mxpr) && litmatch(p.head.val, mhead(ex)) && matchargs(p, ex, st, k) && return true
        return p.oneid > 0 && match_oneid(p, ex, st, k)
    end
    isa(ex, Mxpr) || return false
    pmatch(p.head, mhead(ex), st, () -> matchargs(p, ex, st, k))
end

# Bind the defaults of the Optional arguments of `p`, then match argument `p.oneid` to `ex`.
function match_oneid(p::PExpr, ex, st::MState, k)
    bind_defaults(p.args, 1, p.oneid, st, () -> pmatch(p.args[p.oneid], ex, st, k))
end

function bind_defaults(args, i, skip, st::MState, k)
    i > length(args) && return k()
    i == skip && return bind_defaults(args, i + 1, skip, st, k)
    matchseqnode(args[i], Any[], 1, 0, st, () -> bind_defaults(args, i + 1, skip, st, k))
end

function matchargs(p::PExpr, ex::Mxpr, st::MState, k)
    args = margs(ex)
    n = length(args)
    h = mhead(ex)
    n < p.minsuf[1] && return false
    # Orderless matters only for n > 1, and Flat only if some pattern can take a longer run.
    (flat, orderless) = (isa(h, Symbol) && (n > 1 || n > p.minsuf[1])) ? flat_orderless(h) : (false, false)
    (flat || n <= p.maxsuf[1]) || return false
    if orderless
        used = falses(n)
        return match_orderless(p, args, used, 1, n, h, flat, st, k)
    end
    matchseq(p, 1, args, 1, h, flat, st, k)
end

function flat_orderless(h::Symbol)
    attr = getssym(h).attr
    (get(attr, :Flat, false), get(attr, :Orderless, false))
end

#### Matching sequences of arguments

# Match the argument patterns `p.args[i:end]` to `args[j:end]`.
# `h` is the head of the expression, `flat` is true if it has attribute `Flat`.
function matchseq(p::PExpr, i::Int, args, j::Int, h, flat::Bool, st::MState, k)
    pats = p.args
    i > length(pats) && return j > length(args) && k()
    rem = length(args) - j + 1
    rem < p.minsuf[i] && return false
    (flat || rem <= p.maxsuf[i]) || return false
    pat = pats[i]
    if p.isseq[i]
        lo = nodemin(pat)
        flat || (lo = max(lo, rem - p.maxsuf[i+1]))
        hi = min(nodemax(pat), rem - p.minsuf[i+1], seqrun(pat, args, j, rem))
        lens = seqgreedy(pat) ? (hi:-1:lo) : (lo:hi)
        for len in lens
            matchseqnode(pat, args, j, len, st,
                         () -> matchseq(p, i + 1, args, j + len, h, flat, st, k)) && return true
        end
        return false
    end
    a = args[j]
    # Fast paths for the most common patterns, without allocating a continuation.
    if isa(pat, PLit)
        return litmatch(pat.val, a) && matchseq(p, i + 1, args, j + 1, h, flat, st, k)
    elseif !flat && isa(pat, PBlank)
        return match_head(pat.head, a) && matchseq(p, i + 1, args, j + 1, h, flat, st, k)
    elseif !flat && isa(pat, PNamed) && isa(pat.pat, PBlank)
        match_head(pat.pat.head, a) || return false
        cur = st.capt[pat.slot]
        cur === UNBOUND || return _sjeq(cur, a) && matchseq(p, i + 1, args, j + 1, h, flat, st, k)
        st.capt[pat.slot] = a
        matchseq(p, i + 1, args, j + 1, h, flat, st, k) && return true
        st.capt[pat.slot] = UNBOUND
        return false
    end
    pmatch(pat, a, st, () -> matchseq(p, i + 1, args, j + 1, h, flat, st, k)) && return true
    if flat && may_have_head(pat, h)   # match a run of arguments wrapped in the head
        for len in 2:(rem - p.minsuf[i+1])
            sub = mxpra(h, args[j:j+len-1])
            pmatch(pat, sub, st, () -> matchseq(p, i + 1, args, j + len, h, flat, st, k)) && return true
        end
    end
    false
end

# False if `p` cannot match an expression with head `h`. Used to skip trying `p` against
# runs of arguments wrapped in a `Flat` head `h`.
may_have_head(p::PNode, h) = true
may_have_head(p::PLit, h) = false
may_have_head(p::PBlank, h) = blank_may_have_head(p.head, h)
may_have_head(p::Union{PNamed,PTest,PCond}, h) = may_have_head(p.pat, h)
may_have_head(p::PAlt, h) = any(a -> may_have_head(a, h), p.alts)
may_have_head(p::PExpr, h) = !isa(p.head, PLit) || _sjeq(p.head.val, h)

function blank_may_have_head(head, h)
    isa(head, Symbol) && return head === :All || head === h
    isa(head, Type) && return Mxpr <: head
    _sjeq(head, h)
end

# An upper bound on the length of a run starting at `args[j]` that `p` can match.
# For a blank sequence, this is the length of the run of arguments with the required head.
seqrun(p::PNode, args, j, rem) = rem
seqrun(p::PNamed, args, j, rem) = seqrun(p.pat, args, j, rem)
function seqrun(p::PSeq, args, j, rem)
    p.head === :All && return rem
    for t in 0:rem-1
        match_head(p.head, args[j+t]) || return t
    end
    rem
end

# Match sequence pattern `p` to the run `args[j:j+len-1]`.
function matchseqnode(p::PSeq, args, j, len, st::MState, k)
    for t in j:j+len-1
        match_head(p.head, args[t]) || return false
    end
    k()
end

function matchseqnode(p::PRepeated, args, j, len, st::MState, k)
    (p.min <= len <= p.max) || return false
    match_repeat(p.pat, args, j, j + len, st, k)
end

function match_repeat(pat, args, j, stop, st::MState, k)
    j == stop && return k()
    pmatch(pat, args[j], st, () -> match_repeat(pat, args, j + 1, stop, st, k))
end

function matchseqnode(p::POptional, args, j, len, st::MState, k)
    len == 1 && return pmatch(p.pat, args[j], st, k)
    (len == 0 && ! isa(p.default, NoDefault)) || return false
    isa(p.pat, PNamed) || return k()   # bind the name to the default value
    bindslot(st, p.pat.slot, p.default, k)
end

function matchseqnode(p::PNamed, args, j, len, st::MState, k)
    matchseqnode(p.pat, args, j, len, st,
                 () -> bindslot(st, p.slot, mxpra(:Sequence, args[j:j+len-1]), k))
end

function matchseqnode(p::PTest, args, j, len, st::MState, k)
    matchseqnode(p.pat, args, j, len, st,
                 () -> all(t -> run_pattern_test(p.test, args[t]), j:j+len-1) && k())
end

function matchseqnode(p::PCond, args, j, len, st::MState, k)
    matchseqnode(p.pat, args, j, len, st, () -> evalcond(p.cond, st) && k())
end

#### Orderless

# Match the argument patterns, in the order `p.olorder[i:end]`, to the arguments not yet
# `used`. `nfree` is the number of unused arguments.
function match_orderless(p::PExpr, args, used, i::Int, nfree::Int, h, flat::Bool, st::MState, k)
    order = p.olorder
    i > length(order) && return nfree == 0 && k()
    nfree < p.olminsuf[i] && return false
    (flat || nfree <= p.olmaxsuf[i]) || return false
    pat = p.args[order[i]]
    if isseqnode(pat)
        lo = nodemin(pat)
        flat || (lo = max(lo, nfree - p.olmaxsuf[i+1]))
        hi = min(nodemax(pat), nfree - p.olminsuf[i+1])
        if i == length(order)   # the last pattern takes all remaining arguments
            (lo <= nfree <= hi) || return false
            lo = hi = nfree
        end
        lens = seqgreedy(pat) ? (hi:-1:lo) : (lo:hi)
        for len in lens
            choose_subset(args, used, len, 1, Int[],
                          sub -> matchseqnode(pat, args[sub], 1, len, st,
                                              () -> match_orderless(p, args, used, i + 1, nfree - len, h, flat, st, k))) && return true
        end
        return false
    end
    for j in eachindex(args)
        used[j] && continue
        used[j] = true
        pmatch(pat, args[j], st,
               () -> match_orderless(p, args, used, i + 1, nfree - 1, h, flat, st, k)) && return true
        used[j] = false
    end
    if flat && !isa(pat, PLit) && may_have_head(pat, h)
        for len in 2:(nfree - p.olminsuf[i+1])
            choose_subset(args, used, len, 1, Int[],
                          sub -> pmatch(pat, mxpra(h, args[sub]), st,
                                        () -> match_orderless(p, args, used, i + 1, nfree - len, h, flat, st, k))) && return true
        end
    end
    false
end

# Call `f(sub)` for each set `sub` of `len` unused indices, in increasing order, marking them used
# during the call. `sub` holds the indices chosen so far, all less than `start`.
function choose_subset(args, used, len, start, sub, f)
    length(sub) == len && return f(copy(sub))
    for j in start:length(args)
        used[j] && continue
        used[j] = true
        push!(sub, j)
        choose_subset(args, used, len, j + 1, sub, f) && return true
        pop!(sub)
        used[j] = false
    end
    false
end

#### PatternTest

@sjdoc PatternTest """
    PatternTest

A `PatternTest` is entered using backticks.

Test for positive integers.

    pi = MatchQ(x_Integer`Positive`)
    pi(10)

Test for numbers between `-1` and `1`.

    p = _`J(x -> -1 < x < 1)`
"""

function run_pattern_test(test, ex)
    t = isa(test,Symbol) ? mxpr(symval(test),0) : isa(test,Function) ?
        mxpr(test,0) : symerror("PatternTest: unrecognized test $test")
    apply_test(ex, t)
end

function apply_test(ex,test)
    is_Mxpr(test) || symerror("PatternTest: Pattern test to match is not a Mxpr. $test of type ", typeof(test))
    test.args[1] = ex
    res = apprules(test)        # we decide that apprules (builtin) overrides and up or down values.
    res == true && return true
    res == false && return false
    has_downvalues(test) && return doeval(applydownvalues(test)) == true
    false
end

#### Entry points

"""
    cmatch(ex, cp::CPattern)

return `true` if `ex` matches the compiled pattern `cp`.
"""
cmatch(ex, cp::CPattern) = pmatch(cp.root, ex, MState(cp), ktrue)

"""
    cmatch_capt(ex, cp::CPattern)

return the `MState` holding the captures if `ex` matches `cp`, and `nothing` otherwise.
"""
function cmatch_capt(ex, cp::CPattern)
    st = MState(cp)
    pmatch(cp.root, ex, st, ktrue) ? st : nothing
end

matchq(expr,pat) = cmatch(expr, compile_pattern(pat))

#### Matching part of the arguments of a Flat head

# As in Mma, a rule `h(p1, ..., pk) -> rhs` with a `Flat` head `h` applies to part of the
# arguments of `h(args...)` in `ReplaceAll`, `ReplaceRepeated` and down values (not in
# `MatchQ`, `Cases` or `Replace`): `a + b + c /. a + b -> x` gives `c + x`. This is tried only
# if the whole expression does not match.
#
# If `h` is only `Flat`, the lhs is matched against `h(run)` for each contiguous run of the
# arguments, longest first, then from the left, as Mma does. If `h` is also `Orderless`, any
# subset of the arguments may match. Trying the subsets in Mma's order (largest first) would
# take time exponential in the number of arguments when nothing matches, so we match
# `h(p1, ..., pk, rest__)` instead, which finds literal arguments first. When several subsets
# match, the one chosen may differ from Mma's (which matters only with a condition, or for the
# values given to the pattern names).

# The hidden pattern name for the arguments left over. It cannot be typed, so no rhs contains it.
const SUBSET_REST = Symbol("##rest")

# A literal lhs such as `a + b` is compiled to a `PLit`. View it as an expression pattern.
subset_root(p::PNode) = p
subset_root(p::PLit) = isa(p.val, Mxpr) ? make_pexpr(PLit(mhead(p.val)), PNode[PLit(a) for a in margs(p.val)]) : p

"""
    subset_pattern(cp::CPattern)

`cp` is `h(p1, ..., pk)`. Return `h(p1, ..., pk, rest__)`, where `rest` is the last slot. The
slots of `cp` keep their numbers. Built on first use and cached in `cp`.
"""
function subset_pattern(cp::CPattern)
    sp = cp.subpats[]
    sp === nothing || return sp::CPattern
    root = subset_root(cp.root)::PExpr
    names = vcat(cp.names, [SUBSET_REST])
    rest = PNamed(SUBSET_REST, length(names), PSeq(:All, 1))
    cp.subpats[] = CPattern(make_pexpr(root.head, PNode[root.args..., rest]), names)
end

"""
    subset_replace(ex, cp::CPattern, cond, rhs)

if `cp` is `h(p1, ..., pk)` with a `Flat` head `h`, try to match it to part of the arguments
of `ex` (see above). `cond(st)` is a further test on the captures in `st`. Return `ex` with the
matched part replaced by `rhs` with the captures substituted, or `nothing`.
"""
function subset_replace(ex::Mxpr, cp::CPattern, cond, rhs)
    root = subset_root(cp.root)
    (isa(root, PExpr) && isa(root.head, PLit)) || return nothing
    h = mhead(ex)
    (isa(h, Symbol) && root.head.val === h) || return nothing
    args = margs(ex)
    n = length(args)
    lmin = max(1, root.minsuf[1])   # the shortest part the lhs can match
    n > lmin || return nothing
    (flat, orderless) = flat_orderless(h)
    flat || return nothing
    if orderless
        sp = subset_pattern(cp)
        st = MState(sp)
        pmatch(sp.root, ex, st, () -> cond(st)) || return nothing
        nargs = newargs()
        append!(nargs, margs(st.capt[end]))
        push!(nargs, substcopy(rhs, st))
        return mxpra(h, nargs)
    end
    st = MState(cp)
    for len in (n - 1):-1:lmin, j in 1:(n - len + 1)
        run = mxpra(h, args[j:j+len-1])
        if pmatch(cp.root, run, st, () -> cond(st))
            nargs = newargs()
            append!(nargs, view(args, 1:j-1))
            push!(nargs, substcopy(rhs, st))
            append!(nargs, view(args, j+len:n))
            return mxpra(h, nargs)
        end
    end
    nothing
end

#### Ordering rules

# How general a pattern node is: literals are least general, then blanks with a head,
# then blanks, then sequence patterns. A test or condition counts as a head constraint.
generality(p::PLit) = -1
generality(p::PBlank) = p.head === :All ? 2 : 1
generality(p::PSeq) = p.head === :All ? 4 : 3
generality(p::PNamed) = generality(p.pat)
generality(p::Union{PTest,PCond}) = min(generality(p.pat), 1)
generality(p::PAlt) = maximum(generality, p.alts; init = -1)
generality(p::PExcept) = 2
generality(p::POptional) = 3
generality(p::PRepeated) = 3
# A compound pattern such as `f_(x__List)` constrains its argument like a blank with a head.
generality(p::PExpr) = 1

"""
    rule_rank(lhs::CPattern)

return a key for ordering rules from most specific to most general: the generality of the
most general element of the lhs, the sum over all elements, and minus the number of tests on
blanks with a head (`ntests`). Rules with equal keys are tried in the order they were defined.
"""
function rule_rank(cp::CPattern)
    root = cp.root
    isa(root, PExpr) || return (generality(root), generality(root), -ntests(root))
    (mx, sm) = (-1, 0)
    for a in root.args
        (m, s) = rank_sum(a)
        mx = max(mx, m)
        sm += s
    end
    (mx, sm, -ntests(root))
end

# The number of tests and conditions on blanks that already have a head. Breaks ties:
# `x_Integer`EvenQ`` is tried before `x_Integer`, as in Mma (6 and later). A test on `_`
# alone counts as a head (see `generality`), so `_`EvenQ`` and `_Integer` stay tied.
ntests(p::PNode) = 0
ntests(p::PNamed) = ntests(p.pat)
ntests(p::Union{PTest,PCond}) = ntests(p.pat) + (generality(p.pat) <= 1 ? 1 : 0)
ntests(p::PExpr) = ntests(p.head) + sum(ntests, p.args; init = 0)

function rank_sum(p::PNode)
    g = generality(p)
    (g, g)
end

function rank_sum(p::PExpr)
    (mx, sm) = rank_sum(p.head)
    for a in p.args
        (m, s) = rank_sum(a)
        mx = max(mx, m)
        sm += s
    end
    (mx, sm)
end

# `a` and `b` are compiled rules
isless_rules(a::Mxpr, b::Mxpr) = rule_rank(a[1]) < rule_rank(b[1])
