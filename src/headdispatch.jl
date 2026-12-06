#### Dispatch on the head of an expression
#
# An `Mxpr` does not carry its head in its type (see dev/core.md, stage D.2), so Julia cannot
# select a method by the head of an argument. `@headdispatch` gives the old syntax its old
# meaning: in
#
#     @headdispatch f(x::Mxpr{:Times}, n::Integer) = ...
#
# `Mxpr{:Times}` means "an `Mxpr` with head `Times`". The macro rewrites the method to take an
# extra "head tag" argument for each positional argument, `Head{:Times}` here, and `f` gets one
# untyped entry method per arity that computes the tags and calls the rewritten method:
#
#     _hd_f_2(::Head{:Times}, ::HeadTag, x::Mxpr, n::Integer) = ...
#     f(a1, a2) = _hd_f_2(headtag(a1), headtag(a2), a1, a2)
#
# An argument whose type names no head gets the tag type `HeadTag`, which every tag has. So the
# order of specificity between methods is the same as with the head in the type.
#
# Rules:
# - Every method of a function listed in `HEAD_DISPATCHED` goes through the macro (directly, or
#   via `@doap` and `@mkapprule`), and the macro accepts only those functions.
#   `check_headdispatch()` (run by the tests) verifies this.
# - Varargs methods may not name a head; they become methods of `_hd_f_va`. A call that no
#   fixed-arity method accepts is passed to them (see `hd_catchall!`).
# - All methods of a given arity forward keyword arguments, or none does. Put a method with
#   keyword arguments first.
# - In `do_X`, where `X` starts with a capital letter (a builtin), the first argument is the
#   expression being evaluated, whose head is `X`. It is not tagged, and `mx::Mxpr{:X}` there
#   just means `mx::Mxpr`.
# - A docstring before the macro call documents the rewritten method (`_hd_f_n`).
# - For a function owned by another module (`Base.show`), the entry methods are typed with
#   the method's argument types with heads removed (`Base.show(io::IO, x::Mxpr)`), so that
#   Symata does not take over the function for other types.
#
# The tag of an expression is looked up in `HEADTAGS`, filled with the heads that some method
# names. Any other head gets `OtherHead()`, which no method names, so it changes nothing.
# Building `Head{h}()` from a run-time `h` costs about 66 ns, the lookup about 7 ns (Julia 1.13).

abstract type HeadTag end
struct Head{T} <: HeadTag end
"Tag of an `Mxpr` whose head no method names."
struct OtherHead <: HeadTag end
"Tag of an argument that is not an `Mxpr`."
struct NoHead <: HeadTag end

const HEADTAGS = Dict{Symbol,HeadTag}()

register_headtag(h::Symbol) = (HEADTAGS[h] = Head{h}(); nothing)

"""
    headtag(x)

The head tag of `x`: `Head{:h}()` if `x` is an expression with head `h` named by some method
defined with `@headdispatch`, `OtherHead()` for other expressions and `NoHead()` otherwise.
"""
@inline function headtag(x)
    x isa Mxpr || return NoHead()
    h = x.head
    h isa Symbol || return OtherHead()
    return get(HEADTAGS, h, OtherHead())::HeadTag
end

"""
    HEAD_DISPATCHED

Functions with a method that dispatches on the head of an argument. All their methods must go
through `@headdispatch`. Qualified names (`Base.show`) are written as strings.
"""
const HEAD_DISPATCHED = Set{String}([
    # sortorderless.jl
    "any_expt", "canonexpr_orderless!", "collectordered!", "compactsumlike!", "distribute_minus_one",
    "distribute_minus_one_a", "do_canon_power!", "jslexless", "lessblanknoname", "mulpowers",
    "numeric_coefficient", "numeric_expt", "numsfirst!", "whichinfinity",
    # other files
    "Base.show", "_do_Comparison", "_get_pattern_names", "_mpow", "_pushfacs!", "_replaceall",
    "_sjtopy", "_surd", "_upset_one", "coefficient", "coefficient_free1", "do_Abs",
    "do_BinarySearch", "do_Cases", "do_Collect", "do_Compile", "do_ComposeList", "do_Conjugate",
    "do_ConstantArray", "do_Counts", "do_DateList", "do_Dot", "do_Element", "do_Extract",
    "do_Factorial", "do_Flatten", "do_FromCharacterCode", "do_FromDigits", "do_Block", "do_Subsets", "do_Tally", "do_Det", "do_GenHead", "do_Help", "do_HypergeometricPFQ",
    "do_IntegerPartitions", "do_ListQ", "do_Log", "do_Map", "do_Mean", "do_MeijerG",
    "do_Module", "do_NIntegrate", "do_Norm", "do_Not", "do_Numerator", "do_PermutationQ",
    "do_Power", "do_Random", "do_RandomInteger", "do_ReleaseHold", "do_ReplacePart", "do_Replace", "do_ReplaceAll",
    "do_ReplaceRepeated", "do_Riffle", "do_Save", "do_Set", "do_SetAttributes", "do_Sign",
    "do_Solve", "do_Sort", "do_Split", "do_StringJoin", "do_SymataCall", "do_Total",
    "do_Tr", "do_Transpose", "do_VectorQ", "do_With", "do_expand_power", "doexpand",
    "dogenhead", "evalifdelayed", "find_numerator", "fix_integrate_piecewise", "get_part_one_ind", "is_ComplexInfinity",
    "is_Infintity", "latex_display", "latex_needsparen", "latex_string", "list_to_conditional_expression", "listoflistsofpredq",
    "listoflistsofsamelengthpredq", "listoflistsofsamelengthq", "listofpredq", "listq", "make_level_specification", "make_sjiter",
    "make_sjitera", "makerat", "matrixq", "maybeflatten", "mulfacs",
    "mxpr_to_expr", "pow_sign", "replace", "replaceall", "replaceonepart", "replacepart",
    "ruleq", "sequencespec", "setdelayed", "sortless", "substcopy", "tolist",
    "vectorq", "will_print_minus",
])

# Type aliases that stand for expressions with given heads (defined in mxpr.jl).
const HD_ALIASES = Dict{Symbol,Vector{Symbol}}(
    :Orderless => [:Plus, :Times],
    :BlankXXX => [:Blank, :BlankSequence, :BlankNullSequence],
    :Rules => [:Rule, :RuleDelayed],
    :RulesT => [:Rule, :RuleDelayed],
    :Holds => [:Hold, :HoldForm, :HoldPattern, :HoldComplete],
    :FlatT => [:Plus, :Times, :And, :Or, :LCM, :GCD],
    :ListT => [:List], :PowerT => [:Power], :TimesT => [:Times], :PlusT => [:Plus], :RuleT => [:Rule],
)

# Entries defined so far: key => whether they forward keyword arguments.
const HD_ENTRIES = Dict{Any,Bool}()

# Functions with a varargs method, and the catch-all methods waiting for one: fname => (module, definition).
const HD_HAS_VA = Set{String}()
const HD_PENDING_CATCHALL = Dict{String,Vector{Any}}()

# A catch-all method `_hd_f_n(::Any..., a1, ..., an) = _hd_f_va(a1, ..., an)` passes calls that no
# method of arity n accepts to the varargs methods. It is defined only if `f` has a varargs method
# (otherwise the call fails either way). This keeps small families small: when at most three
# methods match (Julia's `max_methods`), a call compiles to a chain of `isa` tests on the tags,
# as it did with the head in the type, instead of a dynamic dispatch.
function hd_catchall!(fstr, mod::Module, def)
    if fstr in HD_HAS_VA
        Core.eval(mod, def)
    else
        push!(get!(HD_PENDING_CATCHALL, fstr, Any[]), (mod, def))
    end
    nothing
end

function hd_va!(fstr)
    fstr in HD_HAS_VA && return nothing
    push!(HD_HAS_VA, fstr)
    for (mod, def) in pop!(HD_PENDING_CATCHALL, fstr, Any[])
        Core.eval(mod, def)
    end
    nothing
end

# Called at load time, before an entry method is defined. True if the entry is new.
function hd_new_entry!(key, haskw::Bool)
    if haskey(HD_ENTRIES, key)
        HD_ENTRIES[key] == haskw ||
            error("@headdispatch: $key: all methods of one arity must forward keyword arguments, or none")
        return false
    end
    HD_ENTRIES[key] = haskw
    return true
end

_ismxpr(T) = T === :Mxpr || T == :(Symata.Mxpr) || T == _SG(:Mxpr)

# Names in the generated code refer to Symata, so that the macro works in submodules too.
_SG(s::Symbol) = GlobalRef(Symata, s)

_mentions_mxpr(T) = _ismxpr(T) || (T isa Symbol && haskey(HD_ALIASES, T)) ||
    (T isa Expr && any(_mentions_mxpr, T.args))

# The head `h` in `Mxpr{:h}`, or `nothing`.
function _curlyhead(T)
    (T isa Expr && T.head === :curly && length(T.args) == 2 && _ismxpr(T.args[1])) || return nothing
    h = T.args[2]
    h isa QuoteNode && return h.value
    (h isa Expr && h.head === :quote) && return h.args[1]
    # `Mxpr{Symbol("h")}`, as written in some `@eval` loops
    (h isa Expr && h.head === :call && h.args[1] === :Symbol && length(h.args) == 2 && h.args[2] isa String) &&
        return Symbol(h.args[2])
    nothing
end

# Split an argument type into (type with heads removed, heads or nothing, whether a
# non-`Mxpr` value is accepted).
function _hd_type(T)
    h = _curlyhead(T)
    h !== nothing && return (_SG(:Mxpr), Symbol[h], false)
    T isa Symbol && haskey(HD_ALIASES, T) && return (_SG(:Mxpr), HD_ALIASES[T], false)
    if T isa Expr && T.head === :curly && T.args[1] === :Union
        heads = Symbol[]
        others = Any[]
        for m in T.args[2:end]
            (mt, mh, _) = _hd_type(m)
            if mh === nothing
                _mentions_mxpr(m) && error("@headdispatch: unsupported argument type $T")
                push!(others, m)
            else
                append!(heads, mh)
            end
        end
        isempty(heads) && return (T, nothing, true)
        newT = isempty(others) ? _SG(:Mxpr) : :(Union{$(_SG(:Mxpr)), $(others...)})
        return (newT, heads, !isempty(others))
    end
    (T isa Expr && _mentions_mxpr(T) && !(T.head === :curly && T.args[1] === :Union)) &&
        error("@headdispatch: unsupported argument type $T")
    return (T, nothing, true)
end

function _tagtype(heads, nonmxpr)
    heads === nothing && return _SG(:HeadTag)
    tags = Any[:($(_SG(:Head)){$(QuoteNode(h))}) for h in heads]
    nonmxpr && push!(tags, _SG(:NoHead))
    length(tags) == 1 ? tags[1] : :(Union{$(tags...)})
end

_fnamestring(name) = string(name)
_shortname(name) = name isa Symbol ? string(name) : string(name.args[end] isa QuoteNode ? name.args[end].value : name.args[end])

"""
    headdispatch_def(def)

The rewriting done by `@headdispatch`. Returns an expression to be escaped and evaluated in Symata.
"""
function headdispatch_def(def::Expr)
    d = MacroTools.splitdef(def)
    name = d[:name]
    fstr = _fnamestring(name)
    fstr in HEAD_DISPATCHED || error("@headdispatch: $fstr is not listed in HEAD_DISPATCHED")
    short = _shortname(name)
    owned = name isa Symbol
    isdo = owned && length(short) > 3 && startswith(short, "do_") && isuppercase(short[4])   # a builtin, do_Head
    alltags = Symbol[]
    positional = Any[]   # (name, newtype)
    tags = Any[]         # tag types, `nothing` for an untagged position
    vararg = nothing
    for (i, a) in enumerate(d[:args])
        (aname, atype, slurp, default) = MacroTools.splitarg(a)
        default === nothing || error("@headdispatch: default values are not supported: $def")
        aname === nothing && (aname = gensym("arg"))
        if slurp
            _mentions_mxpr(atype) && error("@headdispatch: a varargs argument may not name a head: $a")
            vararg = (aname, atype)
            continue
        end
        if isdo && i == 1
            h = _curlyhead(atype)
            if h !== nothing
                string(h) == short[4:end] || error("@headdispatch: first argument of $short has head $h")
                atype = _SG(:Mxpr)
            end
            push!(positional, (aname, atype))
            push!(tags, nothing)
            continue
        end
        (newT, heads, nonmxpr) = _hd_type(atype)
        heads === nothing || append!(alltags, heads)
        push!(positional, (aname, newT))
        push!(tags, _tagtype(heads, nonmxpr))
    end
    haskw = !isempty(d[:kwargs])
    kwfwd = haskw ? [Expr(:parameters, :(kw...))] : []
    names = [p[1] for p in positional]
    regs = [:($(_SG(:register_headtag))($(QuoteNode(h)))) for h in unique(alltags)]
    va = Symbol("_hd_", short, "_va")
    newargs = [:($(p[1])::$(p[2])) for p in positional]
    if vararg !== nothing
        any(t -> !(t === nothing || t == _SG(:HeadTag)), tags) && error("@headdispatch: a varargs method may not name a head: $def")
        push!(newargs, Expr(:..., :($(vararg[1])::$(vararg[2]))))
        d2 = copy(d); d2[:name] = va; d2[:args] = newargs
        k = length(positional)
        enames = [Symbol("a", i) for i in 1:k]
        key = (fstr, :va, k)
        entry = :($name($(kwfwd...), $(enames...), rest...) = $va($(kwfwd...), $(enames...), rest...))
        return quote
            Core.@__doc__ $(MacroTools.combinedef(d2))
            if $(_SG(:hd_new_entry!))($(QuoteNode(key)), $haskw)
                $entry
            end
            $(_SG(:hd_va!))($fstr)
        end
    end
    n = length(positional)
    inner = Symbol("_hd_", short, "_", n)
    tagpos = findall(!isnothing, tags)
    tagargs = [:(::$(tags[i])) for i in tagpos]
    d2 = copy(d); d2[:name] = inner; d2[:args] = vcat(tagargs, newargs)
    enames = [Symbol("a", i) for i in 1:n]
    tagcalls = [:($(_SG(:headtag))($(enames[i]))) for i in tagpos]
    if owned
        eargs = enames
        key = (fstr, n)
    else
        eargs = [:($(enames[i])::$(positional[i][2])) for i in 1:n]
        key = (fstr, n, Tuple(replace(string(p[2]), "Symata." => "") for p in positional))
    end
    anytags = [:(::Any) for _ in tagpos]
    catchall = :($inner($(kwfwd...), $(anytags...), $(enames...)) = $va($(kwfwd...), $(enames...)))
    quote
        $(regs...)
        Core.@__doc__ $(MacroTools.combinedef(d2))
        if $(_SG(:hd_new_entry!))($(QuoteNode(key)), $haskw)
            @inline $name($(kwfwd...), $(eargs...)) = $inner($(kwfwd...), $(tagcalls...), $(enames...))
            $(_SG(:hd_catchall!))($fstr, @__MODULE__, $(QuoteNode(catchall)))
        end
    end
end

# "@headdispatch " if `fname` is in `HEAD_DISPATCHED`, else "". For methods built from strings.
hdprefix(fname::AbstractString) = fname in HEAD_DISPATCHED ? "@headdispatch " : ""

"""
    @headdispatch function definition

Define a method that may dispatch on the heads of its arguments, written `x::Mxpr{:h}`.
See the comments at the top of headdispatch.jl.
"""
macro headdispatch(def)
    esc(headdispatch_def(def))
end

"""
    check_headdispatch()

Return a list of methods of functions in `HEAD_DISPATCHED` that bypass `@headdispatch`: for a
function owned by Symata, any method with a typed argument; for another module's function, a
method defined in Symata that is more specific than one of its entry methods. The list should
be empty.
"""
function check_headdispatch()
    bad = Any[]
    for fstr in HEAD_DISPATCHED
        f = Core.eval(Symata, Meta.parse(fstr))
        if parentmodule(f) === Symata
            for m in methods(f)
                all(T -> T === Any || T == Vararg{Any}, Base.unwrap_unionall(m.sig).parameters[2:end]) || push!(bad, m)
            end
        else
            entries = [k for k in keys(HD_ENTRIES) if k[1] == fstr && length(k) == 3]
            esigs = [Tuple{typeof(f), (Core.eval(Symata, Meta.parse(t)) for t in k[3])...} for k in entries]
            for m in methods(f)
                (m.module === Symata || parentmodule(m.module) === Symata) || continue
                any(s -> m.sig <: s && m.sig != s, esigs) && push!(bad, m)
            end
        end
    end
    bad
end
