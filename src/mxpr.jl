############################################################
#                                                          #
#  The top part of this file contains system state. There  #
#  is more in kernelstate.jl.                              #
#                                                          #
############################################################

"""
    SJDOCS

is the dictionary containing documentation for Symata symbols.
"""
const SJDOCS = Dict{Symbol,Any}()
#import Base.Markdown

"""
    @sjdoc sym::Symbol str::String

associate Symata language documentation `str` with `sym`.
"""
macro sjdoc(sym,str)
    SJDOCS[sym] = Markdown.parse(str)
    nothing
end

function sjdocfun(sym, str)
    SJDOCS[sym] = Markdown.parse(str)
    nothing
end

## Types SSJSym and Mxpr
# SSJSym are Symata symbols
# Mxpr are Symata expressions

"""
    MxprArgs

type of container for the arguments of
an `Mxpr`. This is currently `Array{Any,1}`.
"""
const MxprArgs = Array{Any,1}

"""
    MxprArgType

eltype of container for the arguments of
an `Mxpr`. This is currently `Any`.
"""
const MxprArgType = Any
const MxprArgT  = Any
# The free symbols of an `Mxpr`. Sets are small, so a vector searched with `===` is faster than
# a `Dict`. Unordered, no duplicates.
const FreeSyms = Vector{Symbol}

# The empty set, shared by all new expressions so they need not allocate one. Never mutate it:
# add symbols only through `ownsyms!` or to a set made with `FreeSyms()`.
const NOSYMS = FreeSyms()

"""
    SymString

Union{Symbol,String}, either a Symbol or
a String.
"""
const SymString  = Union{Symbol,String}

# FIXME. This is inconsistent with interface of AbstractUnitRange{T}. Can't 'show' it.
"""
    UnitRangeInf

like `UnitRange`, but the upper limit is "infinity"
"""
struct UnitRangeInf{T<:Real} #    <: AbstractUnitRange{T}
    start::T
    stop::Symbol
end

UnitRangeInf(start) = UnitRangeInf(start, :Inf)

# AbstractMxpr is not used for anything
# abstract AbstractMxpr

## Help for builtin types print documentation for fields, or at least lists them.
## How can we do this ?

"""
    Mxpr

is the type representing Symata expressions. The head is stored in the field `head`. Methods that
select on the head of an argument are written with `@headdispatch` (headdispatch.jl).
"""
mutable struct Mxpr
    """
       head
    the `head` of the Symata expression.
    """
    head::Any
    args::MxprArgs
    fixed::Bool
    canon::Bool
    syms::FreeSyms
    age::UInt64
end

const SJSymAttrs = Dict{Symbol,Bool}
const SJSymDVs =  Array{Any,1}
const SJSymuVs =  Array{Any,1}

"""
    newattributes()

get a new container for attributes
of an instance of `SSJSym`.
"""
newattributes() = SJSymAttrs()

"""
    newdownvalues()

get a new container for downvalues
of an instance of `SSJSym`.
"""
newdownvalues() = Array{Any}(undef, 0)

"""
    newupvalues()

get a new container for upvalues
of an instance of `SSJSym`.
"""
newupvalues() = Array{Any}(undef, 0)

# Almost all symbols use Any for parameter T.  We experimented a bit
# with a value of Int for some symbols It may be better to have no
# parameter, or that it means something else.
#
# Note that Mma will create a packed array of Ints with Range[n]. Upon changing setting an element to
# a value of a different type, an Any array is created and the array of Ints is copied. This can be
# seen by timing these operations with a large value such as n=10^6
#
# The name of the Symata symbol is a Symbol. The symbol table maps
# Symbol to SSJSym.  There is only one element in val::Array{T,1}. It
# is much faster to set this value, than to set a field val::T.
#
# If the value was set with SetDelayed, we set the delayed bit.  But,
# this is only used, so far, in printing definitions to be read
# later. Since a := b is probably far less common than a = b, I guess
# that it is better to store the delayed bit in a Dict, But, this
# would have to be profiled.
#
## It will almost certainly be more efficient for most symbols to store up/downvalues, attributes, and definition
## In an external structure. Or, to somehow leave these them unallocated till needed.
## For symbols with downvalues, getting a field might be faster than looking up in a table.
abstract type AbstractSJSym end

"""
    SSJSym{T}

struct storing information about Symata symbols.
Symata symbol names are Julia `Symbol`s. These
names are used to lookup and modify the properties
of the symbol, which are stored in an object of
type `SSJSym{T}`.

Fields

* `val` is the value of the symbol, that is what the
symbol name is bound to.
* `attr` stores the `Attributes` of the symbol.
* `downvalues`, `upvalues` store Symata code defining
up and down values.
* `cdownvalues`, `cupvalues` store the same rules with their patterns compiled
for matching, in the same order.
* Downvalues whose lhs contains no pattern constructs, such as `f(1) = 2`, are not in
`downvalues`. They are in `ldownvalues` (as given) and `cldownvalues` (compiled), in the
order defined, and `ldvindex` maps the lhs to the index in these vectors. They are tried
before the other downvalues.
* `age` the time of the last modification measured in
passes through the evaluation sequence.
* `definition` "function" definitions associated with
the symbol.
"""
mutable struct SSJSym{T}  <: AbstractSJSym
    val::Array{T,1}
    attr::SJSymAttrs
    downvalues::SJSymDVs
    upvalues::SJSymDVs
    cdownvalues::SJSymDVs  # downvalues with patterns compiled by `compile_rule`. Same order.
    cupvalues::SJSymDVs    # upvalues with patterns compiled by `compile_rule`. Same order.
    ldownvalues::SJSymDVs  # downvalues with literal lhs, as given
    cldownvalues::SJSymDVs # same, compiled
    ldvindex::Dict{Any,Int}  # LitKey(lhs) => index in ldownvalues
    age::UInt64
    definition::Mxpr
end

struct Qsym
    context::Symbol
    name::Symbol
end

########################################################################
# SSJSym                                                               #
# data associated with Symata symbols are instances of type SSJSym     #
# SJSym is just Symbol. It is an older abstraction. Maybe we need it ! #
########################################################################
"""
    SJSym

The type of names of Symata symbols. Currently `SJSYM==Symbol`.
This abstraction was maintained for a while.
"""
const SJSym = Symbol

### Symbol Table

"""
    SymTab

symbol table for Symata symbols. This
maps symbol names to objects of type
`SSJSym`, which store information about
the symbol.
"""
const SymTab = Dict{Symbol,SSJSym}

"""
    newsymtable()

create a new symbol table of type `SymTab`
"""
newsymtable() = SymTab()

"""
    SYMTABLES

a dictionary mapping symbol table names
to symbol tables.
"""
const SYMTABLES = Dict{Symbol,SymTab}()
SYMTABLES[:System] = newsymtable()
SYMTABLES[:Main] = newsymtable()

function getcontexts()
    sort!(map(string, collect(keys(SYMTABLES))))
end

function getsymbolsincontext(s)
    c = Symbol(s)
    ! haskey(SYMTABLES,c) && error("No context named ", s)
    sort!(map(string, collect(keys(SYMTABLES[c]))))
end

function  get_context_symtab(context_name::SymString)
    cn = Symbol(context_name)
    if ! haskey(SYMTABLES, cn)
        SYMTABLES[cn] = newsymtable()
    end
    SYMTABLES[cn]
end

function get_context_symtab(s::Qsym)
    get_context_symtab(s.context)
end

mutable struct CurrentContextT
    name::Symbol
    symtab::SymTab
end

function CurrentContextT(name::Symbol)
    CurrentContextT(name, get_context_symtab(name))
end

const CurrentContext = CurrentContextT(:System)

function get_current_context_name()
    CurrentContext.name
end

function set_current_context(name::Symbol)
    CurrentContext.name = name
    CurrentContext.symtab = get_context_symtab(name)
#    println("Set current context to $name")
end

"""
    sjimportall(src::Symbol, targ::Symbol)

Import all symbols in the symbol table of context
`src` to the symbol table of `targ`.
"""
function sjimportall(src::Symbol, targ::Symbol)
    tc = get_context_symtab(targ)
    for (k,v) in get_context_symtab(src)
        tc[k] = v
    end
    nothing
end

#### Evalage

## Counter for timestamps ("age") of instances of SSJSym and Mxpr
mutable struct Evalage
    t::UInt64
end
const evalage = Evalage(0)

"""
    increvalage()

increment the counter of the
number of passes through the
evaluation sequence.
"""
increvalage() = evalage.t += 1
getevalage() = evalage.t

#### System Symbols

# These are more or less the "builtin" symbols
# After filling the Dict, its contents should be static.
## TODO: make use of this
## This dict is independent of the attempt at using Contexts below.
const system_symbols = Dict{Symbol,Bool}()

register_system_symbol(s::SymString) =  system_symbols[Symbol(s)] = true
is_system_symbol(s::SymString) =  system_symbols[Symbol(s)]

get_system_symbols() = sort!(collect(keys(system_symbols)))

### Down values

# We store the Mxpr definition to define downvalues. These
# can be written to a file.
const DOWNVALUEDEFDICT = Dict{Any,Any}()

get_downvalue_def(lhs) = get(DOWNVALUEDEFDICT, lhs, NullMxpr)
set_downvalue_def(lhs,rhs) = (DOWNVALUEDEFDICT[lhs] = rhs)
delete_downvalue_def(lhs) =  haskey(DOWNVALUEDEFDICT,lhs) ? delete!(DOWNVALUEDEFDICT,lhs) : nothing

#### Up values

const UPVALUEDEFDICT = Dict{Any,Any}()
get_upvalue_def(lhs) = get(UPVALUEDEFDICT, lhs, NullMxpr)
set_upvalue_def(lhs,rhs) = (UPVALUEDEFDICT[lhs] = rhs)
delete_upvalue_def(lhs) =  haskey(UPVALUEDEFDICT,lhs) ? delete!(UPVALUEDEFDICT,lhs) : nothing

## FWIF, there is no `const` data below this line.

###################################################################
###################################################################

const SJSymbol = Union{SJSym,Qsym}

"""
    GenHead

Stands for any head that is not a symbol, where heads are compared or ordered
(`jslexless`). It is not a type parameter of `Mxpr` any more.
"""
mutable struct GenHead
end

# We have a choice to carry the symbol name in the type parameter or a a field,
# in which case the value of the symbol is typed
# Form of these functions depend on whether the symbol name is a type parameter
# or a field

ssjsym(s::Symbol) = SSJSym{Any}(Any[s],newattributes(),newdownvalues(),newupvalues(),newdownvalues(),newupvalues(),
                                newdownvalues(),newdownvalues(),Dict{Any,Int}(),0,NullMxpr)

# Hmm. Careful, this only is the name if the symbol evaluates to itself
"""
    symname(s::SSJSym)

This is incorrectly named. It should
be `symval`. It is used only on unbound
symbols, that is symbols that are bound
to themselves.
"""
function symname(s::SSJSym)
    return symval(s)
end

"""
    symname(s::SJSym)

return the name of the Symata symbol `s`. In the
current implementation, Symata symbols are Julia `Symbol`s.
So `syname` is the identity.
"""
symname(s::SJSym) = s
symname(s::Qsym) = s.name

# intended to be used from within Julia, or quoted julia. not used anywhere in code
# @inline sjval(s::SJSym) = getssym(s).val[1]

"""
   getsymata(s::Symbol)

gets the value that `s` is bound to in Symata.
"""
getsymata(args...) = symval(args...)

"""
    symval(s::SJSym)

return the bound value of the `Symata` symbol with Julia-Symbol name `s`.
"""
function symval(s::SJSym)
    getssym(s).val[1]
end

function symval(s::Qsym)
    ssym = getssym(s)
    val = ssym.val[1]
    if val == s.name
        return s
    end
    val
end

# FIXME: this is causing a Markdown deprecation warning
# @doc doc"""
#     symval(s::SSJSym)

# Return the value bound to the Symata symbol `s`.
"""
    symval(s::SSJSym)

Return the value stored in the symbol
data `s`.
"""
function symval(s::SSJSym)
    s.val[1]
end

symval(x) = nothing  # maybe we should make this an error instead? We are using this method in symataevaluate.

## Sets an already existing Symata symbol
"""
   setsymata(s::Symbol, val)

binds `val` to `s` in Symata.
"""
setsymata(args...) = setsymval(args...)

"""
    setsymval(s::SSJSym, val)

Set (bind) the Symata symbol `s` to `val`.
"""
function setsymval(s::SSJSym, val)
    s.val[1] = val
    s.age = increvalage()
end

"""
    setsymval(s::SJSymbol, val)

If `s` is `Symbol`, set the Symata symbol that the Julia symbol `s` is bound to to `val`.
Note `s` can also be a `Qsym`.
"""
function setsymval(s::SJSymbol, val)
    setsymval(getssym(s), val)
end

# function setsymval(qs::Qsym,val)
#     setsymval(getssym(qs),val)
# end

function set_system_symval(s::SJSym, val)
    setsymval(get_system_ssym(s),val)
end

fastsetsymval(s::SJSym,val) = (getssym(s).val[1] = val)

fastsetsymval(s::SSJSym,val) = (s.val[1] = val)

"""
    isbound(s::SJSym)

return true if `s` is unbound, that is, if evaluates to itself.
"""
isbound(s::SJSym) = (symval(s) != s)

function setdefinition(s::SSJSym, val::Mxpr)
    s.definition = val
end

getdefinition(s::SSJSym) = s.definition

function setdefinition(sym::SJSymbol, val::Mxpr)
    setdefinition(getssym(sym) , val)
end

getdefinition(sym::SJSymbol) = getdefinition(getssym(sym))

clear_ownvalue_definition(sym::SJSym) = (getssym(sym).definition = NullMxpr)

#############################################################################
# All direct access to the val field in SSJSym occurs above this line.
# No other file accesses it directly.
#############################################################################

"""
    getsym(s)

Is the identity. This mainly exists to cause confusion
with `getssym`. Careful! this is not getssym.
"""
getsym(s) = s  # careful, this is not getssym

# Try storing values in a Dict instead of a field. Not much difference.
# @inline symval(s::SJSym) = return haskey(SYMVALTAB,s) ? SYMVALTAB[s] : s
# @inline function setsymval(s::SJSym,val)
# #     (getssym(s).val = val)
#      SYMVALTAB[s] = val
#      getssym(s).age = increvalage()
# end
# #@inline symval(s::SSJSym) = s.val

symage(s::SJSym) = getssym(s).age

import Base:  ==

# Two rules with the same lhs: the new one replaces the old. `f(1.0)` is not `f(1)`.
# Left-hand sides that differ only in the names of pattern variables are the same, as in Mma:
# `f(y_Integer) := ...` replaces `f(x_Integer) := ...`.
downvalue_lhs_equal(x, y) = litequal(x, y) || litequal(canon_patvars(x), canon_patvars(y))

# As in Mma, a `Condition` on the rhs counts as part of the lhs: `f(x_) := Condition(r, c)` and
# `f(x_) := r2` are different definitions.
downvalue_rule_equal(a, b) = downvalue_lhs_equal(rule_key(a), rule_key(b))
rule_key(r) = is_Mxpr(r[2], :Condition) && length(r[2]) == 2 ? mxpr(:Condition, r[1], r[2][2]) : r[1]

# Rename the pattern variables in `ex` to `#1`, `#2`, ... in order of first appearance, and
# the occurrences of these names after that (in a condition, say).
function canon_patvars(ex)
    names = Dict{Any,Symbol}()
    _canon_patvars(ex, names)
end
_canon_patvars(ex, names) = ex
_canon_patvars(ex::SJSym, names) = get(names, ex, ex)
function _canon_patvars(ex::Mxpr, names)
    if mhead(ex) === :Pattern && length(ex) == 2
        nm = get!(names, ex[1]) do
            Symbol("#", length(names) + 1)
        end
        return mxpr(:Pattern, nm, _canon_patvars(ex[2], names))
    end
    mxpr(_canon_patvars(mhead(ex), names), map(a -> _canon_patvars(a, names), margs(ex))...)
end

"""
    unset_downvalue(s, lhs)

remove the downvalue of `s` whose lhs is `lhs` (`HoldPattern(f(...))`). Return `true` if
there was one.
"""
function unset_downvalue(s::SJSymbol, lhs)
    ss = getssym(s)
    i = findfirst(r -> downvalue_lhs_equal(lhs, r[1]), ss.ldownvalues)
    if i !== nothing
        delete_downvalue_def(ss.ldownvalues[i][1])
        deleteat!(ss.ldownvalues, i)
        deleteat!(ss.cldownvalues, i)
        ss.ldvindex = Dict{Any,Int}(LitKey(r[1].root.val) => j for (j, r) in enumerate(ss.cldownvalues))
        ss.age = increvalage()
        return true
    end
    i = findfirst(r -> downvalue_lhs_equal(lhs, rule_key(r)), ss.downvalues)
    i === nothing && return false
    delete_downvalue_def(ss.downvalues[i][1])
    deleteat!(ss.downvalues, i)
    deleteat!(ss.cdownvalues, i)
    ss.age = increvalage()
    return true
end

"""
    set_downvalue(mx::Mxpr, s::SJSymbol, val)

sets a downvalue associated with `s` to `val`.
"""
function set_downvalue(mx::Mxpr, s::SJSymbol, val)
    set_downvalue(mx, getssym(s), val)
end

# TODO: fix this. necessary for Derivative
#typealias SS Union{SSJSym,Mxpr{GenHead}}
const SS = SSJSym
function set_downvalue(mx::Mxpr, s::SS, val)
    crule = compile_rule(val)
    root = crule[1].root
    if isa(root, PLit)
        key = LitKey(root.val)
        i = get(s.ldvindex, key, 0)
        if i > 0
            delete_downvalue_def(s.ldownvalues[i][1])
            s.ldownvalues[i] = val
            s.cldownvalues[i] = crule
        else
            push!(s.ldownvalues, val)
            push!(s.cldownvalues, crule)
            s.ldvindex[key] = length(s.ldownvalues)
        end
    else
        dvs = s.downvalues
        i = findfirst(r -> downvalue_rule_equal(val, r), dvs)
        if i !== nothing
            dvs[i] = val
            s.cdownvalues[i] = crule
        else
            # Insert after the rules that sort before or with `val`, as a stable sort would.
            i = something(findfirst(r -> isless_rules(crule, r), s.cdownvalues), length(dvs) + 1)
            # As in Mma, `f(x_) := Condition(r, c)` goes before `f(x_) := r2`, which would hide it.
            if is_Mxpr(val[2], :Condition)
                j = findfirst(r -> ! is_Mxpr(r[2], :Condition) && downvalue_lhs_equal(val[1], r[1]), dvs)
                j !== nothing && j < i && (i = j)
            end
            insert!(dvs, i, val)
            insert!(s.cdownvalues, i, crule)
        end
    end
    set_downvalue_def(val[1],mx)
    s.age = increvalage()
end

"""
    LitKey(ex)

a key for looking up the lhs of a downvalue that contains no patterns. Keys compare with
`litequal`, so that, for example, `f(1)` and `f(1.0)` are different keys.
"""
struct LitKey
    ex::Any
end

Base.hash(k::LitKey, h::UInt) = hash(k.ex, h)
Base.isequal(a::LitKey, b::LitKey) = litequal(a.ex, b.ex)

litequal(a, b) = _sjeq(a, b)
litequal(a::Number, b) = false
litequal(a, b::Number) = false
litequal(a::Number, b::Number) = a === b
litequal(a::Integer, b::Integer) = a == b
litequal(a::AbstractFloat, b::AbstractFloat) = a == b
function litequal(a::Mxpr, b::Mxpr)
    a === b && return true
    litequal(mhead(a), mhead(b)) || return false
    (aa, ba) = (margs(a), margs(b))
    length(aa) == length(ba) || return false
    @inbounds for i in eachindex(aa)
        litequal(aa[i], ba[i]) || return false
    end
    true
end

function clear_downvalue_definitions(sym::SJSymbol)
    for r in downvalues(sym)
        delete_downvalue_def(r[1])
    end
end

function clear_downvalues(s::SJSym)
    clear_downvalue_definitions(s)
    ss = getssym(s)
    ss.downvalues = newdownvalues()
    ss.cdownvalues = newdownvalues()
    ss.ldownvalues = newdownvalues()
    ss.cldownvalues = newdownvalues()
    ss.ldvindex = Dict{Any,Int}()
end

"""
    downvalues(s)

return all downvalues of `s`: those with a literal lhs, then the others in the order they are tried.
"""
function downvalues(s::SJSymbol)
    ss = getssym(s)
    isempty(ss.ldownvalues) ? ss.downvalues : vcat(ss.ldownvalues, ss.downvalues)
end

compiled_downvalues(s::SJSymbol) = getssym(s).cdownvalues

function jlistdownvaluedefs(sym::SJSymbol)
    dvs = downvalues(sym)
    dvlist = Array{Any,1}()
    @inbounds for i in 1:length(dvs)
        lhs = dvs[i][1]
        mx = get_downvalue_def(lhs)
        mx != NullMxpr && push!(dvlist, mx)
    end
    dvlist
end

# The number of symbols that have upvalues. While it is zero, the evaluation loop skips looking
# for upvalues. It may overcount (a removed symbol is not subtracted), never undercount.
const NUM_UPVALUE_SYMS = Ref(0)

# FIXME: storing and printing definition is partly broken here.
# Upvalues are ordered by `rule_rank`, like pattern downvalues.
function set_upvalue(mx, ins::SJSym,val)
    s = getssym(ins)
    uv = s.upvalues
    isempty(uv) && (NUM_UPVALUE_SYMS[] += 1)
    crule = compile_rule(val)
    i = findfirst(r -> downvalue_lhs_equal(val[1], r[1]), uv)
    if i !== nothing
        uv[i] = val
        s.cupvalues[i] = crule
    else
        i = something(findfirst(r -> isless_rules(crule, r), s.cupvalues), length(uv) + 1)
        insert!(uv, i, val)
        insert!(s.cupvalues, i, crule)
    end
    set_upvalue_def(val[1], mx)
    s.age = increvalage()
end

upvalues(s::SJSym) = getssym(s).upvalues
compiled_upvalues(s::SJSym) = getssym(s).cupvalues
has_upvalues(s::SJSym) = length(upvalues(s)) > 0

function clear_upvalue_definitions(sym::SJSym)
    s = getssym(sym)
    uvs = s.upvalues
    @inbounds for i in 1:length(uvs)
        lhs = uvs[i][1]
        delete_upvalue_def(lhs)
    end
end

function clear_upvalues(s::SJSym)
    clear_upvalue_definitions(s)
    ss = getssym(s)
    isempty(ss.upvalues) || (NUM_UPVALUE_SYMS[] -= 1)
    ss.upvalues = newupvalues()
    ss.cupvalues = newupvalues()
end

function jlistupvaluedefs(sym::SJSym)
    s = getssym(sym)
    uvs = s.upvalues
    uvlist = Array{Any,1}()
    @inbounds for i in 1:length(uvs)
        lhs = uvs[i][1]
        mx = get_upvalue_def(lhs)
        mx != NullMxpr && push!(uvlist, get_upvalue_def(lhs))
    end
    uvlist
end

########################################################
## SJSymbol access
#######################################################

function getssym(s::Symbol)
    if haskey(CurrentContext.symtab,s)
        return CurrentContext.symtab[s]
    else
        ns = ssjsym(s)
        CurrentContext.symtab[s] = ns
        return ns
    end
end

function getssym(qs::Qsym)
    res = getssym(qs.context, qs.name)
    if res == qs.name
        return qs
    end
    res
end

function getssym(context_name::Symbol, s::Symbol)
    symtab = get_context_symtab(context_name)
    if haskey(symtab,s)
        return symtab[s]
    else
        ns = ssjsym(s)
        symtab[s] = ns
        return ns
    end
end

get_system_ssym(s::Symbol) = getssym(:System, s)

getssym(ss::T) where {T<:AbstractString} = getssym(Symbol(ss))

function delete_sym(s::Symbol)
    delete!(CurrentContext.symtab,s)
    nothing
end

function delete_sym(s::Qsym)
    delete!(get_context_symtab(s),symname(s))
    nothing
end

function delete_sym(s::AbstractString)
    delete_sym(Symbol(s))
end

##################################################################
# Mxpr                                                           #
# All Symata expressions are represented by instances of Mxpr    #
##################################################################

# The lines commented out make sense to me.
# But, tests fail when they are used
#function =={T<:Mxpr}(ax::T, bx::T)
#function =={T<:Mxpr, V<:Mxpr}(ax::T, bx::V)

# `==` for elements of Symata expressions. This differs from `==` only for Python objects,
# for which `==` does not return a `Bool`. Methods for `Py` are in sympy.jl.
@inline _sjeq(a, b) = a == b

function ==(ax::Mxpr, bx::Mxpr)
    mhead(ax) != mhead(bx)  && return false
    a = margs(ax)
    b = margs(bx)
    (na,nb) = (length(a),length(b))
    na != nb && return false
    @inbounds for i in 1:na
        _sjeq(a[i], b[i]) || return false
    end
    true
end

# =={T<:Mxpr, V<:Mxpr}(ax::T, bx::V) = false

const Symbolic = Union{Mxpr,SJSym}

"""
    newargs()

return an empty container to hold the arguments in an `Mxpr`. This is
currently `Array{Any,1}`.
"""
@inline newargs() = Array{MxprArgType}(undef, 0)

"""
    newargs(n::Integer)

return a container with n elements to hold arguments for an `Mxpr`.
"""
@inline newargs(n::Integer) = Array{Any}(undef, n)

"""
    newargs(m::Mxpr)

return a container with `length(m)` elements to hold arguments for an `Mxpr`.
"""
@inline newargs(m::Mxpr) = newargs(length(m))

@inline newargs(a::Array) = newargs(length(a))


# is this just convenient ?
function tomxprargs(args...)
     nargs = MxprArgType[args...]
end

function tomxprargs(args::Array)
     nargs = MxprArgType[args...]
end

# The free-symbol set for a new `Mxpr`: the shared empty set.
@inline newsymsdict() = NOSYMS

"""
    mhead(mx::Mxpr)

return the `Head` of `mx`.
"""
mhead(mx::Mxpr) = mx.head

"""
   a = margs(mx::Mxpr)

return the arguments `mx`. The arguments `a` are of type `MxprArgType`,
which is an alias for `Array{Any,1}`.
Many methods for `Mxpr` simply call the same method on `a`. For instance the
iterator for `Mxpr` wraps the iterator for `Array{Any,1}`. Thus, iterating over
`mx` iterates over the arguments only, not the head.
"""
@inline margs(mx::Mxpr) = mx.args

# Everything that is not an Mxpr
mhead(x) = typeof(x)
# This allows, in some cases, Symata code to operate directly on a Dict.
# Eg, it works with Count.
# If we always access via iterators, then we don't need to 'collect' the values
# Probably not slower, either.
margs(d::Dict) = collect(values(d))

# The following makes sense for Mxpr{:GenHead}. It might be useful in this case. But, probably not.
# """
#     setmhead(mx::Mxpr,val)
# set the `Head` of `mx` to `val`. This function is not
# worth much because the head information is also stored in the type.
# """
# setmhead(mx::Mxpr,val) = (mx.head = val)

@inline setage(mx::Mxpr) = mx.age = increvalage()
@inline getage(mx::Mxpr) = mx.age
getfreesyms(mx::Mxpr) = mx.syms
setfreesyms(mx::Mxpr, syms::FreeSyms) = (mx.syms = syms)

# We need to think about copying in the following. Support both refs and copies ?

@inline function getindex(mx::Mxpr, r::UnitRange)
    if r.start == 0
        return mxpr(mhead(mx),margs(mx)[1:r.stop]...)
    else
        return margs(mx)[r]
    end
end

@inline function getindex(mx::Mxpr, r::StepRange)
    if r.start == 0
        return mxpr(mhead(mx),margs(mx)[0+r.step:r.step:r.stop]...)
    elseif r.stop == 0 && r.step < 0
        return mxpr(mx[r.start],margs(mx)[r.start-1:r.step:1]...,mhead(mx))
    else
        return margs(mx)[r]
    end
end


"""
     getpart(mx::Mxpr,ind1::Integer,ind2::Integer,...)

return part of expression `mx`. `ind1,...` indices into `mx`.
An index value `0` refers to the head of `mx` or a subexpression, that is the part returned by `mhead`.
Index values greater than `0` refer to elements.

Note that `0` only makes sense as the last index.

Negative indices are not supported here. That is, we assume they have already been converted to positive
"""
getpart(mx::Mxpr, ind::Integer) = (ind == 0 ? mhead(mx) : margs(mx)[ind])
getpart(mx::Mxpr, ind::Symbol) = symthrow(DomainError("Can't use a Symbol as index. ind=$ind"))
getpart(mx::Mxpr, ind1, ind2) = getpart(getpart(mx,ind1),ind2)
getpart(mx::Mxpr, ind1, ind2, inds...) = getpart(getpart(getpart(mx,ind1),ind2), inds...)


## This belongs more with SSJsym above, but Mxpr is not yet defined
@inline upvalues(m::Mxpr) = upvalues(mhead(m))
@inline downvalues(m::Mxpr) = downvalues(mhead(m))

# Allow any Head; Integer, anything.
@inline downvalues(x) = newdownvalues()

@inline has_downvalues(mx::Mxpr) = has_downvalues(mhead(mx))
function has_downvalues(s::SJSymbol)
    ss = getssym(s)
    return ! (isempty(ss.downvalues) && isempty(ss.ldownvalues))
end
@inline has_downvalues(x) = false

# Hash an expression. Metadata (fixed bit, timestamp, etc.) is not hashed, so two
# expressions that differ only in metadata have the same hash.
function Base.hash(mx::Mxpr, h::UInt64)
    hout = hash(mhead(mx), h)
    for a in margs(mx)
        hout = hash(a, hout)
    end
    hout
end

##### Create Mxpr

# Create a new Mxpr from list of args
## We create Mxpr in two different ways.
## One is to supply the array of args.
## Two is to supply arguments one by one on the command line
## All the code (Nov 2016) uses one function mxpr for both of these
## methods. We want to change this and use mxpra for case one
## and mxpr for case two.

"""
    mxpr(head, iargs...)

Create a Symata expression with head `head` and arguments `iargs`.
The arguments are copied.
"""
function mxpr(s::SJSym, iargs...)
    args = newargs(length(iargs))
    copyto!(args,iargs)
    return mxpr(s,args)
end

## MxprArgs is just an alias to array of Any
## we should call have different functions mxpr and mxpra for the two cases
## 1) we supply a list of args as arguments 2) we supply the entire array
# Create a new Mxpr from Array of args
@inline function mxpr(s::SJSym, args::MxprArgs)
    mx = Mxpr(s,args,false,false,newsymsdict(),0)
    setage(mx)
    mx
end

## Prefer this one. We may want to use an array of type Any as an mxpr argument.
## Not possible if we dispatch on type to distinguish from mxpr() above

"""
    mxpra(head, args::MxprArgs)

Create a Symata expression with head `head` and arguments `args`.
The arguments are not copied. The type `MxprArgs`
is currently an alias for `Array{Any,1}` and can be instantiated with the function
`newargs()`.
"""
@inline function mxpra(s::SJSym, args::MxprArgs)
    mx = Mxpr(s,args,false,false,newsymsdict(),0)
    setage(mx)
    return mx
end

function mxpra(s,args::MxprArgs)
    mx = Mxpr(s,args,false,false,newsymsdict(),0)
    setage(mx)
    return mx
end

"""
    mxprnewhead(mx::Mxpr, head)

Create a new expression with head `head` that shares the fields of `mx` (they are not copied).
"""
function mxprnewhead(mx::Mxpr, head)
    mx = Mxpr(head,mx.args,mx.fixed,mx.canon,mx.syms,mx.age)
    setage(mx)
    return mx
end

# New method May 2016. We do want to use Mxpr's as heads
# We disable this for now. A number of expressions are interpreted incorrectly this way.
# eg  s = [f,g]
#   s[1](x) , should give f(x). But it is instead caught by this method.
# I don't know how s[1](x) is handled, then !?
# function mxpr(mxhead::Mxpr,args...)
#     println("mxpr is  head method")
#     nargs = Any[args...]
#     mx = Mxpr{:Mxpr}(mxhead,nargs,false,false,newsymsdict(),0)
#     setage(mx)
#     mx
# end

# # New method May 2016
# function mxpr(mxhead::Mxpr,args::MxprArgs)
#     println("mxpr is  head method, with args mxhead is ", mxhead, ", args are ", args)
#     mx = Mxpr{:Mxpr}(mxhead,args,false,false,newsymsdict(),0)
#     setage(mx)
#     mx
# end

function mxpr(s, args::MxprArgs)
    mx = Mxpr(s,args,false,false,newsymsdict(),0)
    setage(mx)
    return mx
end

function mxpr(s, iargs...)
    len = length(iargs)
    args = newargs(len)
    copyto!(args,iargs)
    return mxpra(s,args)
end

"""
    mxprcf(s::SJSym, args::MxprArgs)

Like `mxpr` but set the `fixed` and `canon` bits to `true`. This
prevents evaluation and canonical ordering of the arguments. You
should ensure the the arguments in fact do not need to be evaluated
or sorted.
"""
function mxprcf(s::SJSym, iargs...)
    args = newargs(length(iargs))
    copyto!(args, iargs)
    return mxprcf(s, args)
end

function mxprcf(s::SJSym, args::MxprArgs)
    return Mxpr(s,args,true,true,newsymsdict(),0)
end

## TODO: prefer mxprcfa to mxcprcf if we are not copying args.
## TODO: when does clean bit matter ? Is fixed bit enough.
##  in mxpr_utils, tolistfixed, etc. only set fixed.
"""
    mxprcfa(s::SJSym, args::MxprArgs)

Like `mxpr` but set the canonical and fixed bits (like `mxprcf`), and
store `args` rather that a copy.
"""
function mxprcfa(s::SJSym, args::MxprArgs)
    return Mxpr(s,args,true,true,newsymsdict(),0)
end

function mxprcf(s, args::MxprArgs)
    mx = Mxpr(s,args,true,true,newsymsdict(),0)
    setage(mx)
    return mx
end

######  Manage lists of free symbols

# Sometimes protected symbols need to be merged, somewhere.
#is_sym_mergeable(s) = ! hasProtected(s)

is_sym_mergeable(s::Symbol) = true
# Don't put GenHead into a dict of symbols. Its not a symbol.
is_sym_mergeable(s) = false

# Copy list of free (bound to self) symbols in a to free symbols in mx.
function mergesyms(mx::Mxpr, a::Mxpr)
    h = mhead(a)
    (isempty(a.syms) && !is_sym_mergeable(h)) && return nothing
    mergesyms(ownsyms!(mx), a)
end

# Copy list of free (bound to self) symbols in a to a collection (Dict) of free symbols
function mergesyms(mxs::FreeSyms, a::Mxpr)
    for sym in a.syms
        addsym!(mxs, sym)
    end
    h = mhead(a)
    if is_sym_mergeable(h)
        addsym!(mxs, h)
    end
    nothing
end

# Add `s` to the set `v` unless it is already there. `v` must not be `NOSYMS`.
@inline function addsym!(v::FreeSyms, s::Symbol)
    for x in v
        x === s && return nothing
    end
    push!(v, s)
    nothing
end

# The free-symbol set of `mx`, after replacing the shared empty set with a new one.
@inline function ownsyms!(mx::Mxpr)
    mx.syms === NOSYMS && (mx.syms = FreeSyms())
    mx.syms
end

"""
    mergesyms(syms::FreeSyms, a::SJSym)

adds `a` to list of free symbols `syms`
"""
@inline mergesyms(syms::FreeSyms, a::SJSym) = addsym!(syms, a)

"""
    mergesyms(mx::Mxpr, a::SJSym)

adds `a` to list of free symbols in `mx`.
"""
@inline mergesyms(mx::Mxpr, a::SJSym) = addsym!(ownsyms!(mx), a)

"""
    mergesyms(x,y)

does nothing and returns `nothing` if `x` is neither a `Mxpr` nor a `FreeSyms`.
"""
@inline mergesyms(x,y) = nothing

# We also merge the head of mx. Maybe its better to
# do merging the head  in a separate function.

"""
    mergeargs(mx::Mxpr)

copies lists of free symbols in subexpressions of `mx` to
the list of free symbols of `mx`.

`mergeargs` descends only one level.
Also merge the head of `mx`.
"""
function mergeargs(mx::Mxpr)
    h = mhead(mx)
    if is_sym_mergeable(h)  mergesyms(mx,h)  end
    foreach(x -> mergesyms(mx,x), mx)
    return nothing
end

"""
    mergeargs(x)

returns `nothing` if `x` is not a `Mxpr`.
"""
@inline mergeargs(x) = nothing

## clear list of free symbols in mx.
"""
    clearsyms(mx::Mxpr)

removes all symbols from the list of free symbols in `mx`.
"""
clearsyms(mx::Mxpr) = (mx.syms = NOSYMS; nothing)

## TODO: we have no unit tests (or close to unit tests) for checkdirtysyms and related functions
"""
    checkdirtysyms(mx::Mxpr)

returns `true` if any free symbol in `mx` has a more recent timestamp than `mx`, and `false` otherwise.
"""
function checkdirtysyms(@nospecialize(mx::Mxpr))
    isempty(mx.syms) && return true   # assume re-eval is necessary if there are no syms
    mxage = mx.age
    for sym in mx.syms
        symage(sym) > mxage && return true
    end
    return false  # no symbols in mx have been set since mx age was updated
end

"""
    checkdirtysyms(x)

returns `false` if `x` is not a `Mxpr`.
"""
@inline checkdirtysyms(x) = false

# If mx has an empty list of free symbols, put :nothing in the list.
# Prevents calling mergeargs if the list is empty. Eg when args to mx are numbers.
function add_nothing_if_no_syms(mx::Mxpr)
    if isempty(mx.syms) mx.syms = FreeSyms([:nothing]) end
end
checkemptysyms(x) = nothing

listsyms(mx::Mxpr) = sort(mx.syms)
listsyms(x) = nothing

## Check, set, and unset fixed point status and canonicalized status of Mxpr

@inline is_canon(mx::Mxpr) = mx.canon
@inline is_fixed(mx::Mxpr) = mx.fixed
is_fixed(s::SJSym) = symval(s) == s  # unbound is a better word, maybe. Where is this used ?? see checkunbound in apprules.jl
@inline setcanon(mx::Mxpr) = (mx.canon = true; mx)

@inline unsetcanon(mx::Mxpr) = (mx.canon = false; mx)

"""
    setfixed(mx::Mxpr)

sets the fixed bit on `mx`.
"""
@inline setfixed(mx::Mxpr) = (mx.fixed = true; setage(mx); mx)

"""
    setfixed(x)

is the identity if `x` is not a `Mxpr`.
"""
@inline setfixed(x) = x

"""
    unsetfixed(mx::Mxpr)

unsets the fixed bit on `mx`.
"""
@inline unsetfixed(mx::Mxpr) = (mx.fixed = false ; mx)

"""
    unsetfixed(x)

is the identity if `x` is not a `Mxpr`.
"""
unsetfixed(x) = x

debug_is_fixed(mx) = is_fixed(mx) ? symprintln(mx, " *is* fixed") : symprintln(mx, " is *not* fixed")

"""
    deepsetfixed(mx::Mxpr)

returns a copy of `mx` with its fixed bit set, as well as the fixed bit on all `Mxpr` subexpressions.
"""
function deepsetfixed(mx::Mxpr)
    nargs = newargs(mx)
    @inbounds for i in 1:length(nargs)
        nargs[i] = deepsetfixed(mx[i])
    end
    return mxprcf(mhead(mx), nargs)
end

"""
    deepsetfixed(x)

is the identity if `x` is not a `Mxpr`.
"""
deepsetfixed(x) = x


function deepsetfixed_nocopy(mx::Mxpr)
    foreach(x -> setfixed(x), mx)
    setfixed(mx)
end
deepsetfixed_nocopy(x) = x

"""
    deepunsetfixed(mx::Mxpr)

return `mx` with the fixed bit unset and the fixed bit of all subexpressions unset.
"""
function deepunsetfixed(mx::Mxpr)
    nargs = newargs(mx)
    map!(deepunsetfixed,nargs,margs(mx))
    unsetfixed(mx)
end


"""
    deepunsetfixed(x)

is the identity if `x` is not a `Mxpr`.
"""
deepunsetfixed(x) = x

@inline is_canon(x) = false
@inline setcanon(x) = false
@inline unsetcanon(x) = false


function usersymbols()
    nargs = newargs()
    for k in keys(get_context_symtab(:Main))
        if ! haskey(get_context_symtab(:System),k)
            push!(nargs,string(k))
        end
    end
    return nargs
end

#### typealiases

# The aliases Orderless, BlankXXX, Rules, RulesT, Holds, FlatT, ListT, PowerT, TimesT, PlusT
# and RuleT stand for expressions with given heads. They are understood by @headdispatch
# (HD_ALIASES in headdispatch.jl) in method signatures, and are not types.

# Everything except Bool is what we want
# Maybe we actually need a separate Bool from julia
const SJReal = Union{AbstractFloat, Irrational, Rational{Integer},BigInt,Signed, Unsigned}

# used in sortorderless.jl
const ExpNoCanon = Union{SJSym,Number}

## For many Julia functions that take real or complex floating point args.
## Complex{AbstractFloat} does not do what we want. The inner type must be concrete
const FloatRC  = Union{AbstractFloat, Complex{AbstractFloat},Complex{Float64}}

### Iterator, etc.

for s in (:(Base.pop!), :(Base.popfirst!), :(Base.pushfirst!), :(Base.push!))
    @eval ($s)(mx::Mxpr,args...) = ($s)(margs(mx),args...)
end

Base.iterate(mx::Mxpr) = Base.iterate(margs(mx))
Base.iterate(mx::Mxpr, n::Int) = Base.iterate(margs(mx), n)

Base.copy(mx::Mxpr) = mxpra(mhead(mx),copy(margs(mx)))
Base.length(mx::Mxpr) = length(margs(mx))
getindex(mx::Mxpr, k::Integer) = margs(mx)[k]
getindex(mx::Mxpr, inds...) = getpart(mx,inds...)
Base.lastindex(mx::Mxpr) = lastindex(margs(mx))
# We try to make this fast: In the Symata language, mx[0] gets the head, but not here.
setindex!(mx::Mxpr, val, k::Integer) = (margs(mx)[k] = val)

## getindex(mx::Mxpr,ind) with single index does not check for index 0 for efficiency.
## Also the iterator over mx relies on this behavior.
## But, with more than one index, getindex checks for index of zero (heads)
## It is probably faster to use the
