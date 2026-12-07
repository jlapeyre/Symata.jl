## TODO consolidate low-level part code. I thought newer code was better. Now, it seems the older code is useful

posnegi(x::Mxpr,n::Integer) = n >= 0 ? n : length(x) + n + 1
## WARNING: The following method is not the same as the others, it won't work in the general case (not for sequence specs)
## we may need to do something about this.
## In posnegi(obj,n) in general, obj is the object a part of which we want to get
## In posnegi below nmax is not this object
posnegi(nmax::Integer,n::Integer) = n >= 0 ? n : nmax + n + 1
posnegi(x,n::Integer) = n
posnegi(x,a) = a

# This *is* used. Eg 1[0] --> Integer
# FIXME: throw Symata error, not Julia
@headdispatch function get_part_one_ind(x, ind::Integer)
    ind != 0 && throw(BoundsError("part specification $ind is longer than the depth of the object."))
    return head(x)
end

@headdispatch function get_part_one_ind(texpr::V,ind::Integer) where V<:Union{Mxpr,Array}
    ind = posnegi(texpr,ind)
    texpr = ind == 0 ? mhead(texpr) : texpr[ind]
    return texpr
end
@headdispatch get_part_one_ind(texpr::Dict,tind) = texpr[tind]  # Part 0 can't return "Dict" because it could be a key.
@headdispatch get_part_one_ind(texpr::Tuple,tind) = texpr[tind]
@headdispatch function get_part_one_ind(texpr::Mxpr,tind::Mxpr{:Span})
    spanargs = margs(tind)
    lsp = length(spanargs)
    if lsp == 2
        nargs = view(margs(texpr),spanargs[1]:spanargs[2]) # need function to do this translation
    elseif lsp == 3
        nargs = view(margs(texpr),spanargs[1]:spanargs[3]:spanargs[2])
    end
    texpr = mxpr(mhead(texpr),nargs...) # we need splice to copy Int Array to Any Array
    return texpr
end

### Part

# Get part of expression. Julia :ref is mapped to :Part
# a[i] parses to Part(a,i), and a[i][j] to Part(Part(a,i),j)
# a[i,j] parses to Part(a,i,j).

@mkapprule Part  """
    Part(expr,n) or expr[n]

returns the `n`th element of expression `expr`.

    Part(expr,n1,n2,...) or expr[n1,n2,...]

return the subexpression at index `[n1,n2,...]`.

The same can be achieved less efficiently with `expr[n1][n2]...`.

    expr[n] = val

set the `n`th part of `expr` to `val`. `n` and `val` are evaluated
normally. `expr` is evaluated once.

`n` less than zero counts backward from the end of the expression or subexpression.

`expr[n]` also returns the `n`th element of instances of several
Julia types such as `Array`, or the element with key `n` for `Dict`'s.

`Part` also indexes into some sympy objects, such as sympy Tuples.
"""

# Mma: Part::partw, "Part n of expr does not exist". Warn and leave unevaluated.
# A part specification for an expression: an integer, `All`, a list of integers, or a span.
ispartspec(i) = isa(i, Integer) || i === :All || is_Mxpr(i, :Span) ||
    (is_Mxpr(i, :List) && all(x -> isa(x, Integer), margs(i)))

@doap function Part(texpr, tinds...)
    if isa(texpr, Mxpr) && !all(ispartspec, tinds)
        @symwarn("Part: $(join(map(wrapout, tinds), ", ")) is not a valid part specification")
        return mx
    end
    try
        getpart2(texpr, tinds...)
    catch e
        e isa BoundsError || rethrow()
        @symwarn("Part: part $(join(map(wrapout, tinds), ", ")) of $(wrapout(texpr)) does not exist")
        mx
    end
end

getpart2(texpr, tinds...) = getpart_k(texpr, tinds, 1)

# `All`, a list of indices, or a span at index `k` selects several parts; the remaining
# indices apply to each of them.
function getpart_k(ex, inds, k)
    k > length(inds) && return ex
    ind = inds[k]
    if isa(ex, Mxpr)
        if ind === :All
            return mxpra(mhead(ex), mapmargs(a -> getpart_k(a, inds, k + 1), margs(ex)))
        elseif is_Mxpr(ind, :List)
            return mxpra(mhead(ex), Any[getpart_k(get_part_one_ind(ex, i), inds, k + 1) for i in margs(ind)])
        elseif is_Mxpr(ind, :Span) && k < length(inds)
            sub = get_part_one_ind(ex, ind)
            return mxpra(mhead(sub), mapmargs(a -> getpart_k(a, inds, k + 1), margs(sub)))
        end
    end
    getpart_k(get_part_one_ind(ex, ind), inds, k + 1)
end

### Span

@sjdoc Span """
    Span(a,b) or a:b

represents elements `a` through `b`.

    Span(a,b,c) or a:b:c

represents elements `a` through `b` in steps of `c`.

`expr[a:b]` returns elements a through `b` of expr, with the same head as `expr`.
"""

### Position

@mkapprule Position :nargs => 2:4 """
    Position(expr,x)

return a list of part specifications (indices) of positions in
`expr` at which `x` occurs.

    Position(expr, x, levelspec)

only the positions at levels in `levelspec`.

    Position(expr, x, levelspec, n)

only the first `n` positions.
"""

@doap Position(expr,subx) = tolistoflists(find_positions(expr,subx))

# Is the part of `expr` at position `p` (a vector of indices, 0 for a head) in `spec`?
function inlevelpos(spec, expr, p)
    needs_depth(spec) || return inlevel(spec, length(p), 0)
    x = expr
    for i in p
        x = i == 0 ? mhead(x) : x[i]
    end
    inlevel(spec, length(p), depth(x))
end
@doap function Position(expr, subx, inspec)
    spec = make_level_specification(expr, inspec)
    tolistoflists(filter(p -> inlevelpos(spec, expr, p), find_positions(expr, subx)))
end
@doap function Position(expr, subx, inspec, n::Integer)
    spec = make_level_specification(expr, inspec)
    ps = filter(p -> inlevelpos(spec, expr, p), find_positions(expr, subx))
    tolistoflists(ps[1:min(n, length(ps))])
end
@curry_second Position

"""
    find_positions(ex,subx)

return a list of part indices at which subexpression `subx` occurs in expression `ex`.
"""
function find_positions(ex,subx)
    posns = Array{Array{Int,1}}(undef, 0)
    lev = Array{Int}(undef, 100)
    clev::Int = 1
    lev[clev] = 0
    psubx = compile_pattern(subx)
    _find_positions(ex,psubx,lev,posns,clev)
    return posns
end

# TODO: split out literal pattern code: This routine will be the main routine for
# finding positions, including when we know that the pattern is literal.
# The literal pattern code is commented out below
function _find_positions(ex::Mxpr,psubx,lev,posns,clev)
    if clev > length(lev) push!(lev,0) end
    args = margs(ex)
    @inbounds for i in 1:length(args)
        lev[clev] = i
        _find_positions(args[i],psubx,lev,posns,clev+1)
    end
    if cmatch(mhead(ex),psubx)
#    if mhead(ex) == subx      # Use this for literal pattern
        lev[clev] = 0
        nlev = copy(lev)
        push!(posns,view(nlev,1:clev))
    end
    if cmatch(ex,psubx)
#    if ex == subx
        nlev = copy(lev)
        push!(posns,view(nlev,1:clev-1))
    end
end

function _find_positions(ex,psubx,lev,posns,clev)
    if cmatch(ex,psubx)
#    if ex == subx
        nlev = copy(lev)
        push!(posns,view(nlev,1:clev-1))
    end
end

#### setpart

## setpart2! does the same, but I think it  is better and simpler and doesnt seem to be broken

## getpart is used only here. it is defined in mxpr.jl. It is probably not fast
## maybe getpart2 above is faster and handles more cases.
"""
    setpart!(mx::Mxpr,val,inds...)

set the part of `mx` indexed by `inds` to `val`.

The last index equal to zero means the head of the subexpression specified by the previous indices.
Because most heads are effectively immutable, we must replace the final subexpression in this case.
"""
function setpart!(mx::Mxpr,val,inds...)
    if length(inds) == 0
#        return mxpr(val,margs(mx))
        return mxprnewhead(mx, val)
    elseif length(inds) == 1
        if inds[1] == 0  # replacing head
#            mx = mxpr(val,margs(mx)...)
            mx = mxprnewhead(mx,val)
            # Function application is very slow if this branch is taken.
            return mx
        else
            margs(mx)[inds[1]] = val
        end
    elseif inds[end] == 0
        ninds = inds[1:end-2]
        if length(ninds) == 0
            symerror("Not implemented getting no part of $mx")
        end
        ex = getpart(mx, ninds...)
        ex1 = margs(ex)[inds[end-1]]
#        margs(ex)[inds[end-1]] = mxpr(val, margs(ex1))
        margs(ex)[inds[end-1]] = mxprnewhead(ex1,val)
    else
        ex = getpart(mx, inds[1:end-1]...)
        margs(ex)[inds[end]] = val
    end
    mx
end

## This is older, but seems better.
## This checks for negative indices. If calling setpart!, this checking must be done before calling
## setpart! is intended for dev code where negative indices won't appear. But, it is probably not
## necessary to have setpart!
##
## Changing the head (part 0) makes a new expression (mxprnewhead), which must be stored in the
## expression one level up. This is why the previous level expression is stored in setpart2!
function setpart2!(mx::Mxpr, val, inds...)
    ex = mx
    exlast = ex
    ninds = length(inds)
    for j in 1:ninds-1
        exlast = ex
        ex = get_part_one_ind(ex,inds[j])
    end
    ind = posnegi(ex,inds[ninds])
    if ind == 0
        exlast[inds[ninds-1]] = mxprnewhead(ex,val)
    else
        ex[ind] = val
    end
    val
end

## either setpart! or setpart2! works here.
Base.setindex!(mx::Mxpr, val, inds...) = setpart2!(mx,val,inds...)

#### localize variable

"""
    maybe_localize_variable(var::Symbol,expr)

If `var` is unbound (that is, evaluates to itself), return `(var,expr)`.
If `var` is bound, return `(var1,expr1)`, where `var1` is a new symbol (from `gensym`)
and `expr1` is a copy of `expr` with `var` replaced everywhere by `var1`.
"""
function maybe_localize_variable(var,expr::Mxpr)
    isbound(var) || return (var,expr)
    localize_variable(var,expr)
end

"""
    localize_variable(var::Symbol,expr)

return `(var1,expr1)`, where `var1` is a new symbol (from `gensym`)
and `expr1` is a copy of `expr` with `var` replaced everywhere by `var1`.
"""
function localize_variable(var,expr::Mxpr)
    sym = get_localized_symbol(var)  # not really necessary that named contains var
    (sym, replace_symbol(expr, var, sym))
end

# A copy of `ex` with the symbol `var` replaced by `sym` everywhere, heads included
# (`y` in `Function(t, g(t, y))(x)` is in the head).
replace_symbol(ex, var, sym) = ex
replace_symbol(ex::Symbol, var, sym) = ex === var ? sym : ex
function replace_symbol(ex::Mxpr, var, sym)
    mxpra(replace_symbol(mhead(ex), var, sym), mapmargs(a -> replace_symbol(a, var, sym), margs(ex)))
end

# The same, for several symbols: `tab` maps each to its replacement. An evaluated (fixed)
# subexpression that contains none of the symbols is not copied: a copy would not be marked
# evaluated, so a large list passed to a function using `Module` was evaluated again each
# time the body used it. Unevaluated parts are copied, since evaluation may change them in place.
replace_symbols(ex, tab) = ex
replace_symbols(ex::Symbol, tab) = get(tab, ex, ex)
function replace_symbols(ex::Mxpr, tab)
    (is_fixed(ex) && ! occurs_any(ex, tab)) && return ex
    mxpra(replace_symbols(mhead(ex), tab), mapmargs(a -> replace_symbols(a, tab), margs(ex)))
end

occurs_any(x, tab) = false
occurs_any(x::Symbol, tab) = haskey(tab, x)
occurs_any(x::Mxpr, tab) = occurs_any(mhead(x), tab) || any(a -> occurs_any(a, tab), margs(x))

function localize_variable(var,expr::SJSym)
    sym = get_localized_symbol(var)
    var == expr && return (sym,sym)
    return (sym, expr)
end

localize_variable(var,expr) = (get_localized_symbol(var), expr)

function localize_variables(vars::Array,expr::Mxpr)
    syms = map(get_localized_symbol, vars)
    tab = Dict{Any,Any}(zip(vars, syms))
    (syms, replace_symbols(expr, tab))
end

function localize_variables(vars::Array,expr::SJSym)
    syms = map(get_localized_symbol, vars)
    for (sym,var) in zip(syms,vars)
        var == expr && return (syms,sym)
    end
    return (syms, expr)
end

localize_variables(vars::Array,expr) = (map(get_localized_symbol, vars), expr)

### Take

@sjdoc Take """
    Take(expr,n)

returns `expr` keeping only the first `n` arguments.

    Take(expr,-n)

returns `expr` dropping all but the last `n` arguments.

    Take(expr,[n])

returns `expr` keeping only the `n`th arguments.

    Take(expr,[m,n])

returns `expr` keeping only the `m`th through `n`th arguments.

    Take(expr,[m,n,s])

returns `expr` keeping only the `m`th through `n`th arguments, with step `s`.

    Take(expr,spec1,spec2,...)

apply `spec1` at level `1`, `spec2` at level `2`...
"""
@mkapprule Take
function badseqspec(f, rawspecs, specs)
    i = findfirst(isnothing, specs)
    i === nothing && return false
    @symwarn("$f: $(wrapout(rawspecs[i])) is not a valid sequence specification")
    return true
end

@doap function Take(x::Mxpr, rawspecs...)
    specs = map(sequencespec, rawspecs)
    badseqspec("Take", rawspecs, specs) && return mx
    try
        take(x, specs...)
    catch e
        e isa BoundsError || rethrow()
        @symwarn("Take: cannot take positions $(join(map(wrapout, rawspecs), ", ")) of an expression of length $(length(x))")
        mx
    end
end
take(x, onespec, specs...) = mxpr(mhead(x),mapmargs(t -> take(t,specs...), margs(take(x,onespec)))...)
take(x,spec::SequenceN)     = mxpr(mhead(x), margs(x)[spec.n>=0 ? (1:spec.n) : (length(x)+spec.n+1:end)]...)
take(x,spec::SequenceUpToN) = mxpr(mhead(x), margs(x)[1:min(spec.n,length(x))]...)
take(x,spec::SequenceNOnly) = mxpr(mhead(x), margs(x)[posnegi(x,spec.n)])
take(x,spec::SequenceMN)    = mxpr(mhead(x), margs(x)[posnegi(x,spec.m):posnegi(x,spec.n)]...)
take(x,spec::SequenceMNS)   = mxpr(mhead(x), margs(x)[posnegi(x,spec.m):spec.s:posnegi(x,spec.n)]...)
take(x,spec::SequenceNone)  = mxpr(mhead(x))
take(x,spec::SequenceAll)   = mxpr(mhead(x), margs(x)...)

### Delete

@mkapprule Delete :nargs => 2

@sjdoc Delete """
    Delete(expr, n)

delete the element at position `n` in `expr`.

    Delete(expr, [i, j, ...])

delete the part at position `[i, j, ...]`.

    Delete(expr, [[i1, j1, ...], [i2, j2, ...], ...])

delete the parts at several positions.
"""
@doap function Delete(ex::Mxpr, spec)
    if is_Mxpr(spec, :List) && isempty(spec)
        return ex
    elseif isa(spec, Integer)
        poss = [Int[spec]]
    elseif is_Mxpr(spec, :List) && all(x -> isa(x, Integer), margs(spec))
        poss = [collect(Int, margs(spec))]
    elseif is_Mxpr(spec, :List) && all(p -> is_Mxpr(p, :List) && all(x -> isa(x, Integer), margs(p)), margs(spec))
        poss = [collect(Int, margs(p)) for p in margs(spec)]
    else
        return mx
    end
    # Delete later positions first, so the earlier ones still point to the same parts.
    poss = [abspos(ex, p) for p in poss]
    any(p -> p === nothing, poss) && (@symwarn("Delete: part $(wrapout(spec)) of $(wrapout(ex)) does not exist"); return mx)
    for p in sort(unique(poss), rev = true)
        ex = deletepart(ex, p)
    end
    ex
end

# Position `p` with negative indices made positive, or `nothing` if a part does not exist.
function abspos(ex, p)
    q = Int[]
    for i in p
        (isa(ex, Mxpr) && i != 0 && abs(i) <= length(ex)) || return nothing
        j = i > 0 ? i : length(ex) + i + 1
        push!(q, j)
        ex = ex[j]
    end
    isempty(q) ? nothing : q
end

function deletepart(ex::Mxpr, p)
    args = copy(margs(ex))
    if length(p) == 1
        deleteat!(args, p[1])
    else
        args[p[1]] = deletepart(args[p[1]], p[2:end])
    end
    mxpra(mhead(ex), args)
end

### Drop

# With a little work, we could raise an error if the user tries to drop more elements
# than exists. In fact, the behavior is as if we always use UpTo.
@sjdoc Drop """
    Drop(expr,n)
    Drop(expr,-n)
    Drop(expr,[m,n])

!!! note
    `Drop(expr,UpTo(n))` is not necessary because `Drop(expr,n)` already gives the
    desired behavior.
"""

@mkapprule Drop
@doap function Drop(x::Mxpr, rawspecs...)
    specs = map(sequencespec, rawspecs)
    badseqspec("Drop", rawspecs, specs) && return mx
    drop(x, specs...)
end
drop(x, onespec, specs...) = mxpr(mhead(x),map(t -> drop(t,specs...), margs(drop(x,onespec)))...)
drop(x,spec::SequenceN) = mxpr(mhead(x), margs(x)[spec.n>0 ? (((spec.n)+1):end) : (1:length(x)+spec.n)]...)
drop(x,spec::SequenceUpToN) = drop(x,SequenceN(spec.n))

function drop(x,spec::SequenceNOnly)
    n = posnegi(x,spec.n)
    ma = margs(x)
    mxpr(mhead(x), ma[1:n-1]..., ma[n+1:end]...)
end

function drop(x,spec::SequenceMN)
    m = posnegi(x,spec.m)
    n = posnegi(x,spec.n)
    ma = margs(x)
    mxpr(mhead(x), ma[1:m-1]..., ma[n+1:end]...)
end


### Extract

@sjdoc Extract """
    Extract(expr, list)

returns the subexpression specified by `list`.


    Extract(expr, [list1, list2, ...])

returns a list of subexpressions.

    Extract(expr, [list1, list2, ...], h)

wraps each subexpression with head `h`.

    Extract(list)

operator form of `Extract`.

`list` is a part specification as returned by `Part`.
"""
@mkapprule Extract

@doap function Extract(expr, p::ListT)
    isa(p[1],Integer) && return expr[margs(p)...]
    ! is_Mxpr(p[1], :List) && symerror("Extract: Bad part specification ", p)
    nargs = newargs(length(p))
    for i in 1:length(p)
        nargs[i] = expr[margs(p[i])...]
    end
    return MList(nargs)
end

@doap function Extract(expr, p::ListT, h)
    isa(p[1],Integer) && return mxpr(h,expr[margs(p)...])
    ! is_Mxpr(p[1], :List) && symerror("Extract: Bad part specification ", p)
    nargs = newargs(length(p))
    for i in 1:length(p)
        nargs[i] = mxpr(h,expr[margs(p[i])...])
    end
    return MList(nargs)
end

# A single integer is the position at level 1, as in `Part`.
@doap Extract(expr::Mxpr, n::Integer) = doeval(mxpr(:Part, expr, n))
@doap Extract(expr::Mxpr, n::Integer, h) = mxpr(h, doeval(mxpr(:Part, expr, n)))

@curry_last Extract

### Replace

@sjdoc Replace """
    Replace(expr,rule)

replace parts in expr according to `rule`.

    Replace(expr,rule,n)

replace at levels less than or equal to `n`.

    Replace(expr,rule,[n])

replace at level `n` only.
"""

@sjseealso_group(Replace,ReplaceAll)
@sjexamp(Replace,
         ("Clear(a,b,c)",""),
         ("Replace( Cos(a+b)^2 + Sin(a+c)^2, Cos(x_)^2 + Sin(x_)^2 => 1)",
          "Cos(a + b)^2 + Sin(a + c)^2", "This expression does not match the pattern."),
         ("Replace( Cos(a+b)^2 + Sin(a+b)^2, Cos(x_)^2 + Sin(x_)^2 => 1)",
          "1", "This expression does match the pattern."))

@mkapprule Replace

# function apprules(mx::Mxpr{:Replace})
#     doreplace(mx,margs(mx)...)
# end

# function doreplace(mx,expr,r::Rules)
#     (success, result) = replace(expr,r)
#     result
# end

@doap function Replace(expr,r::Rules)
    (success, result) = replace(expr,r)
    result
end

@doap function Replace(expr,r::Rules,inlevelspec)
    levelspec = make_level_specification(expr,inlevelspec)
    (success, result) = replace(levelspec,expr,r)
    result
end

# A list of rules: the first that matches applies
@doap function Replace(expr, rs::Mxpr{:List})
    all(x -> is_Mxpr(x, :Rule) || is_Mxpr(x, :RuleDelayed), margs(rs)) || return mx
    for r in margs(rs)
        res = match_and_replace(expr, compile_rule(r))
        res !== NOMATCH && return res
    end
    expr
end

@doap function Replace(expr, rs::Mxpr{:List}, inlevelspec)
    all(x -> is_Mxpr(x, :Rule) || is_Mxpr(x, :RuleDelayed), margs(rs)) || return mx
    spec = make_level_specification(expr, inlevelspec)
    deepunsetfixed!(replace_levels(expr, map(compile_rule, margs(rs)), spec, 0))
end

@curry_second Replace

#### ReplaceAll

@sjdoc ReplaceAll """
    ReplaceAll(expr,rule)

replace parts at all levels in expr according to `rule`. This includes
the `Head` of `expr`, and the entire `expr`.

    ReplaceAll(expr,List(rule1,rule2,...))

replace parts at all levels according to the
list of rules. If given explicitly, the rules should be given as `List(...)` rather than
`[...]` because of a parsing error.

    op = ReplaceAll(rule)

Define function `op(expr)` that returns `ReplaceAll(expr,rule)`.

A rule whose left-hand side has a `Flat` head, such as `Plus`, also applies to part of the
arguments: `ReplaceAll(a + b + c, a + b => x)` gives `c + x`. If the head is not also `Orderless`,
the part must be a contiguous run. As in Mathematica, this is tried only if the whole expression
does not match; it applies to down values too, but not to `Replace`, `MatchQ` or `Cases`. When
several subsets of the arguments of an `Orderless` head match, the one chosen may differ from
Mathematica's.
"""

@mkapprule ReplaceAll

@doap ReplaceAll(expr,r::Rules) =replaceall(expr,r)

@doap function ReplaceAll(expr,rs::Mxpr{:List})
    if listoflistsq(rs)
        maplist( r ->  _doreplaceall(mx,expr,r), rs)
    else
        _doreplaceall(mx,expr,rs::Mxpr)
    end
end

function _doreplaceall(mx,expr,rs::Mxpr)
    rsa = Array{Any}(undef, 0)
    for i in 1:length(rs)
        if is_Mxpr(rs[i], (:Rule, :RuleDelayed))
            push!(rsa, rs[i])
        else
            @symwarn("ReplaceAll expected Rule  got ", rs[i])
            nothing  # do something better here, like return mx
        end
    end
    replaceall(expr,rsa)
end

@sjexamp( ReplaceAll,
         ("ClearAll(zz,b,c)",""),
         ("zz = 10 * b^2 * (c+d)","zz = 10 * b^2 * (c+d)"),
         ("ReplaceAll(zz, List(c => 3,d => 2) )", "50*b^2"))

@curry_second ReplaceAll

### ReplaceRepeated

@mkapprule ReplaceRepeated :options => Dict( :MaxIterations => 65536 )

@sjdoc ReplaceRepeated """
    ReplaceRepeated(expr,rules)

perform `ReplaceAll(expr,rules)` repeatedly until `expr` no longer changes.
"""

@doap ReplaceRepeated(expr,r::Rules; kws...) = replacerepeated(expr,r; kws...)

## FIXME: use get to get keywords
#function do_ReplaceRepeated(mx::Mxpr,expr,rs::Mxpr{:List}; kws...)
@doap function ReplaceRepeated(expr,rs::Mxpr{:List}; kws...)
    rsa = Array{Any}(undef, 0)
    for r in rs
        if is_Mxpr(r, (:Rule, :RuleDelayed))
            push!(rsa, r)
        else
            @symwarn("ReplaceRepeated expected Rule, got ", r)
            nothing  # do something better here, like return mx
        end
    end
    replacerepeated(expr,rsa; kws...)
end

@doap ReplaceRepeated(a,b; kws...) = mx

### MatchQ

@sjdoc MatchQ """
    MatchQ(expr,pattern)

return `True` if `expr` matches `pattern`.

    op = MatchQ(pattern)

Define a function `op(expr)` that returns `MatchQ(expr,pattern)`.
For example, `myintq = MatchQ(_Integer)`.
"""
@mkapprule MatchQ
@doap MatchQ(expr,pat) = matchq(expr,pat)
@curry_last MatchQ

@sjexamp( MatchQ,
         ("MatchQ( 1, _Integer)", "true"),
         ("ClearAll(gg,xx,b)",""),
         ("MatchQ( gg(xx) , _gg)", "true"),
         ("MatchQ( b^2, _^2)","true"))
