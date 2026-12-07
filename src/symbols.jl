# NB. attributes for builtin symbols are mostly set in protected_symbols.jl

# Check if we are trying to add to a symbol bound to itself. If
# so, we warn and return the unevaluated expression. This avoids
# an infinite evaluation loop. This is what Mma does.
macro checkunbound(mx,x,sv)
    esc( quote
           $sv = symval($x)   # could replace with isbound($x)
           if $sv == $x
             @warn("The symbol " * string($x) * " does not have a value, so it's value cannot be changed")
             setfixed($mx)
             return $mx
          end
    end)
end

# The symbol that a definition with head `h` is stored with: the innermost head.
rule_symbol(h) = isa(h, Mxpr) ? rule_symbol(mhead(h)) : h

protectstr(s) = "Symbol '" * string(s) * "' is protected. Did you mean `==` ?"

function checkprotect(s::Qsym)
    get_attribute(s,:Protected) &&
    symerror(protectstr(s))
end

function checkprotect(s::SJSym)
    isProtected(s) && symerror(protectstr(symname(s)))
end

checkprotect(mx::Mxpr) = checkprotect(mhead(mx))

function warncheckprotect(s::SJSym)
    if isProtected(s)
        @symwarn(protectstr(symname(s)))
        return false
    else
        return true
    end
end
warncheckprotect(mx::Mxpr) = warncheckprotect(mhead(mx))

### Options, SetOptions, OptionQ

@mkapprule Options :nargs => 1 """
    Options(f)

the list of default options of `f`, set with `Options(f) = [opt1 => val1, ...]` and changed
with `SetOptions`. `[]` if none were set.
"""
@doap Options(f::SJSym) = MList()

@mkapprule SetOptions """
    SetOptions(f, opt => val, ...)

change the default values of options of `f` that are in `Options(f)`, and return the new list.
Gives a warning and is left unevaluated if `opt` is not a known option of `f`.
"""
@doap function SetOptions(f::SJSym, rules...)
    cur = doeval(mxpr(:Options, f))
    opts = is_Mxpr(cur, :List) ? copy(margs(cur)) : newargs()
    for r in flattenoptions(rules)
        isrule(r) || (@symwarn("SetOptions: $(wrapout(r)) is not a rule"); return mx)
        i = findfirst(o -> isrule(o) && sameq(o[1], r[1]), opts)
        if i === nothing
            @symwarn("SetOptions: $(wrapout(r[1])) is not a known option for $f")
            return mx
        end
        opts[i] = r
    end
    newopts = MListA(opts)
    doeval(mxpr(:Set, mxpr(:Options, f), newopts))
    newopts
end

isrule(x) = (is_Mxpr(x, :Rule) || is_Mxpr(x, :RuleDelayed)) && length(x) == 2
flattenoptions(rules) = foldl((acc, r) -> is_Mxpr(r, :List) ? append!(acc, flattenoptions(margs(r))) : push!(acc, r), rules; init = Any[])

@mkapprule OptionQ :nargs => 1 """
    OptionQ(e)

`True` if `e` is a rule (`=>` or `:>`) or a possibly nested list of rules.
"""
@doap OptionQ(e) = all(isrule, flattenoptions((e,)))

### Attributes

@mkapprule Attributes :nargs => 1  """
    Attributes(s)

returns attributes associated with symbol `s`. Builtin symbols have
the attribute `Protected`, and may have others, including `HoldFirst`, `SequenceHold`,
`HoldRest`, `HoldAll`, `ReadProtected`, `Constant`, `Locked`, `Flat`, `Listable`,
`NumericFunction`, `OneIdentity`.
"""

@doap Attributes(s::SymString) = get_attributesList(Symbol(s))

get_attributesList(sj::SJSymbol) = tolistfixed(get_attributes(sj))

### SetAttributes

@mkapprule SetAttributes :nargs => 2  """
    SetAttributes(sym,attr)

add `attr` to the list of attributes for `sym`.

    SetAttributes(list,attr)

add `attr` to the list of attributes for each symbol in `list`.

    SetAttributes(sym,list)

add each attribute in `list`  to the list of attributes for `sym`.
"""

function check_set_attributes(sym::SJSymbol, attr::SJSym)
    checkprotect(sym)
    set_attribute(sym,attr)
    getssym(sym).age = increvalage()   # expressions containing `sym` must be evaluated again
    Null
end

set_attributes(sym::SJSymbol, attr::SJSym) = check_set_attributes(sym,attr)

function set_attributes(sym::SJSymbol, attrs::T) where T<:Array
    foreach(a -> check_set_attributes(sym,a), attrs)
end

function set_attributes(syms::T, attr::SJSym) where T<:Array
    foreach(sym -> check_set_attributes(sym,attr), syms)
end

@doap SetAttributes(sym::SJSymbol, attr::SJSym) = set_attributes(sym,attr)
@doap SetAttributes(syms::Mxpr{:List}, attr::SJSym) = set_attributes(margs(syms),attr)
@doap SetAttributes(sym::SJSymbol, attrs::Mxpr{:List}) = set_attributes(sym,margs(attrs))
@doap SetAttributes(syms::Mxpr{:List}, attrs::Mxpr{:List}) = (foreach(s -> set_attributes(s, margs(attrs)), margs(syms)); Null)

### ClearAttributes

@sjdoc ClearAttributes """
    ClearAttributes(sym,attr)

removes `attr` from the list of attributes of symbol `sym`. `sym` and `attr` may also be lists.
"""
@mkapprule ClearAttributes :nargs => 2

@doap function ClearAttributes(sym, attr)
    syms = is_Mxpr(sym, :List) ? margs(sym) : (sym,)
    attrs = is_Mxpr(attr, :List) ? margs(attr) : (attr,)
    for s in syms, a in attrs
        unset_attribute(s, a)
        getssym(s).age = increvalage()
    end
    Null
end

### Unprotect

###  Wolfram does this: Protect[a,b,c,....] returns a list of symbol names (strings) of those symbols which were not
###  protected before, but now are. Non-symbols are silently ignored. Symbols which were already protected are
###  silently ignored.

@sjdoc Unprotect """
    Unprotect(z1,z2,...)

removes the `Protected` attribute from the symbols `z1, z2, ...`.
"""

@builtin function apprules(mx::Mxpr{:Unprotect})
    nargs = newargs()
    for i in 1:length(mx)
        ret = do_unprotect(mx,mx[i])
        if ret != false
            push!(nargs, ret)
        end
    end
    mxprcf(:List, nargs)
end

function do_unprotect(mx,a::SJSym)
    if isProtected(a)
        unprotect(a)
        return string(a)
    end
    return false
end

do_unprotect(mx,a) = false

### Protect

@sjdoc Protect """
    Protect(z1,z2,...)

add the `Protected` attribute to the lists of attributes for the symbols `z1, z2, ...`.
"""

# FIXME: Following broke after updating to v0.6.0-rc2 from an older v0.6.0
#@mkapprule Protect :nargs => 1:Inf  :nodefault => true
@mkapprule Protect :nodefault => true

@doap function Protect(args...)
    nargs = newargs()
    for x in args
        ret = do_protect(x)
        if ret != false
            push!(nargs, ret)
        end
    end
    mxprcf(:List, nargs)
end

function do_protect(a::SJSym)
    isProtected(a) && return false
    protect(a)
    string(a)
end

### Set and SetDelayed

@sjdoc Set """
    Set(a,b), a = b

Sets the value of `a` to `b`. `b` is evaluated only once, when `a=b` is evaluated.

    obj[i,j,...] = val

set a part of `obj` to `val`. `obj` can be a Symata expression
or a Julia object, such as an `Array` or `Dict`.
"""

@sjseealso_group(Set, SetDelayed, UpSet, DownValues, UpValues, OwnValues)
@sjexamp( Set,
         ("Clear(a,b,c)",""),
         ("b = a", "a"),
         ("a = 1", "1"),
         ("c = a", "1"),
         ("a = 2", "2"),
         ("b", "2"),
         ("c", "1"))

@sjdoc SetDelayed """
    SetDelayed(a,b), a := b

Whenever `a` is evaluated, `b` is evaluated and the result is assigned to `a`.

Note that `a` is not set to the value of `b` at the time `a := b` is evaluated, but
rather to the current value of `b` every time `a` is evaluated.
"""

# Set SJSym value.
# Set has HoldFirst, SetDelayed has HoldAll.

@mkapprule Set nargs => 1:Inf

# This is what Mma does.
# When is this used ?
@headdispatch function do_Set(mx::Mxpr, lhs::SJSym)
    checkprotect(lhs)
    rhs = mxprcf(:Sequence)
    setsymval(lhs, rhs)
    setdefinition(lhs, mx) # This is correct. Definition includes `Set`.
    rhs
end

# Mma: Set::setraw, "Cannot assign to raw object". Returns the rhs.
@doap function Set(lhs::Union{Number,String}, rhs)
    @symwarn("Set: cannot assign to raw object $(wrapout(lhs))")
    rhs
end

## Destructured. *Can* do [x,y] = [y,x]
@doap function Set(lhs::Mxpr{:List},rhs::Mxpr{:List})
    length(lhs) != length(rhs) && return mx
    for i in 1:length(lhs)
        doeval(mxpr(:Set,lhs[i],rhs[i]))
    end
    rhs
end

@mkapprule SetDelayed nargs => 1:Inf  nodefault => true

@doap SetDelayed(lhs,rhs) = setdelayed(mx,lhs,rhs)

@doap SetDelayed(lhs, rhs...) = mxpr(:SetDelayed, lhs, mxpr(:Sequence,rhs...))

@doap SetDelayed() = mx

# getsym(symname(lhs)) is because a copy of symbol is being made somewhere
# so we look up the original in the table
# SetDelayed is not correct. rhs is also evaluated because
# lhs is evaluated twice in order to find fixed point.
# we have treat this specially somehow, not ordinary evaluation.
#
# Note added (Apr 2016): This is working AFAICT
# For evaluation, we can use setsymval for both set and setdelayed
# The only difference is whether we return the rhs.
# But, to save the definitions to a file, we need to record whether we had set or setdelayed,
# so we use setdelayedval
@headdispatch function setdelayed(mx::Mxpr{:SetDelayed},lhs::SJSymbol, rhs)
    checkprotect(lhs)
    setsymval(lhs,rhs)   # Using this works just as well. But, for printing, we don't whether Set or SetDelayed
    setdefinition(lhs, mx)
    add_completion_symbols(string(lhs))
    Null
end

#function do_Set(mx::Mxpr, lhs::SJSymbol, rhs)
@doap function Set(lhs::SJSymbol, rhs)
    warncheckprotect(lhs) || return rhs
    setsymval(lhs,rhs)
    setdefinition(lhs, mx)
    add_completion_symbols(string(lhs))
    rhs
end

# Create DownValue. "function" definition
# eg f(x_) := x  defines a DownValue for the SJSym f
@headdispatch function setdelayed(mx,lhs::Mxpr, rhs)
    checkprotect(lhs)
    rule = mxpr(:RuleDelayed,mxpr(:HoldPattern,lhs),rhs)
    h = rule_symbol(mhead(lhs))   # f(a)(b) := ... is stored with f (Mma's SubValues)
    set_downvalue(mx,h,rule) # push DownValue
    if isa(h,Symbol) add_completion_symbols(string(h)) end
    rule
    Null
end

@headdispatch function do_Set(mx::Mxpr,lhs::Mxpr{:Part}, rhs::Mxpr{:Module})
    symerror("$mx is not implemented")
end

# Mma is not clear but seems to evaluate the first arg to the lhs (the expression
# whose part we want) exactly once. We should document what we do.
# We check is_Number several times, because we may have a Dict.
# Mma: Set::partw, "Part n of expr does not exist". Warn and assign nothing.
@doap function Set(lhs::Mxpr{:Part}, rhs)
    try
        setpart_lhs(mx, lhs, rhs)
    catch e
        e isa BoundsError || rethrow()
        @symwarn("Set: part $(join(map(wrapout, margs(lhs)[2:end]), ", ")) of $(wrapout(lhs[1])) does not exist")
        doeval(rhs)
    end
end

function setpart_lhs(mx, lhs, rhs)
    ex0 = meval(expr(lhs))  # evaluate once, eg, to get expr from symbol.
    tinds = indices(lhs)
    if is_Mxpr(tinds[1], :Sequence) ## is this the correct place to unwrap the Sequence ?
        tinds[1] = margs(tinds[1])
    end
    inds = map(doeval,tinds)
    val = doeval(rhs)
    is_unwinding() && return mx   # a Throw in an index or the rhs: store nothing
    if any(i -> i === :All || is_Mxpr(i, :List), inds)
        setparts!(ex0, inds, 1, val)
        unsetfixed(ex0)
        return val
    end
    ex = ex0
    exlast = ex0
    for j in 1:length(inds)-1
        exlast = ex
        ex = get_part_one_ind(ex,inds[j])
    end
    ind = inds[end] # doeval(tinds[end])
    ind = posnegi(ex,ind)
    if isa(ind,Number) && ind == 0
        if length(inds) == 1
            newexpr = mxprnewhead(ex,val)
            setsymval(lhs[1], newexpr)
            ex0 = newexpr
        else
            exlast[tinds[length(inds)-1]] = mxprnewhead(ex,val)
        end
    else
        ex[ind] = val
    end
    unsetfixed(ex0)
    val
end


# Assign `val` to the parts of `ex` at `inds[k:end]`, where an index may be `All` or a list
# of indices. If `val` is a list with one element for each selected part, the elements are
# assigned in turn; otherwise each part gets `val`. As in Mma: `m[All, 2] = [a, b, c]`.
function setparts!(ex, inds, k, val)
    isa(ex, Mxpr) || symerror("Part assignment: $(wrapout(ex)) has no parts")
    ind = inds[k]
    multi = ind === :All || is_Mxpr(ind, :List)
    positions = ind === :All ? (1:length(ex)) : multi ? margs(ind) : (ind,)
    vals = (multi && is_Mxpr(val, :List) && length(val) == length(positions)) ? margs(val) : nothing
    for (n, p) in enumerate(positions)
        v = vals === nothing ? val : vals[n]
        if k == length(inds)
            ex[posnegi(ex, p)] = v
        else
            setparts!(get_part_one_ind(ex, p), inds, k + 1, v)
        end
    end
    unsetfixed(ex)
end

### Increment

@sjdoc Increment """
    Increment(n)

increments the value of `n` by `1` and returns the old value.
"""

@mkapprule Increment :nargs => 1

@doap function Increment(x::SJSym)
    @checkunbound(mx,x,xval)
    do_increment1(mx,x,xval)
end

function do_increment1(mx,x,xval::T) where T<:Number
    setsymval(x,mplus(xval,1))  # maybe + is ok here.
    return xval
end

function do_increment1(mx,x,val)
    setsymval(x,doeval(mxpr(:Plus,val,1)))
    return val
end

### Decrement

@sjdoc Decrement """
    Decrement(n)

decrements the value of `n` by `1` and returns the old value.
"""

@mkapprule Decrement :nargs => 1

#function do_Decrement(mx, x::SJSym)
@doap function Decrement(x::SJSym)
    @checkunbound(mx,x,xval)
    do_decrement1(mx,x,xval)
end

function do_decrement1(mx,x,xval::Number)
    setsymval(x,mplus(xval,-1))  # maybe + is ok here.
    return xval
end

function do_decrement1(mx,x,val)
    setsymval(x,doeval(mxpr(:Plus,val,-1)))
    return val
end

### TimesBy

@sjdoc TimesBy """
    TimesBy(a,b), or a *= b

set `a` to `a * b` and returns the new value. This is currently
faster than `a = a * b` for numbers.
"""

@mkapprule TimesBy :nargs => 2

function do_TimesBy(mx::Mxpr, x::SJSym,val)
    @checkunbound(mx,x,xval)
    do_TimesBy1(mx,x,xval,val)
end

function do_TimesBy1(mx,x,xval::T, val::V) where {T<:Number,V<:Number}
    r = mmul(xval,val)
    setsymval(x,r)
    return r
end
function do_TimesBy1(mx,x,xval,val)
    setsymval(x,doeval(mxpr(:Set,x, mxpr(:Times,xval,val))))
    return symval(x)
end


# Increment(c[2]), c[2] += 1, etc.: the lhs is a part (or another expression that Set accepts)
@doap Increment(x::Mxpr) = (old = doeval(x); doeval(mxpr(:Set, x, mxpr(:Plus, old, 1))); old)
@doap Decrement(x::Mxpr) = (old = doeval(x); doeval(mxpr(:Set, x, mxpr(:Plus, old, -1))); old)
do_TimesBy(mx::Mxpr, x::Mxpr, val) = assignop(x, :Times, val)
do_AddTo(mx::Mxpr, x::Mxpr, val) = assignop(x, :Plus, val)
assignop(lhs, h, val) = doeval(mxpr(:Set, lhs, doeval(mxpr(h, doeval(lhs), val))))

#### AddTo

@sjdoc AddTo """
    AddTo(a,b), or a += b,

sets `a` to `a + b` and returns the new value. This is currently
faster than `a = a + b` for numbers.
"""

@mkapprule AddTo :nargs => 2

function do_AddTo(mx::Mxpr,x::SJSym,val)
    @checkunbound(mx,x,xval)
    do_AddTo1(mx,x,xval,val)
end

function do_AddTo1(mx,x,xval::T, val::V) where {T<:Number,V<:Number}
    r = mplus(xval,val)
    setsymval(x,r)
    return r
end
function do_AddTo1(mx,x,xval,val)
    setsymval(x,doeval(mxpr(:Set,x, mxpr(:Plus,xval,val))))
    return symval(x)
end


#### Dump and DumpHold

@sjdoc Dump """
    Dump(expr)

print an internal representation of `expr`.

`Dump` is similar to Julia `dump`.
"""

@sjdoc DumpHold """
    DumpHold(expr)

print an internal representation of `expr`.

`DumpHold` is similar to Julia `dump`. In contrast to `Dump`, `expr` is not evaluated before its internal
representation is printed.
"""

@sjseealso_group(Dump,DumpHold)

# DumpHold does not evaluate args before dumping
_dump(mx) = for a in margs(mx) is_SJSym(a) ? dump(getssym(a)) : dump(a) end
@builtin apprules(mx::Mxpr{:Dump}) = _dump(mx)
@builtin apprules(mx::Mxpr{:DumpHold}) = _dump(mx)

## TODO: completely redesign this
### Contexts

@mkapprule Contexts  :nargs => 0:1

@sjdoc Contexts """
    Contexts()

return a `List` of all contexts.
"""

@doap Contexts() = tolist(getcontexts())
#     mxpr(:List, getcontexts()...)
# end


@mkapprule ContextSymbols  :nargs => 1

@sjdoc ContextSymbols """
    ContextSymbols(context)

return a `List` of all symbols in `context`.
"""

@doap ContextSymbols(s) = tolist(getsymbolsincontext(s))
#     mxpr(:List, getsymbolsincontext(s)...)
# end

### UpSet

@sjdoc UpSet """
    UpSet(a(g(x_)),b),  a(g(x_)) ^= b

associate the transformation rule with `g`.
"""

@mkapprule UpSet nargs => 1:Inf
@doap UpSet(lhs,rhs) = upset(mx,lhs,rhs)

## Note, mx is needed here because the entire expression is recorded for the definition of lhs
function upset(mx,lhs::Mxpr, rhs)
    _upset(mx,lhs,rhs)
    return rhs
end

@headdispatch function _upset_one(mx,m::SJSym,rule)
    warncheckprotect(m)
    set_upvalue(mx, m,rule)
end

@headdispatch _upset_one(mx,m::Mxpr,rule) = _upset_one(mx,mhead(m),rule)

# A pattern argument: attach the rule to `g` in `x_g`, and to nothing for `x_`, as Mma does.
@headdispatch _upset_one(mx,m::Union{Mxpr{:Pattern},Mxpr{:PatternTest},Mxpr{:Condition},Mxpr{:HoldPattern}},rule) =
    length(m) > 0 ? _upset_one(mx, m[length(m) == 2 && is_Mxpr(m, :Pattern) ? 2 : 1], rule) : nothing
@headdispatch _upset_one(mx,m::Union{Mxpr{:Blank},Mxpr{:BlankSequence},Mxpr{:BlankNullSequence}},rule) =
    length(m) == 1 ? _upset_one(mx, m[1], rule) : nothing
@headdispatch _upset_one(mx,m::Union{Mxpr{:Alternatives},Mxpr{:Optional},Mxpr{:Repeated},Mxpr{:Except}},rule) = nothing

@headdispatch _upset_one(args...) = nothing

function _upset(mx,lhs::Mxpr, rhs)
    rule = mxpr(:RuleDelayed,mxpr(:HoldPattern,lhs),rhs)
    foreach( m -> _upset_one(mx,m,rule), lhs)
end

@mkapprule UpSetDelayed nargs => 1:Inf
@doap UpSetDelayed(lhs,rhs) = upsetdelayed(mx,lhs,rhs)

## I think the only difference with UpSet again, is we don't return the rhs
function upsetdelayed(mx,lhs::Mxpr, rhs)
    _upset(mx,lhs,rhs)
    return Null
end

# unsetfixed allows f(3) to return 9, rather than 3^2 with f(x_) = x^2
# Not sure if this is the correct solution
# As in Mma, assigning to a protected head warns and returns the rhs.
@headdispatch function do_Set(mx::Mxpr, lhs::Mxpr, rhs)
    # Set(Unevaluated(f(a)), v) assigns to f(a), as in Mma
    mhead(lhs) === :Unevaluated && length(lhs) == 1 && return doeval(mxpr(:Set, lhs[1], rhs))
    # Attributes(f) = [a, b] replaces the attributes of f
    if mhead(lhs) === :Attributes && length(lhs) == 1 && isa(lhs[1], SJSym)
        s = lhs[1]
        doeval(mxpr(:ClearAttributes, s, doeval(mxpr(:Attributes, s))))
        doeval(mxpr(:SetAttributes, s, rhs))
        return rhs
    end
    # Options(f) = rules sets the default options of f, though Options is protected
    (mhead(lhs) === :Options && length(lhs) == 1 && isa(lhs[1], SJSym)) || warncheckprotect(lhs) || return rhs
    unsetfixed(rhs)
    # Next line. We don't want to evaluate lhs, it might have a value
    # Say g(4) == 3
    # But if  f = g, n = 4, f(n) = 1 assigns 1 to g(4)
    nargs = mapmargs(doeval, margs(lhs))
    splice_sequences!(nargs)    # f(Apply(Sequence, [a, b])) = v defines f(a, b)
    newlhs = mxpra(doeval(mhead(lhs)), nargs)
    is_unwinding() && return mx   # a Throw in the lhs: store nothing
    rule = mxpr(:RuleDelayed, mxpr(:HoldPattern, newlhs), rhs)
    set_downvalue(mx, rule_symbol(mhead(newlhs)), rule) # push DownValue
    return rhs # Set always returns the rhs. This is checked
end

### Symbol

@sjdoc Symbol """
    Symbol(str)

converts the string `str` to a symbol. For example if `a` is `1`,
then Symbol("a") returns `1`.
"""

@mkapprule Symbol :nargs => 1

# function apprules(mx::Mxpr{:Symbol})
#     dosymbol(mx,mx[1])
# end

@doap Symbol(s::String) = getsym(Symbol(s))
@doap Symbol(x) = (@symwarn("Symbol: expected a string"); mx)

#### Clear

@sjdoc Clear """
    Clear(x,y,z,...)

remove the values associated with `x,y,z,...`. It does not remove
their `DownValues`.

    Clear(Out)

delete all of the saved Output lines. It actually replaces them with
the value `Null`.
"""

@sjseealso_group(Clear, ClearAll)

# 'Clear' a value. ie. set symbol's value to its name
## NOTE: Mma 1) allows 0 or more args with no message.
##           2) complains about non-symbols, but does not abort, ie. will clear remaining symbols
##           3) the symbol can be given as a string
##           4) always returns Null

@mkapprule Clear  nodefault => true

@doap Clear(args...) = (foreach(_clear, args); Null)

_clear(x) = Null

function _clear(ins::SymString)
    s = Symbol(ins)
    if s == :Out
        clear_all_output()
        return
    end
    checkprotect(s)
    clear_downvalues(s)
    clear_upvalues(s)
    clear_ownvalue_definition(s)
    setsymval(s,s)        # May 2016. This works ?
end

### Unset

@sjdoc Unset """
    Unset(x)

remove the value assigned to the symbol `x`, but not its `DownValues` or `UpValues`.
In Mma, this is written `x =.`

    Unset(f(args))

remove the definition of `f` whose lhs is `f(args)`. Other definitions of `f` are kept.
"""
@mkapprule Unset :nargs => 1

@doap function Unset(lhs::Mxpr)
    h = mhead(lhs)
    h === :Unevaluated && length(lhs) == 1 && return doeval(mxpr(:Unset, lhs[1]))
    s = rule_symbol(h)   # f(a)(b) = ... is stored with f (Mma's SubValues)
    isa(s, SJSym) || return mx
    warncheckprotect(s) || return Null
    nargs = mapmargs(doeval, margs(lhs))   # as in Set
    splice_sequences!(nargs)
    newlhs = mxpra(h, nargs)
    unset_downvalue(s, mxpr(:HoldPattern, newlhs)) || @symwarn("Unset: assignment for $(wrapout(newlhs)) not found")
    Null
end

@doap function Unset(s::SJSym)
    warncheckprotect(s) || return Null
    clear_ownvalue_definition(s)
    setsymval(s, s)
    Null
end

### ValueQ

@mkapprule ValueQ :nargs => 1 """
    ValueQ(expr)

return `True` if a value has been defined for `expr`: an assignment to the symbol `expr`, or a
rule that applies to `expr` (after its arguments are evaluated). `ValueQ` holds its argument.

This is Mathematica's `Method -> "Legacy"` (the behavior before version 12.2). Mathematica's
default is now also `True` for `f(3)` when `f` has any definitions.
"""

@doap ValueQ(s::SJSym) = isbound(s)
@doap function ValueQ(ex::Mxpr)
    h = mhead(ex)
    h = isa(h, Mxpr) ? doeval(h) : h
    ex1 = mxpra(h, mapmargs(doeval, margs(ex)))
    ! sameq(doeval(ex1), ex1)
end
@doap ValueQ(x) = false

### ClearAll

@sjdoc ClearAll """
    ClearAll(x,y,z,...)

remove all values, `DownValues`, attributes and options (`Options(x)`) associated with `x,y,z`.

The symbols are removed from the symbol table and will not appear in the list returned
by `UserSyms()`.

`Apply(ClearAll, UserSyms())` clears all user symbols.
"""

# FIXME. remove SymPy properties from symbol
# Remove all values associate with SJSym. values and DownValues
@builtin function apprules(mx::Mxpr{:ClearAll})  # already threaded
    for a in margs(mx)
        b = Symbol(a)
        checkprotect(b)
        delete_sym(b)
        unset_downvalue(:Options, mxpr(:HoldPattern, mxpr(:Options, b)))   # Options(b) = ...
        remove_completion_symbols(b)
    end
end

### Unique

@sjdoc Unique """
    Unique()

creates a unique symbol.
"""

@mkapprule Unique :nargs => 0:1

@doap Unique() = (s = gensym(); setsymval(s,s); s)

### SymbolName

@sjdoc SymbolName """
    SymbolName(symbol)

returns the name of `symbol` as a string.
"""
@mkapprule SymbolName :nargs => 1
@doap SymbolName(x::SJSym) = string(x)

### OwnValues

@sjdoc OwnValues """
    OwnValues(s)

Returns a list of rules corresponding values bound to `s`.
"""
@mkapprule OwnValues :nargs => 1
@doap function OwnValues(x::SJSym)
    value = getsymata(x)
    value == x && return List()
    return List(mxprcf(:RuleDelayed, mxprcf(:HoldPattern, x), value))
end

### DownValues

@sjdoc DownValues """
    DownValues(s)

return a `List` of `DownValues` associated with symbol `s`. These are values
that are typically set with the declarative "function definition".

For example `f(x_) := x` sets a `DownValue` for `f`.
"""

@sjexamp( DownValues,
         ("ClearAll(f)",""),
         ("f(x_) := x^2",""),
         ("DownValues(f)", "[HoldPattern(f(x_))->(x^2)]"))

## TODO. implement options
@mkapprule DownValues :nargs => 1
@doap DownValues(s::SJSymbol) = mxpr(:List,downvalues(s)...)

### UpValues

@sjdoc UpValues """
    UpValues(s)

returns a List of UpValues associated with symbol `s`. These are values
that are typically set with `UpSet`.
"""
@mkapprule UpValues
@doap UpValues(s::SJSymbol) = mxpr(:List,upvalues(s)...)

#### HAge, FixedQ and UnFix

@sjdoc HAge """
    HAge(s)

return the timestamp for the expression or symbol `s`.
Using this timestamp to avoid unnecessary evaluation is a partially
implemented feature.
"""

@sjseealso_group(HAge, Age, FixedQ, Syms, DirtyQ, Unfix)
# Get the last-altered timestamp of an expression or symbol
@builtin apprules(mx::Mxpr{:HAge}) = hdo_getage(mx,mx[1])
hdo_getage(mx,s::SJSym) = Int(symage(s))
hdo_getage(mx,s::Mxpr) = Int(getage(s))
hdo_getage(mx,x) = mx

@sjdoc Age """
    Age(s)

return the timestamp of the expression or symbol `s`. Same as `HAge`.
"""

@builtin apprules(mx::Mxpr{:Age}) = do_getage(mx,mx[1])
do_getage(mx,s::SJSym) = Int(symage(s))
do_getage(mx,s::Mxpr) = Int(getage(s))
do_getage(mx,x) = mx

@sjdoc FixedQ """
    FixedQ(expr)

returns the status of the fixed point bit, which tells whether `expr`
is expected to evaluate to itself in the current environment. This is partially
implemented.
"""

# Get fixed-point bit. Idea is to set it if expr evaluates to itself.
@builtin apprules(mx::Mxpr{:FixedQ}) = is_fixed(mx[1])

@sjdoc Unfix """
    Unfix(expr)

unsets the fixed flag on `expr`, causing it to be evaluated.
This is a workaround for bugs that cause an expression to be marked fixed
before it is completely evaluated.
"""
@mkapprule Unfix  nodefault => true  options => Dict( :Deep => false )

function do_Unfix(mx,expr::Mxpr; Deep=false)
#    (deep,val) = kws[1]
    Deep ? deepunsetfixed(expr) : unsetfixed(expr)
    unsetfixed(expr)
    expr
end

#do_Unfix(mx,args...) = mx
do_Unfix(mx,args...;kws...) = mx

# function apprules(mx::Mxpr{:Unfix})
#     unsetfixed(mx[1])
#     mx[1]
# end

### Syms

@sjdoc Syms """
    Syms(m)

return a `List` of the symbols that the expression `m` "depends" on. The
list is wrapped in `HoldForm` in order to prevent evaluation of the symbols.
"""

@builtin function apprules(mx::Mxpr{:Syms})
    mxpr(:HoldForm, do_syms(mx[1]))
end

do_syms(mx::Mxpr) = mxpr(:List, listsyms(mx)...)
do_syms(s) = mxpr(:List,)

### BuiltIns

@sjdoc BuiltIns """
    BuiltIns()

return a `List` of all "builtin" symbols. These are in fact all symbols that
have the `Protected` attribute.
"""

## This does not cause infinite evaluation loop.
#apprules(mx::Mxpr{:BuiltIns}) = protectedsymbols()

@builtin function apprules(mx::Mxpr{:BuiltIns})
    syms = get_builtins()
    nargs = newargs(length(syms))
    copyto!(nargs, syms)
    setfixed(MListA(nargs))
end

function get_builtins()
    syms = get_system_symbols();
    symidx = something(findfirst(isequal(:ans), syms), 0)
    deleteat!(syms, symidx)  ## These two lines avoid infinite evaluation loop
    deleteat!(syms,findall((x -> match(r"^O+$",string(x)) !== nothing),syms))
#    deleteat!(syms,find((x -> match(r"^O+$",string(x)) !== nothing),syms))
    return syms
end

@sjdoc UserSyms """
    UserSyms()

return a `List` of symbols that have not been imported from the `System` namespace.
This is all user defined symbols (unless you have imported symbols from elsewhere).
"""

@mkapprule UserSyms  :nargs => 0

@doap UserSyms() = tolistfixed(usersymbols())

@sjdoc CurrentContext """
    CurrentContext()

return the name of the current context.
"""

@mkapprule CurrentContext :nargs => 0

# This does not return a context or module type, because we need to
# keep types out of the language as much as possible. Everything is
# an expression! In fact, we should probably return a string.

@doap CurrentContext() = string(get_current_context_name())
