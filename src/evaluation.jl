## This file contains mostly meval, infseval.

# Choose infinite or single evaluation.
# The test suite assumes infseval is used.
#doeval(x) = infseval(x)  # infinite evaluation

## export this for users
"""
    symeval(expr::Any)

send `expr` through the Symata evaluation sequence. `expr` is
an `Mxpr` or number, symbol, etc.

In particular, an `Expr` (i.e. not translated to Symata) Symata-evaluated (which in this case means returned unchanged) by the Symata
evaluation sequence.
"""
symeval(args...) = doeval(args...)

"""
    doeval(expr::Any)

is the main entry point to the Symata evaluation sequence.
"""
doeval(x) = infseval(x)

#@inline doeval(x) = meval(x)   # single evaluation

# We should generate our own  (why did I write this ?)

"""
    get_localized_symbol(s::Symbol)

return a new symbol, like gensym. But, also set `Attribute` `Temporary` for
the new symbol.
"""
function get_localized_symbol(s::Symbol)
    increment_localization_counter()
    localized_symbol = Symbol(s, "!", get_localization_counter())
    set_attribute(localized_symbol, :Temporary)
    return localized_symbol
end

@mkapprule ClearTemporary  nargs => 0

@sjdoc ClearTemporary """
    ClearTemporary()

remove temporary symbols, ie all beginning with "##", from the symbol table.
"""
# The Temporary attribute is not working. the symbols that escape are just gensyms
@doap function ClearTemporary()
    syms = usersymbols()
    for sym in syms
        ss = string(sym)
#        if length(ss) > 2 && ss[1:2] == "##"
        if  occursin(r"^##", ss)
            delete_sym(Symbol(sym))
        end
    end
    Null
end


@sjdoc Evaluate """
    Evaluate(expr)

specify that `expr` should be evaluated even if it appears as an argument protected by `HoldAll`, etc.

Example:

```
expr = 1 + x^2
f = Compile(Evaluate(expr))
```

!!! note
    `Evaluate` is only implemented for `HoldAll`; not `HoldRest`, etc.
"""

## Mma allows 0 or more args
@mkapprule Evaluate  nodefault => true

# This only handles trivial cases, where Evaluate is not protected by HoldXXX. The cases in which it
# *is* protected are handled below in meval_arguments()
@doap Evaluate(x) = x
@doap Evaluate(args...) = mxpr(:Sequence,args...)
@doap Evaluate() = mxpr(:Sequence)

# @mkapprule Unevaluated
# @doap function Unevaluated(arg)
#     arg
# end

## Macro for translation and evaluation, at repl or from file

# Read a line of user input, translate Expr to Mxpr, but don't evaluate result
macro exnoeval(ex)
    mx = extomx(ex)
    :(($(esc(mx))))
end

# This is called from the REPL
macro ex(ex)   # use this macro from the julia prompt
    mx = symataevaluate(ex)
    :(($(esc(mx))))
end

# The same macro, but we export it for users

"""
    @sym expr

Embed symata expression `expr` in Julia code.

Read and evaluate `expr` embedded in Julia code.

```
julia> a = 1       # Julia symbol `a`
julia> @sym a = 2  # Symata symbol
julia> a
1
julia> @sym a
2
```
"""
macro sym(ex)   # use this macro from the julia prompt
    mx = _sym_inner(ex, EvaluateJuliaSyntaxSimple())
    :(($(esc(mx))))
end

macro symfull(ex) # use this macro for Symata prompt.
    mx = _sym_inner(ex)
    :(($(esc(mx))))
end

function _sym_inner(ex, options=EvaluateJuliaSyntax())
    mx = symataevaluate(ex, options)
    if isa(mx, Symbol)
        mx = QuoteNode(mx)
    end
    return mx
end

# Simply evaluate. Do not print "Out", or count things, etc.
"""
    symtranseval(expr::Any)

Translate `expr` from `Expr` to `Mxpr` and send to the top level of the Symata evaluation sequence. `expr`
may also be a number, symbol, string, etc.
"""
function symtranseval(expr)
    symataevaluate(expr, EvaluateJuliaSyntaxSimple())
end

"""
    symparseeval(s::String)

Parse `s` into Julia expressions, translates them to Symata expressions, and Symata-evaluates each one,
returning the value returned by the final evaluation.

See `symparsestring`, `symtranseval`, and `@sym`.
"""
function symparseeval(s::String)
    mxprs = symparsestring(s)
    local res
    for mx in mxprs
        res = doeval_toplevel(mx)
    end
    res
end

"""
    macro exsimple(ex::Expr)

translates `ex` to Symata expression and evaluates the result. Most code for interactive sessions disabled.
`@exsimple` is more convenient than `@sym` at the Julia prompt.
"""
macro exsimple(ex)   # use this macro from the julia prompt
    mx = symataevaluate(ex, EvaluateJuliaSyntaxSimple())
    :(($(esc(mx))))
end

"""
    debugmxpr(s::String)

parse and evaluate `s` as a Symata expression. From Julia, this prints the stack trace when an error is raised.
If the same expression entered at the Symata command line, the stack trace will not be printed.
"""
function debugmxpr(s::String)
    symataevaluate(Meta.parse(s))
end

"""
    number_of_Os

is the number of previous outputs to bind to `O`, `OO`, etc.
"""
const number_of_Os = 10

const Os = Array{SJSym}(undef, 0)
for i in 1:number_of_Os
    push!(Os, Symbol("O"^i))
end

# Put this in the System symbol table
# so that they are imported into Global
for i in 1:number_of_Os
    set_system_symval(Os[i], Null)
end


# Bind O to O(n), where n is the most recent line number.
# Bind OO to O(n-1), etc.  When O evaluates to Out(n), the Out rule evaluate
# the expression bound to Out(n).
macro bind_Os()
    expr = Expr(:block)
    for i in 1:number_of_Os
        sym =  string(Os[i])
        newex = :(
                  if (length(Output) - $i + 1) >= 1
                       oexp = mxpr(:Out, get_line_number() - $i + 1)
                       set_system_symval(Meta.parse($sym), oexp)
                       set_sysattributes($sym)
                  end
                     )
        push!(expr.args, newex)
    end
    expr
end

abstract type AbstractEvaluateOptions end

mutable struct EvaluateJuliaSyntax <: AbstractEvaluateOptions
end

# The REPL sets this for input that ends with `;`, whose result is not printed.
const _suppress_Out_label = Ref(false)

function maybe_print_Out_label(opt::EvaluateJuliaSyntax)
    # do_we_print_Out_label is for IJulia
    if (! simple(opt)) && isinteractive() && do_we_print_Out_label && ! _suppress_Out_label[]
        print("Out(" * string(get_line_number()) * ") = ")
    end
    nothing
end

simple(opt::EvaluateJuliaSyntax) = false

mutable struct EvaluateJuliaSyntaxSimple <: AbstractEvaluateOptions
end

simple(opt::EvaluateJuliaSyntaxSimple) = true
maybe_print_Out_label(opt::EvaluateJuliaSyntaxSimple) = nothing

# """
#     NullExFuncOptions

# options for `symataevaluate` that cut out most of the code for interactive sessions.
# """
# const SimpleExFuncOptions = ExFuncOptions(true)

# """
#     NullExFuncOptions

# options for `symataevaluate` that do not modify its behavior
# """
# const NullExFuncOptions = ExFuncOptions(false)

"""
    symataevaluate(ex::Any, options)

Translate `ex` to Symata and evaluate the result. `ex` is typically an `Expr`,
or else an "elementary" type, such as a `Number` or `String`. If `ex` is already of type `Mxpr`, then
the translation is the identity. `ex` may be an object of any type.
"""
function symataevaluate(ex, options=EvaluateJuliaSyntax())
    if ! simple(options)
        check_doc_query(ex) && return nothing  # Asking for doc? Currently this is:  ?, SomeHead
    end
    res = extomx(ex)  # Translate to Mxpr
    local mx
    if ! simple(options)
        reset_meval_count()
        reset_try_downvalue_count()
        reset_try_upvalue_count()
        if is_timing()  #  && is_sjinteractive()  #  Disallow when reading  code. For now.
            @time mx = trysymataevaluate(res)
            println("tryrule count: downvalue ", get_try_downvalue_count(),", upvalue ", get_try_upvalue_count())
        else
            mx = trysymataevaluate(res)
        end
    else
        mx = trysymataevaluate(res)
    end
    symval(mx) == Null && return nothing
    maybe_print_Out_label(options)
    if (! simple(options) ) && isinteractive()  # && is_sjinteractive()
        increment_line_number()
        set_system_symval(:ans,mx)  # Like Julia and matlab, not Mma
        set_symata_prompt(get_line_number())
        if getkerneloptions(:history_length) > 0 push_output(mx) end
        @bind_Os
    end
    return mx
end

"""
    doeval_toplevel(mx)

evaluate `mx` at the top level of an input. A `Throw`, `Break` or `Continue` that is not handled
is reported, and `Hold(Throw(value))` etc. is returned. On an error, the `meval` depth count is
restored and the control-flow state is cleared.
"""
function doeval_toplevel(mx)
    depth = get_meval_count()
    local res
    try
        res = doeval(mx)
    catch
        set_meval_count(depth)
        clear_flow()
        rethrow()
    end
    if is_unwinding()
        fx = flow_expression()
        clear_flow()
        @warn(string("Uncaught ", wrapout(fx)))
        return mxprcf(:Hold, fx)
    end
    return res
end

function trysymataevaluate(mxin)
    try
        doeval_toplevel(mxin)
    catch e
        if isa(e,ArgCheckErr)
            @warn(e.msg)
            return mxin
        elseif isa(e,RecursionLimitError)
            @warn(e.msg)
            e.mx
        else
            println(e)
            rethrow(e)  # It would be nice to get better error information.
        end
    end
end


#################################################################################
#                                                                               #
#  infseval                                                                     #
#  repeats meval till we reach a fixed point                                    #
#                                                                               #
#################################################################################

# We use infinite or fixed point evaluation: the Mxpr is evaled repeatedly until it does
# not change. Actually Mma, and Symata try to detect and avoid more evaluations.
# Also try to detect if the expression is simplified, (fixed or canonical).
# This is also complicated by infinite evaluation because whether an expression is
# simplified depends on the current environment. We try to solve this with lists of 'free' symbols.
# doeval is infseval: ie, we use 'infinite' evaluation. Evaluate till expression does not change.

# We could make this user settable somehow
recursion_limit() =  1024

# The number of times infseval evaluates an expression whose evaluation keeps changing it, as
# in a chain of rule applications `f(n_) := f(n - 1)`. Mma's $IterationLimit.
iteration_limit() = 4096

"""
    infseval(mxin::Mxpr)

Apply the evaluation `meval` to `mxin` repeatedly to either a fixed point,
or the iteration limit.

If a user rule fired in one `meval` and the next `meval` gives `Return(x)`, the `Return` came from
the body of that rule and is replaced by `x`: `Return` returns from the function.
"""
function infseval(@nospecialize(mxin::Mxpr))
    is_unwinding() && return mxin   # a Throw, Break or Continue is unwinding (exceptions.jl)
    @mdebug(2, "infseval ", mxin)
    if checkdirtysyms(mxin)                   # is timestamp on any free symbol in mxin more recent than timestamp on mxin ?
        unsetfixed(mxin)                      # Flag mxin as not being at its fixed point in this environment.
    end
    is_fixed(mxin) && return mxin # If mxin was already fixed and none of its free vars changed, just return.
    MEVAL.rule_fired = false
    mx = meval(mxin)                          # Do the first evaluation
    is_unwinding() && return mx               # Do not mark anything fixed
    fired = MEVAL.rule_fired
    if is_Mxpr(mx)
        is_fixed(mx) && return mx # meval marks its result fixed if no rule changed it.
        if _sjeq(mx, mxin)       # meval did not set fixed flag, but we see that it is at fixed point.
            setfixed(mx)
            setfixed(mxin)
            return mx
        end
    end
    neval = 0
    local mx1
    while true              # A rule changed the expression. Evaluate the result.
        MEVAL.rule_fired = false
        mx1 = meval(mx)
        is_unwinding() && return mx1
        if fired && is_Mxpr(mx1, :Return)
            mx1 = unwrap_return(mx1)
        end
        fired = MEVAL.rule_fired
        if (is_Mxpr(mx1) && is_fixed(mx1))  || _sjeq(mx1, mx)  # The most recent eval was enough, we are done
            mx = mx1
            break
        end
        neval += 1
        if neval > iteration_limit()
            setfixed(mx)
            throw(RecursionLimitError("infseval: Iteration limit of $(iteration_limit()) exceeded. Expression still changing", mxprcf(:Hold,mx)))
        end
        mx = mx1
    end
    if is_Mxpr(mx) && mx == mxin
        setfixed(mxin)
        setfixed(mx)
    end
    return mx
end

function infseval(qs::Qsym)
    mx = meval(qs)
    return mx == qs ? qs : infseval(mx)
end

function infseval(s::SJSym)
    mx = meval(s)
    return mx == s ? s : infseval(mx)
end
# Any type that other than SJSym (ie Symbol) or Mxpr is not meval'd.
@inline infseval(x) = x
@inline infseval(x::Complex{T}) where {T<:Real} = x.im == zero(x.im) ? x.re : x

infseval(x::Complex{Rational{T}}) where {T<:Integer} = meval(x)
infseval(x::Rational{T}) where {T<:Integer} = meval(x)

"""
    meval(x)

evaluate `x` once by the Symata evaluation rules. Most code should call `doeval` or
`symeval`, which also repeat evaluation until the result no longer changes.
"""
function meval end

meval(x::Float64) = x == Inf ? Infinity : x == -Inf ? MinusInfinity : x

#################################################################################
#                                                                               #
#  meval  Evaluation of Mxpr                                                    #
#  main evaluation routine. Call doeval on head                                 #
#  and some of the arguments. Then apply rules and other things on the result.  #
#                                                                               #
#################################################################################

# These are normally not called, but rather are caught by infseval.
@inline meval(x::Complex{T}) where {T<:Real} = x.im == 0 ? x.re : x
meval(x::Rational{T}) where {T<:Integer} = x.den == 1 ? x.num : x.den == 0 ? ComplexInfinity : x
meval(x::Nothing) = Null
meval(x) = x
meval(s::SJSym) = symval(s) # this is where var subst happens

function meval(qs::Qsym)
    res = symval(qs)
    res
end

function meval(@nospecialize(mx::Mxpr))
    increment_meval_count()
    if get_meval_count() > recursion_limit()
        res = mxprcf(:Hold,mx)
        deepsetfixed(res)
        reset_meval_count()
        reset_try_downvalue_count()
        reset_try_upvalue_count()
        throw(RecursionLimitError("Recursion depth of " * string(recursion_limit()) *  " exceeded.", res))
    end
    local ind::String = ""  # some places get complaint that its not defined. other places no !?
    if is_meval_trace()
        ind = " " ^ (get_meval_count() - 1)
        println(ind,">>", get_meval_count(), " " , wrapout(mx))
    end
    nmx::Mxpr = meval_arguments(mx)
    complete = ! MEVAL.args_unevaluated
    MEVAL.args_unevaluated = false
    if is_unwinding()          # A Throw, Break or Continue in the head or an argument
        decrement_meval_count()
        return nmx
    end
    @mdebug(2, "meval: done meval_args ", nmx)
    setfreesyms(nmx,revisesyms(mx)) # set free symbol list in nmx
    @mdebug(2, "meval: done setfreesyms ")
    res = meval_apply_all_rules(nmx, complete)
    @mdebug(2, "meval: done meval_apply_all_rules ", res)
    is_meval_trace() && println(ind,get_meval_count(), "<< ", wrapout(res))
    decrement_meval_count()
    @mdebug(2, "meval: returning ", res)
    return res
end

# Apply the builtin rules. A builtin that calls SymPy may raise a Python
# exception. Report it and leave this call unevaluated rather than aborting
# the evaluation of the entire input.
function apprules_catch_python(@nospecialize(mx::Mxpr))
    try
        return apply_builtin(mx)
    catch e
        is_python_error(e) || rethrow()
        is_unwinding() && return mx   # SymPy got arguments left unevaluated while unwinding
        setkerneloptions(:sympy_error, e)
        @warn(string(mhead(mx), ": SymPy error: ", python_error_message(e)))
        return mx
    end
end

# Apply Flat, Listable, canonical ordering, then user upvalues, user downvalues and builtin
# rules to `nmx`, which meval_arguments built from evaluated arguments.
#
# User rules come before the builtin rule, as in Mma, so that a user rule can refine or
# override a builtin. As soon as one rule fires, its result is returned and infseval evaluates
# it again. `Plus` and `Times` arithmetic is done by canonexpr_mxpr! before user rules (in Mma it
# is a builtin rule), so a user rule for `Plus(u, u)` never sees it.
#
# If none of these changed `nmx`, it is at a fixed point: its arguments are evaluated and no
# rule applies. Mark it fixed so that infseval does not evaluate it a second time. This is how
# Mma does it: only the result of a rule that fired is evaluated again. `complete` is false if
# meval_arguments left an argument unevaluated (`Unevaluated(x)` unwrapped to `x`); then the
# second pass is still done.
#
# MEVAL.rule_fired is read by infseval (to unwrap `Return`): true only if a user rule changed
# the expression. Set it on every return path.
#
# nmx is newly built by meval_arguments, so it is never canonical. Check anyway.
function meval_apply_all_rules(@nospecialize(nmx::Mxpr), complete::Bool = false)
    res = nmx
    unchanged = complete
    if  ! is_canon(nmx)
        if isFlat(nmx)
            nmx = flatten(nmx)
            unchanged &= nmx === res
        end
        if isListable(nmx)
            nmx = threadlistable(nmx)
            unchanged &= nmx === res
        end
        # Canonicalizing Plus and Times works in place. If it returns the same object with the
        # same length, it only sorted (see canonexpr_orderless!).
        len = length(nmx)
        res = canonexpr_mxpr!(nmx)
        unchanged &= res === nmx && length(nmx.args) == len
        if ! is_Mxpr(res)
            MEVAL.rule_fired = false
            return res
        end
    end
    # User rules. A Condition in a rule may Throw, Break or Continue.
    res1 = ev_upvalues(res)
    if res1 === res && ! is_unwinding()
        res1 = ev_downvalues(res)
    end
    if res1 !== res || is_unwinding()
        MEVAL.rule_fired = res1 !== res
        return res1
    end
    res1 = apprules_catch_python(res)  # apply "builtin" rules
    MEVAL.rule_fired = false
    if ! is_Mxpr(res1) || is_unwinding()   # a builtin may Throw, Break or Continue
        return res1
    end
    unchanged &= res1 === res
    merge_args_if_emtpy_syms(res1) # merge free symbol lists from arguments
    unchanged && setfixed(res1)
    return res1
end

@inline function argeval(arg)
    if is_Mxpr(arg, :Unevaluated) && length(arg) > 0
        ## We may want to strip Unevaluated here, to make it exactly like Mma
        ## But, then it will not prevent Sequence substitution below
        ## And it is not held is some other forms as well.
        ## So, these would need to be fixed.
        return sjcopy(arg)
    else
        return doeval(arg)
    end
end

# Evaluate arguments of mx, construct and return a new Mxpr. If an argument is left unevaluated
# (`Unevaluated(x)` unwrapped to `x`), set MEVAL.args_unevaluated for meval.
# If a Throw, Break or Continue happens (is_unwinding()), the remaining arguments are left
# unevaluated: meval discards the result.
function meval_arguments(@nospecialize(mx::Mxpr))
    mx.head === :List && return meval_arguments_list(mx)
    nhead = doeval(mhead(mx))
    is_unwinding() && return mx
    local nargs::MxprArgs
    mxargs::MxprArgs = margs(mx)
    len::Int = length(mxargs)
    if len == 0
        return mxpr(nhead)
    elseif headattr(nhead, :HoldFirst)
        nargs = newargs(len)
        nargs[1] = mxargs[1]
        @inbounds for i in 2:length(mxargs)
            nargs[i] = argeval(mxargs[i])
            is_unwinding() && return mx
        end
    elseif headattr(nhead, :HoldAll)
        nargs = copy(mxargs)
        for i=1:length(nargs)
            if is_Mxpr(nargs[i], :Evaluate) && length(nargs[i]) > 0
                nargs[i] = doeval(nargs[i][1])
                is_unwinding() && return mx
            end
        end
    elseif headattr(nhead, :HoldAllComplete)
        nargs = copy(mxargs)
    elseif headattr(nhead, :HoldRest)
        nargs = copy(mxargs)
        nargs[1] = argeval(nargs[1])
    else      # Evaluate all arguments
        nargs = newargs(len)
        @inbounds for i in 1:len
            nargs[i] = argeval(mxargs[i])
            is_unwinding() && return mx
        end
    end
    if  (! headattr(nhead, :SequenceHold))  &&  (! headattr(nhead, :HoldAllComplete))
        splice_sequences!(nargs)
        len = length(nargs)
    end
    for i=1:len
        if (is_Mxpr(nargs[i], :Unevaluated) && length(nargs[i]) > 0) &&
            ! (headattr(nhead, :HoldAll) || headattr(nhead, :HoldAllComplete))  && !( (headattr(nhead, :HoldFirst) && i == 1) || (headattr(nhead, :HoldRest) && i > 1))
            nargs[i] = nargs[i][1]
            MEVAL.args_unevaluated = true  # after all recursive evaluation, so meval sees it
        end
    end
    return mxpr(nhead,nargs)   # new expression with evaled args
end

## We do meval_arguments specially for List, in order to remove occurrences of Nothing
## TODO We probably need to worry about Unevaluated, etc. here.
function meval_arguments_list(mx::Mxpr)
    nhead = :List
    local nargs::MxprArgs
    mxargs::MxprArgs = margs(mx)
    len::Int = length(mxargs)
    # maybe using this flag is efficient. 'Nothing' is relatively rare.
    got_nothing::Bool = false
    if len == 0
        return mxpr(:List)
    else
        nargs = newargs(len)
        @inbounds for i in 1:len
            nargs[i] = doeval(mxargs[i])
            is_unwinding() && return mx
            if nargs[i] == :Nothing
                got_nothing = true
            end
        end
    end
    if got_nothing
        ninds = Array{Int}(undef, 0)
        for i in 1:len
            if nargs[i] == :Nothing
                push!(ninds,i)
            end
        end
        deleteat!(nargs,ninds)
    end
    splice_sequences!(nargs)
    return mxpr(nhead,nargs)   # new expression with evaled args
end

# Similar to checkdirtysyms. The original input Mxpr had a list of free symbols.
# That input has been mevaled at least once and the result is mx, the argument
# to revisesyms. Here, we make a free-symbol list for mx. We look at its current
# free symbol list, which is inherited, and identify those that are no longer
# free. Eg. the environment changed. E.g The user set a = 1. Or 'a' may
# evaluate to an expression with other symbols.
#
# move this to mxpr_type ??
function revisesyms(@nospecialize(mx::Mxpr))
    s::FreeSyms = getfreesyms(mx)
    mxage::UInt64 = getage(mx)
    nochange::Bool = true      # Don't create a new symbol list if nothing changed
    for sym in s               # Check if changes. Does this save or waste time ?
        if symage(sym) > mxage
            nochange = false
            break
        end
    end
    # Need to return a copy here, or Table(x^i + x*i + 1,[i,10]) shows a bug.
    nochange == true && return isempty(s) ? NOSYMS : copy(s)
    nsyms::FreeSyms = FreeSyms()
    for sym in s
        if symage(sym) > mxage
            mergesyms(nsyms,symval(sym))
        else
            mergesyms(nsyms,sym)  # just copying from the old symbol list
        end
    end
    return nsyms
end

## Try applying downvalues

@inline function ev_downvalues(mx::Mxpr)
    if has_downvalues(mx)
        return applydownvalues(mx)
    else
        return mx
    end
end
@inline ev_downvalues(x) = x

## Applying upvalues.
# UpSet attaches a rule to the symbols at level 1 of its lhs: an argument that is a symbol, or
# the head (or head of head ...) of an argument. So only those can have upvalues that apply.
# Try the upvalues of each, in sorted order, until one fires.

_upvalue_sym(x::Symbol) = x
_upvalue_sym(x::Mxpr) = _upvalue_sym(mhead(x))
_upvalue_sym(x) = nothing

function ev_upvalues(@nospecialize(mx::Mxpr))
    NUM_UPVALUE_SYMS[] == 0 && return mx
    syms = nothing
    for x in margs(mx)
        s = _upvalue_sym(x)
        if s !== nothing && has_upvalues(s)
            if syms === nothing
                syms = Symbol[s]
            elseif ! (s in syms)
                push!(syms, s)
            end
        end
    end
    syms === nothing && return mx
    for s in sort!(syms)
        res = applyupvalues(mx, s)
        (res !== mx || is_unwinding()) && return res
    end
    return mx
end
@inline ev_upvalues(x) = x

## Build list of free syms in Mxpr if list is empty.
@inline function merge_args_if_emtpy_syms(mx::Mxpr)
    if isempty(getfreesyms(mx))    # get free symbol lists from arguments
        mergeargs(mx)              # This is costly if it is not already done.
        add_nothing_if_no_syms(mx) # If there are no symbols, add :nothing, so this is not called again.
    end
end
@inline merge_args_if_emtpy_syms(x) = nothing


#### Thread Listable over Lists

# If any arguments to mx are lists, thread over them. If there are
# more than one list, they must be of the same length.  Eg.
# f([a,b,c],d) -> [f(a,d),f(b,d),f(c,d)].
#
# This is general, but is not the most efficient way. Some Specific
# cases, or classes should be handled separately. Eg Adding two large
# lists of numbers, is slow this way. The problem is that
# threadlistable is called early in the evaluation sequence, as per
# Mma. So we can't add lists of numbers at that point.

function threadlistable(@nospecialize(mx::Mxpr))
    pos = Array{Int}(undef, 0)      # FIXME should avoid this
    args = margs(mx)
    lenmx = length(args)
    lenlist::Int = -1
    h = mhead(mx)
    @inbounds for i in 1:lenmx
        if is_Mxpr(args[i],:List)
            nlen = length(args[i])
            if lenlist >= 0 && nlen != lenlist
                @symwarn("Thread: objects of unequal length in $(wrapout(mx)) cannot be combined")
                return mx
            end
            lenlist = nlen
            push!(pos,i)
        end
    end
    lenp = length(pos)
    lenp == 0 && return mx      # Nothing to do. return input array
    largs = newargs(lenlist)
    @inbounds for i in 1:lenlist
        nargs = newargs(lenmx)
        p = 1
        @inbounds for j in 1:lenmx
            if p <= lenp && pos[p] == j
                nargs[j] = args[j][i]
                p += 1
            else
                nargs[j] = args[j]
            end
        end
        largs[i] = mxpr(h,nargs)
    end
    nmx = mxpr(:List,largs)
    return nmx
end

#### Splice expressions with head Sequence into argument list

## f(a,b,Sequence(c,d),e,f) -> f(a,b,c,d,e,f)
## args are args of an Mxpr. Sequences at lower levels are already spliced.
function splice_sequences!(args)
    i::Int = 1
    while i <= length(args)
        if is_Mxpr(args[i], :Sequence)
            sargs = margs(args[i])
            splice!(args, i, sargs)
            i += length(sargs)   # skip over the new arguments
        else
            i += 1
        end
    end
end
