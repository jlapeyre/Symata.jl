# mkapprule defines a builtin "function" corresponding to a Head. Eg, Cos, While, Table, ...
# @mkapprule Headname  actually defines builtin evaluation rules for expressions with head Headname
#
# You can supply information about the number of args etc. by passing a dict to @mkapprules like this:
#   @mkapprules Headname  :key1 => val1  :key2 => val2 ....
#
# @mkapprules writes a default rule that returns the input expression.
# Eg. if you don't write a function (described below) to handle an expression with head Headname(a,b,c)
# Headname(a,b,c) is returned
#
# nargs => n              The expression requires exactly n arguments.
# nargs =>  ur::UnitRange  The number of arguments must lie within the range.
# nargs => n:Inf    n or more arguments
# options => Dict( :opt1 => default1, ... )  The expression takes keyword arguments, "Options". These are translated
#                                            to rules, which is how we implement keyword argumentss.
# nodefault => true    Don't write the default rule for any number of arguments of any type.
# A string is assumed to be the Symata docstring and is passed to @sjdoc.
#

## TODO use this syntax :options = (:opt1 => default1, ...)
## TODO: assert type or ranges for keyword arguments (and positional arguments)

# """
#     OrMore(start)

# Unit range representing `start` and no upper bound.
# """
# immutable OrMore{T<:Real} <: AbstractUnitRange
#     start::T
# end

import MacroTools

function parse_nargs(ex)
    if is_range(ex) && range_stop(ex) == :Inf
        return UnitRangeInf(range_start(ex))
    end
    return eval(ex)
end

## v0.6.0 bug.
## FIXME: Some things are being sent here to evaluate, eg 1:Inf
## that should not be evaluated. 1:Inf should be parsed above, not evaluated
eval_app_directive(ex) = eval(ex)

function eval_app_directive(ex::Expr)
    if iscall(ex, :(=>)) &&  isa(ex.args[2],Symbol)
        return ex.args[2] => eval(ex.args[3])
    end
    eval(ex)
end


"""
 get_arg_dict(args)
constructs a Dict from the macro arguments.
"""
function get_arg_dict(args)
    d = Dict{Symbol,Any}()
    local pe
    for p in args
        # if iscall(p, :(=>), 3)  # Convert v0.6 Pair to v0.5 Pair.
        #     p = Expr(:(=>), p.args[2], p.args[3])
        # end
        if isa(p,Expr) && p.head == :(=>)
            p = Expr(:call, :(=>), p.args[1], p.args[2])
        end
        if iscall(p, :(=>)) && p.args[2] == :nargs
            pres = parse_nargs(p.args[3])
            pe = :nargs => pres
        else
            pe = eval_app_directive(p)
        end
        if isa(pe, Tuple)
            for pe1 in pe
                d[pe1[1]] = pe1[2]
            end
        else
            d[pe[1]] = pe[2]
        end
    end
    d
end

function get_arg_dict_options(args)
    d = Dict{Symbol,Any}()
    for p in args
        pe = eval(p)
        d[pe[1]] = pe[2]
    end
    return d
end

#### Builtin rules, by head

# The builtin rule for head `h` is the function `BUILTIN_RULES[h]`, called with the expression.
# `apprules(mx)` looks it up. A rule is written as a method on the head type and registered by
# `@builtin` (or `@mkapprule`, which uses the same transformation).
const BUILTIN_RULES = Dict{Symbol,Function}()

# The head `h` in a signature argument `x::Mxpr{:h}`, or `nothing`.
function _sighead(arg)
    (arg isa Expr && arg.head === :(::) && length(arg.args) == 2) || return nothing
    T = arg.args[2]
    (T isa Expr && T.head === :curly && length(T.args) == 2 && T.args[1] === :Mxpr) || return nothing
    h = T.args[2]
    h isa QuoteNode && return h.value
    (h isa Expr && h.head === :quote) && return h.args[1]
    nothing
end

"""
    builtin_def(def::Expr)

Rewrite `apprules(mx::Mxpr{:h}) = body` (or the `function` form) as the definition of a function
`apprules_h(mx::Mxpr)` with the same body, registered as `BUILTIN_RULES[:h]`. The result is
meant to be escaped, and evaluated in Symata.
"""
function builtin_def(def::Expr)
    (def.head === :(=) || def.head === :function) || error("@builtin: expected a method definition, got $def")
    call, body = def.args
    (call isa Expr && call.head === :call && length(call.args) == 2) ||
        error("@builtin: expected apprules(mx::Mxpr{:Head}), got $call")
    arg = call.args[2]
    h = _sighead(arg)
    h === nothing && error("@builtin: expected apprules(mx::Mxpr{:Head}), got $call")
    fname = Symbol("apprules_", h)
    argname = arg.args[1]
    quote
        function $fname($argname::Mxpr)
            $body
        end
        BUILTIN_RULES[$(QuoteNode(h))] = $fname
    end
end

"""
    @builtin apprules(mx::Mxpr{:Head}) = body

Define the builtin rule for expressions with head `Head`. See `builtin_def`.
"""
macro builtin(def)
    esc(builtin_def(def))
end

# FIXME: we are relying on a bug that has been fixed
# Change in macro hygiene on 0.6? #19587
# Also, https://discourse.julialang.org/t/macro-problem-with-v0-6/1581

macro mkapprule(inargs...)
    head = inargs[1]   ## head is the symbol for which we are writing rules
    args = [inargs...] ## FIXME: Why ?
    n = length(args)
    headstr = string(head)
    fns = Symbol("do_" * headstr)
    mxarg = Meta.parse("mx::Mxpr{:" * headstr * "}") # something easier worked too, but I did not realize it
    local apprulecall
    apprulecall = :(apprules($mxarg) = $fns(mx, margs(mx)...))
    defmx = :( mx )
    specs = Dict()
    local rargs
    if n > 1  ## there are some directives
        docstringind = findfirst(x -> isa(x,String), args)
        if docstringind != nothing
            sjdocfun(head,args[docstringind])
            deleteat!(args,docstringind)
        end
        n = length(args)
    end
    if n > 1
        rargs = args[2:end]
    else
        rargs = Any[]
    end
    specs = get_arg_dict(rargs)
    if haskey(specs, :options)
        optd = get_arg_dict_options(specs[:options])
        if haskey(specs, :nargs)
            nargcode = checkargscode(:newargs,head,specs[:nargs])
        else
            nargcode = :(nothing)
        end
        apprulecall = :(function apprules($mxarg)
                        kws = $optd
                        newargs = separate_known_rules(mx,kws)
                        $nargcode
                        if length(kws) == 0
                        $fns(mx,margs(mx)...)
                        else
                        $fns(mx,newargs...; kws...)
                        end
                        end )
    elseif haskey(specs, :nargs)
        nargcode = checkargscode(:mx,head,specs[:nargs])
        if isa(specs[:nargs],Int) || isa(specs[:nargs],AbstractUnitRange)
            nargcode = checkargscode(:mx,head,specs[:nargs])
            apprulecall = :(function apprules($mxarg)
                            $nargcode
                            $fns(mx,margs(mx)...)
                            end)
        end
    else
        nothing
    end
    if haskey(specs, :nodefault)
        defaultmethod = ""
    else
        defaultmethod = :($fns(mx::Mxpr, args...) = $defmx)
        string(fns) in HEAD_DISPATCHED && (defaultmethod = headdispatch_def(defaultmethod))
    end
    if VERBOSE_DOAP
        verbosedoap = :(println($headstr))
    else
        verbosedoap = nothing
    end
    esc(quote
        $verbosedoap
        set_sysattributes($headstr)
        $(builtin_def(apprulecall))
        $defaultmethod
        end)
end

# The macro mkapprule writes the builtin rule (see @builtin) `mx -> do_Headname(mx,margs(mx)...)`
# We have to write functions do_Headname that handle various argument numbers and types via Julia's multiple dispatch.
# doap macro writes a do_Headname rule (a function)
# For example:
#    do_Headname(mx::Mxpr,x,y)
# handles expressions Headname(x,y)
# To write this rule, you call doap like this
# @doap function Headname(x,y)
#                ...
#       end
# or
# @doap  function Headname(x,y) = ...
#
# or
# @doap function Headname{T<:SomeType}(x,y::T) = ...
# etc.

"""
    @doap  method definition for function Headname

Write a method defining a Symata rule for the symbol `Headname`.

You first write a macro call  `@mkapprule Headname`, which registers the builtin rule `mx -> do_Headname(mx,margs(mx)...)` (see `@builtin`)
You then write functions `do_Headname` that handle various argument numbers and types via Julia's multiple dispatch.

The macro @doap writes a method for the function `do_Headname`.


Examples of rules that handle Symata expressions of the form `Headname(x,y)` are

```
@doap function Headname(x,y)
               ...
end

@doap  function Headname(x,y) = ...

@doap function Headname{T<:SomeType}(x,y::T) = ...
```

These macros write methods that look like this: `do_Headname(mx::Mxpr,x,y) ...`
Note that this means you must not make a conflicting definition or use of `mx` in the body of @doap.
"""
macro olddoap(func)
    signature = func.args[1].args    # Headname{T,V}(x::T,y::V) or Headname(x,y::Int), etc.
    sj_func_name0 = signature[1]     # Headname{T,V}, or Headname
    if isa(sj_func_name0, Expr)      # expect Headname{T,V}
        if ( sj_func_name0.head == :curly ) # Headname{T,V} is expression with head :curly
            sj_func_name = sj_func_name0.args[1]       # Headname
            new_func_name = Symbol("do_", sj_func_name) # Headname --> do_Headname
            sj_func_name0.args[1] = new_func_name      # Headname{T,V} -> do_Headname{T,V}
        else
            symerror("doap: Expecting curly braces. Can't interpret ", sj_func_name0)
        end
    else                                            # got Headname(x,y)
        sj_func_name = sj_func_name0
        new_func_name = Symbol("do_", sj_func_name) # do_Headname
        signature[1] = new_func_name                # Headname --> do_Headname
    end
#    local quote_sj_func_name
    if isa(sj_func_name, Symbol)
        quote_sj_func_name = QuoteNode(sj_func_name)         # :Headname from signature like Headname(args...)
    elseif isa(sj_func_name, Expr)
        quote_sj_func_name = QuoteNode(sj_func_name.args[1]) # :Headname from signature like Headname{T,V}(args...)
    else
        symerror("doap: Can't interpret ", sj_func_name)
    end
    mxarg = :( mx::Mxpr{$quote_sj_func_name}  )             # mx::Mxpr{:Headname}
    nind = 2 # kws appear last in the argument list in Julia syntax. But, they are moved to the front in the AST
    if length(signature) > 1  # So, we have to detect this.
        if isa(signature[2],Expr) && signature[2].head == :parameters
            nind = 3
        end
    end
    insert!(signature, nind, mxarg)                              # insert mx::Mxpr{:Headname} as the first argument in signature
    :(($(esc(func))))                                        # return the rewritten function
end

macro doap(ex)
    dict = MacroTools.splitdef(ex)
    quotename = QuoteNode(dict[:name])
    dict[:name] = Symbol("do_", dict[:name])
    pushfirst!(dict[:args], :(mx::Mxpr))
    # The following broke mysteriously, with error message "dict undefined" in combinedef.
    # So, we follow MacroTools docs and construct the function by hand.
    # This is probably a Julia 1.7-dev bug. It may be fixed soon.
#    newfunc = MacroTools.combinedef(dict)
    rtype = get(dict, :rtype, :Any)
    newfunc = :(function $(dict[:name])($(dict[:args]...);
                              $(dict[:kwargs]...))::$rtype where {$(dict[:whereparams]...)}
      $(dict[:body].args...)
      end)
    string(dict[:name]) in HEAD_DISPATCHED && return esc(headdispatch_def(newfunc))
    return :(($(esc(newfunc))))
end

### Default apprule

# This is for a head that is (almost always) not a "system" symbol, but rather user defined.
apprules(x) = x

# Apply the builtin rule for the head of `mx`, if there is one. A head that is not a symbol
# goes to `do_GenHead`. Keep `apply_builtin` a function with one method: a `@nospecialize`
# method next to another one (as `apprules(x)`) makes every call dispatch slowly (about
# 165 ns instead of 15, Julia 1.13).
function apply_builtin(@nospecialize(mx::Mxpr))
    h = mx.head
    h isa Symbol || return do_GenHead(mx, h)     # only Mxpr{GenHead} has a non-symbol head
    f = get(BUILTIN_RULES, h, nothing)
    f === nothing ? mx : f(mx)
end
apprules(mx::Mxpr) = apply_builtin(mx)

#### Currying

@doc """
For example

```
symata 1> op = Map(f)
Out(1) = Map(f)
symata 2> op([x,y,z])
Out(2) = [f(x),f(y),f(z)]
```

"Currying" was added to Mma in 2014
""" currying

@headdispatch do_GenHead(mx,h) = mx

# Head is a Julia function. Apply it to the arguments
# We use invokelatest always, which is very slow.
# NOTE: In the case of Functions, mx.head == f
# So, f is redundant.
@headdispatch function do_GenHead(mx, f::Function)
    return Base.invokelatest(mx.head, margs(mx)...)
#    return (mx.head)(margs(mx)...)  # causes function too new error
end

# For version v0.5
# do_GenHead(mx,f::Function) = f(margs(mx)...)
# Assume operator version of an Symata "function". Eg, Map
# Map(q)([1,2,3])
# But, not all functions use the first operator. Eg for MatchQ it is the second.
# function do_GenHead(mx,head::Mxpr)
#     mxpr(mhead(head),margs(head)...,copy(margs(mx))...)
# end

# `do_X(mx, arg1) = mx`, through @headdispatch if do_X is in HEAD_DISPATCHED.
function _curry_default(doname)
    def = :(($doname)(mx, arg1) = mx)
    string(doname) in HEAD_DISPATCHED ? headdispatch_def(def) : def
end

macro curry_first(fname)
    doname = Symbol("do_", string(fname))
    qname = QuoteNode(fname)
    esc(quote
        $(_curry_default(doname))
        @headdispatch function do_GenHead(mx,head::Mxpr{$(qname)})
            mxpr(mhead(head),margs(head)...,copy(margs(mx))...)
        end
    end)
end

macro curry_second(fname)
    doname = Symbol("do_", string(fname))
    qname = QuoteNode(fname)
    esc(quote
        $(_curry_default(doname))
        @headdispatch function do_GenHead(mx,head::Mxpr{$(qname)})
            args = copy(margs(mx))
            mxpr(mhead(head),args[1],margs(head)...,args[2:end]...)
        end
    end)
end

macro curry_last(fname)
    doname = Symbol("do_", string(fname))
    qname = QuoteNode(fname)
    esc(quote
        $(_curry_default(doname))
        @headdispatch function do_GenHead(mx,head::Mxpr{$(qname)})
            mxpr(mhead(head),copy(margs(mx))...,margs(head)...)
        end
    end)
end

macro curry_split(fname)
    doname = Symbol("do_", string(fname))
    qname = QuoteNode(fname)
    esc(quote
        $(_curry_default(doname))
        @headdispatch function do_GenHead(mx,head::Mxpr{$(qname)})
            mxpr(mhead(head),margs(head)[1],copy(margs(mx))...,margs(head)[2])
        end
    end)
end
