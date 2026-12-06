#### RecursionLimitError

# Symata evaluates to a fixed point. This signals too many iterations of infseval
# or meval. The recursion limit is normally around 1000. We throw the exception
# and catch it in symataevaluate where the evaluation starts.

mutable struct RecursionLimitError <: Exception
    msg::AbstractString
    mx::Mxpr
end

# We don't have these working yet. We just use error for now
abstract type SymataParseErr <: Exception end

mutable struct NoTranslationError <: SymataParseErr
    head
    expr
end

# This is not working atm
Base.showerror(io::IO, e::NoTranslationError) =
    print(io, "extomx translation: no translation defined for Expr head: ", e.head, " in ", e.expr )

#### Control flow

# Throw, Break and Continue unwind the evaluation as Julia exceptions, so they pass through
# any builtin (Map, Table, Plus, ...) between them and the Catch or loop that handles them.
# Return is a value, not an exception: see unwrap_return.

"""
    ThrowException(value, tag, hastag)

`Throw(value)` or `Throw(value, tag)`. Caught by `Catch`; `Catch(expr)` catches only untagged throws,
`Catch(expr, form)` only tagged throws whose tag matches `form`.
"""
struct ThrowException <: Exception
    value::Any
    tag::Any
    hastag::Bool
end

struct BreakException <: Exception end
struct ContinueException <: Exception end

const BREAK = BreakException()
const CONTINUE = ContinueException()

is_flow_exception(e) = isa(e, ThrowException) || e === BREAK || e === CONTINUE

# The expression that a control-flow exception came from, for reporting it uncaught.
flow_expression(e::ThrowException) = e.hastag ? mxpr(:Throw, e.value, e.tag) : mxpr(:Throw, e.value)
flow_expression(e::BreakException) = mxpr(:Break)
flow_expression(e::ContinueException) = mxpr(:Continue)

Base.showerror(io::IO, e::Union{ThrowException,BreakException,ContinueException}) =
    print(io, "Symata: uncaught ", wrapout(flow_expression(e)))

#### Arg checking exceptions

# checkargscode is the interface called from rules for the various Heads

# We print a warning and proceed instead of throwing an exception.
# This is what Mma does.
# But, we still instantiate exceptions; we just print the error message.
# So, maybe we, or the user, can switch to using exceptions.

const NumWords = ["zero", "one", "two", "three", "four", "five", "six" ]

# This throws an error caught at the top level
#sjthrow(x) = throw(x)

# I think it is better to warn, as Mma does
function sjthrow(err)
    @symwarn(err.msg)
end


function num_args_string(n::Int)
    if n == 1
        "one argument"
    elseif n < length(NumWords)
        return NumWords[n+1] * " arguments"
    else
        return string(n) * " arguments"
    end
end

function num_args_are_string(n::Int)
    n == 1 ? num_args_string(n) * " is" :  num_args_string(n) * " are"
end

#### Argument check warnings

abstract type ArgCheckErr <: Exception end

mutable struct ExactNumArgsErr <: ArgCheckErr
    msg::AbstractString
end

function ExactNumArgsErr_string(head,ngot, nexpected)
    hstr = string(head)
    if length(hstr) > 7 && hstr[1:7] == "Symata."   # Strip the package qualification
        hstr = hstr[8:end]
    end
    msg = hstr * "::argx: " * hstr * " called with " * num_args_string(ngot) * "; " *
     num_args_are_string(nexpected) * " expected."
end

function ExactNumArgsErr(head,ngot, nexpected)
    msg = ExactNumArgsErr_string(head,ngot, nexpected)
    ExactNumArgsErr(msg)
end

function checkargscode(var, head, nargsspec::Int)
    head = string(:($head))
    return :( begin
                if length(margs($var)) != $nargsspec
                  sjthrow(ExactNumArgsErr($head, length(margs($var)), $nargsspec))
               end
              end )
end

##### RangeNumArgsErr

mutable struct RangeNumArgsErr <: ArgCheckErr
    msg::AbstractString
end

function RangeNumArgsErr_string(head,argrange,ngot)
    hstr = string(head)
    if length(hstr) > 7  && hstr[1:7] == "Symata."  # Strip the package qualification
        hstr = hstr[8:end]
    end
    msg = hstr * "::argb: " * hstr * " called with " * num_args_string(ngot) * "; " *
     "between " * string(argrange.start) * " and " * string(argrange.stop) * " are expected."
end

function RangeNumArgsErr(head,argrange,ngot)
    msg = RangeNumArgsErr_string(head,argrange,ngot)
    RangeNumArgsErr(msg)
end

# TODO. if length(nargsspec) == 2, use TwoNumArgsErr
function checkargscode(var, head, nargsspec::UnitRange)
    head = string(:($head))
    return :( begin
                if  length(margs($var))  < $(nargsspec.start) || length(margs($var)) > $(nargsspec.stop)
                  sjthrow(RangeNumArgsErr($head, $nargsspec, length(margs($var))))
               end
             end )
end


##### RangeNumArgsInfErr

mutable struct RangeNumArgsInfErr <: ArgCheckErr
    msg::AbstractString
end

function RangeNumArgsInfErr_string(head,argrange,ngot)
    hstr = string(head)
    if length(hstr) > 7  && hstr[1:7] == "Symata."  # Strip the package qualification
        hstr = hstr[8:end]
    end
    msg = hstr * "::argm: " * hstr * " called with " * num_args_string(ngot) * "; " *
     string(argrange.start) * " or more are expected."
end

function RangeNumArgsInfErr(head,argrange,ngot)
    msg = RangeNumArgsInfErr_string(head,argrange,ngot)
    RangeNumArgsInfErr(msg)
end

function checkargscode(var, head, nargsspec::UnitRangeInf)
    head = string(:($head))
    quote
        begin
            if  length(margs($var))  < $(nargsspec.start)
                sjthrow(RangeNumArgsInfErr($head, $nargsspec, length(margs($var))))
            end
        end
    end
end


###### TwoNumArgsErr

mutable struct TwoNumArgsErr <: ArgCheckErr
    msg::AbstractString
end

function TwoNumArgsErr_string(head,argrange::UnitRange,ngot)
    hstr = string(head)
    if length(hstr) > 7 && hstr[1:7] == "Symata."   # Strip the package qualification, Symata
        hstr = hstr[8:end]
    end
    msg = hstr * "::argt: " * hstr * " called with " * num_args_string(ngot) * "; " *
     string(argrange.start) * " or " * string(argrange.stop) * " arguments are expected."
end

function TwoNumArgsErr(head,argrange::UnitRange,ngot)
    msg = TwoNumArgsErr_string(head,argrange,ngot)
    TwoNumArgsErr(msg)
end

###### MoreNumArgsErr

mutable struct MoreNumArgsErr <: ArgCheckErr
    msg::AbstractString
end

function MoreNumArgsErr_string(head,argmin,ngot)
    hstr = string(head)
    if length(hstr) > 7 && hstr[1:7] == "Symata."    # Strip the package qualification, Symata
        hstr = hstr[8:end]
    end
    msg = hstr * "::argm: " * hstr * " called with " * num_args_string(ngot) * "; " *
     string(argmin) * " or more arguments are expected."
end

function MoreNumArgsErr(head,argrange,ngot)
    msg = MoreNumArgsErr_string(head,argrange,ngot)
    MoreNumArgsErr(msg)
end


function checkargscode1(var, head, nargsspec::UnitRangeInf)
    head = string(:($head))
    quote
        begin
            if  length(margs($(esc(var))))  < $(nargsspec.start)
                sjthrow(RangeNumArgsInfErr($head, $nargsspec, length(margs($var))))
            end
        end
    end
end


macro checknargs(var, head, nargsspec)
    code = checkargscode(var,head,nargsspec)
    :( $(esc(code)) )
end
