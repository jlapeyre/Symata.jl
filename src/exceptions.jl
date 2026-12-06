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

# Throw, Break and Continue do not use Julia exceptions: a Julia throw records a backtrace and
# costs about 10 µs, too much for Continue in a loop. Instead they set FLOW, and evaluation
# returns normally ("unwinds") until a Catch or loop handles it:
# - infseval returns its input while FLOW is set, so any builtin that evaluates subexpressions
#   gets them back quickly and unevaluated; its result is discarded.
# - meval_arguments stops evaluating arguments, and meval applies no rules.
# - Catch and loops read the thrown value or the kind from FLOW, not from the result.
# - The top level (doeval_toplevel) reports an unhandled one and clears it.
# Return is a value, not a FLOW kind: see unwrap_return.

const FLOW_NONE = 0x00
const FLOW_THROW = 0x01
const FLOW_BREAK = 0x02
const FLOW_CONTINUE = 0x03

mutable struct FlowState
    kind::UInt8
    value::Any      # Throw(value, tag)
    tag::Any
    hastag::Bool
end

const FLOW = FlowState(FLOW_NONE, nothing, nothing, false)

@inline is_unwinding() = FLOW.kind !== FLOW_NONE

function clear_flow()
    FLOW.kind = FLOW_NONE
    FLOW.value = nothing
    FLOW.tag = nothing
    FLOW.hastag = false
    return nothing
end

function set_flow(kind::UInt8, value = nothing, tag = nothing, hastag::Bool = false)
    FLOW.kind = kind
    FLOW.value = value
    FLOW.tag = tag
    FLOW.hastag = hastag
    return nothing
end

save_flow() = (FLOW.kind, FLOW.value, FLOW.tag, FLOW.hastag)
restore_flow(st) = set_flow(st...)

# The expression for the current FLOW, for reporting it when it is not handled.
function flow_expression()
    k = FLOW.kind
    k === FLOW_THROW && return FLOW.hastag ? mxpr(:Throw, FLOW.value, FLOW.tag) : mxpr(:Throw, FLOW.value)
    k === FLOW_BREAK && return mxpr(:Break)
    k === FLOW_CONTINUE && return mxpr(:Continue)
    return Null
end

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
