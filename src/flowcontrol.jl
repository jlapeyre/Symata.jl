# For, While, Do, If, CompoundExpression

# FIXME.  We should use dynamically scoped local variables for Do.
# Block is automatically used to localize values of iterators in iteration constructs such as Do, Sum, and Table
# Hmmm. looks like I noted this a long time ago in the doc for Do.

# Break() and Continue() set FLOW (exceptions.jl). A loop evaluates its body with loopeval,
# which handles them. The handling is dynamic, as in Mma: a Break() in a function called from
# the body of a loop exits the loop.

struct LoopBreak end
struct LoopContinue end
const BREAK = LoopBreak()
const CONTINUE = LoopContinue()

"""
    loopeval(body)

evaluate the body of a loop. Return `CONTINUE` after a `Continue()`, and `BREAK` after a `Break()`
or a `Throw`. The loop stops on `BREAK`. A `Break` or `Continue` is cleared; a `Throw` is left
set for an enclosing `Catch`.
"""
function loopeval(body)
    res = doeval(body)
    k = FLOW.kind
    k === FLOW_NONE && return res
    k === FLOW_THROW && return BREAK
    clear_flow()
    return k === FLOW_BREAK ? BREAK : CONTINUE
end

# Get Return(x), we return Return(x), rather than x.
macro checkthrowreturn(mx)
    esc(:(is_Mxpr($mx, :Return) && return $mx))
end

# Get Return(x), we return x, or Null
macro checkreturn(mx)
    esc(:(is_Mxpr($mx, :Return) && return unwrap_return($mx)))
end

"""
    unwrap_return(mx)

return `x` for `Return(x)` and `Null` for `Return()`. `Return` is a value, not an exception:
it is unwrapped where a user rule's result is evaluated (`infseval`), at `Function` application,
at the end of a `Module`, and in `Do`. `For`, `While` and `CompoundExpression` return it as is.
"""
unwrap_return(mx::Mxpr) = length(mx) == 0 ? Null : mx[1]

### For

@mkapprule For :nargs => 3:4

@sjdoc For """
    For(start, test, incr, body)

performs a "for" loop.

For example, `For(i=1, i<=3,  Increment(i) , Println(i))`.

The variable `i` is not local to the `For` loop.

Using `Increment(i)` is currently much faster than `i = i + 1` (but what about `i += 1` ?)
"""

# This is pretty fast: For(i=1, i<1000, Increment(i))
# Note using 10^3 is much slower. Mma3.0 also is slower with 10^3

function do_For(mx::Mxpr, start, test, incr)
    doeval(start)
    while doeval(test) == true
        res = loopeval(incr)
        res === BREAK && break
    end
    return Null
end

function do_For(mx::Mxpr, start, test, incr, body)
    doeval(start)
    while doeval(test) == true
        res = loopeval(body)
        res === BREAK && break
        @checkthrowreturn(res)
        doeval(incr)
    end
    return Null
end

### If

@mkapprule If

@sjdoc If """
    If(test, tbranch, fbranch)

evaluate test and if the result is `True`, evaluate `tbranch`, otherwise `fbranch`.

    If(test, tbranch)

return `Null` if `test` does not evaluate to `True`.

    If(test, tbranch, fbranch, ubranch)

evaluate `ubranch` if the truth value of `test` cannot be determined.
"""

do_If(mxpr::Mxpr, test, tbranch) =  doeval(test) == true ? doeval(tbranch) : Null

function do_If(mxpr::Mxpr, test, tbranch, fbranch)
    tres = doeval(test)
    return tres == true ? doeval(tbranch) : tres == false ? doeval(fbranch) : mxpr
end

function do_If(mxpr::Mxpr, test, tbranch, fbranch, ubranch)
    tres = doeval(test)
    return tres == true ? doeval(tbranch) : tres == false ? doeval(fbranch) : doeval(ubranch)
end

### Switch

@sjdoc Switch """
    Switch(expr, form1, value1, form2, value2, ...)

evaluate `expr`, then return the evaluated `value` following the first `form` that matches it.
If no `form` matches, the `Switch` is left unevaluated.
"""

@mkapprule Switch

function do_Switch(mx::Mxpr, x, rest...)
    iseven(length(rest)) || return mx
    for i in 1:2:length(rest)
        cmatch(x, compile_pattern(rest[i])) && return doeval(rest[i + 1])
    end
    mx
end

### Which

@sjdoc Which """
    Which(test1, value1, test2, value2, ...)

evaluate the tests in turn and return the evaluated `value` following the first test that gives
`True`. Return `Null` if every test gives `False`. If a test gives neither, return `Which` of
that test and the pairs that follow it.
"""

@mkapprule Which :nodefault => true

function do_Which(mx::Mxpr, args...)
    iseven(length(args)) || return mx
    for i in 1:2:length(args)
        t = doeval(args[i])
        t == true && return doeval(args[i + 1])
        t == false && continue
        return mxpr(:Which, t, args[i+1:end]...)
    end
    Null
end

### While

@sjdoc While """
    While(test, body)

evaluates `test` then `body` in a loop until `test` does not return `True`.
"""

@mkapprule While :nargs => 1:2

# TODO: Check for return and continue here too
function do_While(mx::Mxpr, test)
    while true
        res = loopeval(test)
        res === BREAK && break
        res === CONTINUE && continue
        res == true || break
    end
    return Null
end

function do_While(mx::Mxpr, test, body)
    while doeval(test) == true
        res = loopeval(body)
        res === BREAK && break
        @checkthrowreturn(res)
    end
    return Null
end

### Break

@sjdoc Break """
    Break()

exit the nearest enclosing `For`, `While`, or `Do` loop.
"""

@mkapprule Break

function do_Break(mx::Mxpr)
    set_flow(FLOW_BREAK)
    return Null
end

#### Return

@sjdoc Return """
    Return(x)

return `x` from the nearest enclosing block.

    Return()

return `Null`.

`Return(x)` in the body of a function defined by a rule (`f(x_) := ...`), a `Function`, or a
`Module` returns `x` from it. `Return(x)` in `Do` returns `x` from the `Do`. `For`, `While` and
`CompoundExpression` stop and return `Return(x)`, which passes it to the enclosing construct.
`Return` inside `Map`, `Table` or another builtin does not exit an enclosing function.
"""

### Continue

@sjdoc Continue """
    Continue()

begin the next iteration of the enclosing loop without evaluating any remaining
expressions in the body.
"""

@mkapprule Continue

function do_Continue(mx::Mxpr)
    set_flow(FLOW_CONTINUE)
    return Null
end

### Do

@sjdoc Do """
    Do(expr, [imax])

evaluate `expr` `imax` times.

    Do(expr, [i, imax])

evaluate `expr` `imax` times with `i` localized and taking values from `1` through
`imax` in increments of `1`.

    Do(expr, [i, imin, imax])

evaluate `expr` with `i` taking values from `imin` to `imax` with increment `1`.
`imin` and `imax` may be symbolic.

    Do(expr, [i, imin, imax, di])

evaluate `expr` with `i` taking values from `imin` to `imax` with increment `di`.
`imin`, `imax`, and `di` may be symbolic.

    Do(expr, [i, [i1, i2, ...])

evaluate `expr` with `i` taking values `i1, i2, ...`.

The value of `i` is set dynamically, as in `Block` and `Table`: functions called from `expr`
see it. Its previous value is restored afterwards.

    Do(expr, iter1, iter2, ...)

evaluate `expr` in nested loops, `iter1` outermost.
"""

@builtin function apprules(mx::Mxpr{:Do})
    expr = mx[1]
    # Do(expr, it1, it2, ...) is Do(Do(expr, it2, ...), it1)
    length(mx) > 2 && (expr = mxpr(:Do, expr, margs(mx)[3:end]...))
    iter = make_sjiter(mx[2])
    do_doloop(expr, iter)
end

function do_doloop(expr, iter::SJIter1)
    do_doloop_kern(expr, iter.imax)
end

# TODO: prbly don't need to use kernel
function do_doloop_kern(expr, imax)
    start = one(imax)
    for i in start:imax
        res = loopeval(expr)
        res === BREAK && break
        @checkreturn(res)
    end
    Null
end

# Do with an iterator variable. As in Mma and `Table`, the scope is dynamic, as in `Block`: the
# variable is assigned each value, and its value is restored afterwards. Functions called from
# the body see the value.
function do_doloop(expr, iter)
    isym = iter.i
    saved = symval(isym)
    try
        return doloop(deepcopy(expr), isym, iter)
    finally
        setsymval(isym, saved)
    end
end

function doloop(ex, isym, iter::SJIter2)
    for i in 1:iter.imax  # mma makes i an Int no matter the type of iter.imax
        setsymata(isym, i)
        res = loopeval(ex)
        res === BREAK && break
        @checkreturn(res)
    end
    Null
end

function doloop(ex, isym, iter::SJIter3{T,V}) where {T<:Real,V<:Real}
    for i in iter.imin:iter.imax  # mma makes i type of one of these
        setsymval(isym, i)
        res = loopeval(ex)
        res === BREAK && break
        @checkreturn(res)
    end
    Null
end

# fields of iter may be symbolic
function doloop(ex, isym, iter::SJIter3)
    setsymval(isym, iter.imin)
    for i in 1:(iter.num_iters)
        res = loopeval(ex)
        res === BREAK && break
        @checkreturn(res)
        setsymval(isym, doeval(mxpr(:Plus, isym, 1)))
    end
    Null
end

function doloop(ex, isym, iter::SJIter4{T,V,W}) where {T<:Real, V<:Real, W<:Real}
    vals = (T <: AbstractFloat || W <: AbstractFloat) ? float_iter_values(iter.imin, iter.di, iter.num_iters) :
        (iter.imin):(iter.di):(iter.imax)
    for i in vals
        setsymval(isym, i)
        res = loopeval(ex)
        res === BREAK && break
        @checkreturn(res)
    end
    Null
end

# fields of iter may be symbolic
function doloop(ex, isym, iter::SJIter4)
    setsymval(isym, iter.imin)
    for i in 1:(iter.num_iters)
        res = loopeval(ex)
        res === BREAK && break
        @checkreturn(res)
        setsymval(isym, doeval(mplus(isym, iter.di)))
    end
    Null
end

function doloop(ex, isym, iter::SJIterList)
    for i in 1:(length(iter.list))
        setsymval(isym, iter.list[i])
        res = loopeval(ex)
        res === BREAK && break
        @checkreturn(res)
    end
    Null
end

### CompoundExpression

@sjdoc CompoundExpression """
    CompoundExpression(expr1, expr2, ...) or (expr1, expr2, ...)

evaluate each expression in turn and return the result of only the final evaluation.
"""
@builtin function apprules(mx::Mxpr{:CompoundExpression})
    local res
    @inbounds for i in 1:length(mx)
        res = doeval(mx[i])
        is_unwinding() && return res
        @checkthrowreturn(res)
    end
    res
end

### Warn

@sjdoc Warn """
    Warn(args...)

print the arguments as a Julia warning and return `Null`.
"""

@mkapprule Warn :nodefault => true

@doap Warn(args...) = @symwarn(args...)

### Throw

@sjdoc Throw """
    Throw(value)

stop evaluation and return `value` from the nearest enclosing `Catch(expr)`.

    Throw(value, tag)

stop evaluation and return `value` from the nearest enclosing `Catch(expr, form)` for which
`tag` matches `form`.

A `Throw` that is not caught is reported, and the input evaluates to `Hold(Throw(value))`.
"""

@mkapprule Throw :nargs => 1:2

@doap function Throw(x)
    set_flow(FLOW_THROW, x)
    return mx
end

@doap function Throw(x, tag)
    set_flow(FLOW_THROW, x, tag, true)
    return mx
end

### Reap, Sow

@sjdoc Sow """
    Sow(e)

give `e` to the innermost enclosing `Reap`, and return `e`.

    Sow(e, tag)

give `e` to the innermost enclosing `Reap` whose pattern matches `tag`. If `tag` is a list,
sow `e` with each tag in the list.
"""

@sjdoc Reap """
    Reap(expr)

evaluate `expr` and return `[result, [list1, list2, ...]]`, where `list1`, ... hold the values
sown by `Sow` during the evaluation, one list for each tag, in the order the tags were first used.

    Reap(expr, patt)

collect only values sown with tags matching `patt`. Others go to an enclosing `Reap`.

    Reap(expr, patt, f)

return `[result, [f(tag1, list1), ...]]`.
"""

mutable struct ReapFrame
    patt::Any               # compiled pattern for the tags
    tags::Vector{Any}
    vals::Vector{Vector{Any}}
end

const REAP_STACK = ReapFrame[]

@mkapprule Reap :nargs => 1:3
@mkapprule Sow :nargs => 1:2

@doap Reap(expr) = reap(expr, compile_pattern(mxpr(:Blank)), nothing)
@doap Reap(expr, patt) = reap(expr, compile_pattern(patt), nothing)
@doap Reap(expr, patt, f) = reap(expr, compile_pattern(patt), f)

function reap(expr, jp, f)
    frame = ReapFrame(jp, Any[], Vector{Any}[])
    push!(REAP_STACK, frame)
    local res
    try
        res = doeval(expr)
    finally
        pop!(REAP_STACK)
    end
    lists = newargs()
    for (tag, vals) in zip(frame.tags, frame.vals)
        lst = MListA(vals)
        push!(lists, f === nothing ? lst : mxpr(f, tag, lst))
    end
    MList(res, MListA(lists))
end

@doap Sow(e) = sow(e, :None)
@doap function Sow(e, tag)
    if is_Mxpr(tag, :List)
        foreach(t -> sow(e, t), margs(tag))
    else
        sow(e, tag)
    end
    e
end

function sow(e, tag)
    for k in length(REAP_STACK):-1:1
        frame = REAP_STACK[k]
        cmatch(tag, frame.patt) || continue
        i = findfirst(t -> sameq(t, tag), frame.tags)
        if i === nothing
            push!(frame.tags, tag)
            push!(frame.vals, Any[e])
        else
            push!(frame.vals[i], e)
        end
        break
    end
    e
end

### Catch

@sjdoc Catch """
    Catch(expr)

evaluate `expr` and return its value, or the value of the first `Throw(value)` in the evaluation.

    Catch(expr, form)

evaluate `expr` and return its value, or the value of the first `Throw(value, tag)` for which
`tag` matches the pattern `form`. Throws not matched pass through to an enclosing `Catch`.
"""

@mkapprule Catch :nargs => 1:2

@doap function Catch(x)
    res = doeval(x)
    if FLOW.kind === FLOW_THROW && ! FLOW.hastag
        v = FLOW.value
        clear_flow()
        return v
    end
    return res
end

@doap function Catch(x, form)
    res = doeval(x)
    if FLOW.kind === FLOW_THROW && FLOW.hastag
        st = save_flow()
        clear_flow()          # matching may evaluate (PatternTest, Condition)
        matchq(st[3], form) && return st[2]
        restore_flow(st)
    end
    return res
end
