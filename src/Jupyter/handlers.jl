# Symata mode in Jupyter.
#
# We wrap two of IJulia's message handlers rather than replace them.
# In Symata mode,
#  * execute_request: the cell's code is stored, and IJulia is asked to run
#    `Symata.Jupyter.run_symata_cell()` instead. That function evaluates the stored
#    code as Symata and returns the formatted result.
#  * complete_request: completions come from Symata's completer.
#  * inspect_request (Shift-TAB): shows Symata's documentation for Symata symbols.
# In Julia mode, IJulia's own handlers run unchanged.
#
# This uses a few IJulia names that are not part of its documented API: the
# `handlers` dict, the handler signature `(socket, kernel, msg)`, and the helpers
# used to build a completion reply. These are present in IJulia 1.30 and later.

import REPL
import REPL.REPLCompletions

const _orig_handlers = Dict{String,Any}()
const _symata_mode = Ref(false)

# The code of the cell being executed, saved by the execute_request wrapper.
const _pending_cell = Ref{String}("")

# Symata's own record of cells run in Symata mode, indexed by the
# Jupyter execution count. Used by `In(n)` and `Out(n)`.
const cell_inputs = Dict{Int,String}()
const cell_outputs = Dict{Int,Any}()

set_isymata_mode() = (_symata_mode[] = true; nothing)
set_julia_mode() = (_symata_mode[] = false; nothing)
_is_isymata_mode() = _symata_mode[]

ijulia() = Main.IJulia

# True if we are running in a Jupyter kernel, not only with IJulia loaded.
in_jupyter_kernel() = isdefined(Main, :IJulia) && ijulia().inited

function install_handlers()
    handlers = ijulia().handlers
    if isempty(_orig_handlers)
        _orig_handlers["execute_request"] = handlers["execute_request"]
        _orig_handlers["complete_request"] = handlers["complete_request"]
        _orig_handlers["inspect_request"] = handlers["inspect_request"]
    end
    handlers["execute_request"] = symata_execute_request
    handlers["complete_request"] = symata_complete_request
    handlers["inspect_request"] = symata_inspect_request
    return nothing
end

function symata_execute_request(socket, kernel, msg)
    orig = _orig_handlers["execute_request"]
    _symata_mode[] || return orig(socket, kernel, msg)
    code = msg.content["code"]
    _pending_cell[] = code
    newcode = "Symata.Jupyter.run_symata_cell()"
    # IJulia suppresses the output if the code ends with a semicolon.
    REPL.ends_with_semicolon(code) && (newcode *= ";")
    msg.content["code"] = newcode
    result = orig(socket, kernel, msg)
    # Show the user's code, rather than ours, in IJulia's `In`.
    try
        n = ijulia().n
        haskey(kernel.In, n) && (kernel.In[n] = code)
    catch
    end
    return result
end

# Remove lines that contain only a comment.
_strip_comment_lines(code) = join(filter(line -> ! Symata.iscomment(line), split(code, '\n')), '\n')

"""
    run_symata_cell()

Evaluate the code of the current Jupyter cell as Symata and return the formatted result.
This is called by IJulia via the `execute_request` wrapper.
"""
function run_symata_cell()
    code = _pending_cell[]
    n = ijulia().n
    cell_inputs[n] = code
    stripped = strip(code)
    if startswith(stripped, '?')
        Symata.print_doc(strip(stripped[2:end]))
        return nothing
    end
    result = eval_symata_string(code)
    result === nothing && return nothing
    cell_outputs[n] = result
    return symata_format_output(result)
end

# Evaluate a string, possibly several lines, as Symata. Return the value of the last expression.
function eval_symata_string(code)
    code = _strip_comment_lines(code)
    all(isspace, code) && return nothing
    ex = Base.parse_input_line("begin\n" * Symata.sjpreprocess_string(code) * "\nend")
    isa(ex, Expr) && ex.head in (:error, :incomplete) && return Core.eval(Main, ex)
    return Core.eval(Main, Expr(:macrocall, GlobalRef(Symata, Symbol("@symfull")), LineNumberNode(1, :none), ex))
end

_completion_string(c::AbstractString) = String(c)
_completion_string(c) = REPLCompletions.completion_text(c)

function symata_complete_request(socket, kernel, msg)
    _symata_mode[] || return _orig_handlers["complete_request"](socket, kernel, msg)
    IJ = ijulia()
    code = msg.content["code"]
    cursor_chr = msg.content["cursor_pos"]
    cursorpos = min(IJ.chr2ind(msg, code, cursor_chr), lastindex(code))
    comps = String[]
    cursor_start = cursor_end = cursor_chr
    if ! all(isspace, code[1:cursorpos])
        try
            codestart = IJ.find_parsestart(code, cursorpos)
            comps_, positions, _ = Symata.symata_completions(code[codestart:end], cursorpos - codestart + 1)
            comps = unique!(map(_completion_string, comps_))
            positions = (first(positions) + codestart - 1):(last(positions) + codestart - 1)
            if ! isempty(comps)
                if isempty(positions)
                    cursor_start = cursor_end = IJ.ind2chr(msg, code, last(positions))
                else
                    cursor_start = IJ.ind2chr(msg, code, prevind(code, first(positions)))
                    cursor_end = IJ.ind2chr(msg, code, last(positions))
                end
            end
        catch e
            # Always reply. Otherwise the frontend waits for the reply.
            @debug "Symata completion failed" exception = e
            comps = String[]
            cursor_start = cursor_end = cursor_chr
        end
    end
    IJ.send_ipython(kernel.requests[], kernel,
                    IJ.msg_reply(msg, "complete_reply",
                                 Dict("status" => "ok",
                                      "matches" => comps,
                                      "metadata" => Dict(),
                                      "cursor_start" => cursor_start,
                                      "cursor_end" => cursor_end)))
    return nothing
end

# Shift-TAB. Show Symata's documentation if the symbol under the cursor has it.
# Otherwise use IJulia's handler, which shows Julia's documentation.
function symata_inspect_request(socket, kernel, msg)
    orig = _orig_handlers["inspect_request"]
    _symata_mode[] || return orig(socket, kernel, msg)
    IJ = ijulia()
    doc = try
        code = msg.content["code"]
        token = IJ.get_token(code, IJ.chr2ind(msg, code, msg.content["cursor_pos"]))
        sym = Symbol(token)
        isempty(token) ? nothing : (Symata.check_autoload(sym); get(Symata.SJDOCS, sym, nothing))
    catch
        nothing
    end
    doc === nothing && return orig(socket, kernel, msg)
    content = Dict("status" => "ok", "found" => true,
                   "data" => IJ.display_dict(doc), "metadata" => Dict())
    IJ.send_ipython(kernel.requests[], kernel, IJ.msg_reply(msg, "inspect_reply", content))
    return nothing
end
