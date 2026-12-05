function is_isymata_mode()
    Symata.is_loaded_IJulia() && _is_isymata_mode()
end

## `set_jupyter_input_prompt_color` is not very useful now because
## it changes the color for the entire notebook, rather than the current
## cell.
"""
    set_jupyter_input_prompt_color(c)

Set the color of the Jupyter prompt.
"""
function set_jupyter_input_prompt_color(c)
    display("text/javascript",string("\$(\"div.input_prompt\").css({\"color\": \"", c, "\"})"))
end

"""
    isymata()

Enter Symata mode from within Jupyter (IPython).
From within Symata, `Julia()` exits Symata
and returns to Julia mode.
"""
function isymata()
    if Symata.isymata_inited()
        set_isymata_mode()
    else
        init_isymata()
        Symata.isymata_inited() && set_isymata_mode()
    end
#    set_jupyter_input_prompt_color("blue") # This now applies to all cells. So we can't switch between
    nothing
end

"""
    init_isymata()

Check that we are running in a Jupyter kernel. If so, install IJulia message handlers
that run cells as Symata in Symata mode. See `isymata`.
"""
function init_isymata()
    if ! in_jupyter_kernel()
        @warn("Not running in a Jupyter kernel. `isymata()` works only in Jupyter.")
        return
    end
    if ! isdefined(ijulia(), :Kernel)
        @warn("Symata mode in Jupyter requires IJulia 1.30 or later. Update IJulia.")
        return
    end
    try
        Symata.populate_builtins()
        install_handlers()
        Symata._set_historylength(10)  # IJulia stores history, as well.
        Core.eval(Symata, :(do_we_print_Out_label = false)) # prevents symataevaluate from printing results.
    catch e
        @warn("Initializing isymata failed")
        rethrow(e)
    end
    Symata.isymata_inited(true)
    Symata.setkerneloptions(:output_style, :JupyterForm) # this is only set when initing. The user can change it
    return nothing
end

function symata_format_output(ex)
    if Symata.isymata_mma_mode()
        if Symata.using_ijulia_output()
            newex = Symata.mxpr(:TeXForm, ex)
            return try
                str = Symata.symata_expr_to_mma_string(newex)
                Symata.MyLaTeXString("\$\$ " * str *  " \$\$")
            catch
                @warn("Unable to format expression in Mathematic syntax.")
                Symata.using_ijulia_output() ? Symata.latex_display(Symata.wrapout(ex)) : Symata.wrapout(ex)
            end
        else
            # SymataSyntax.MmaOutString(symata_expr_to_mma_string(ex))
        end
    else
        return Symata.using_ijulia_output() ? Symata.latex_display(Symata.wrapout(ex)) : Symata.wrapout(ex)
    end
end
