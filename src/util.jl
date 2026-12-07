"""
    print_with_function_to_string(printfunc, xs...; env=nothing)

print each of `xs` to a string with `printfunc(io, x)`. If `env` is given, print to `IOContext(io, env)`.
"""
function print_with_function_to_string(printfunc::Function, xs...; env=nothing)
    s = IOBuffer()
    io = env === nothing ? s : IOContext(s, env)
    foreach(x -> printfunc(io, x), xs)
    return String(take!(s))
end

