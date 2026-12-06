# Build the benchmark log tables from the results in dev/bench (see scripts/bench_history.sh).
#
#   julia scripts/bench_history_table.jl dev/bench > dev/bench_log.md
#   julia scripts/bench_history_table.jl dev/bench rel [base] > dev/bench_log_rel.md
#
# One column per run, in the order of the commit times. The default table gives times in µs;
# a wrong answer is marked "(wrong)", an error "error"; the last column is the ratio of the
# newest run to the oldest, for cases that are ok in both.
#
# `rel` gives the time of the baseline run (default: the oldest), then every other run as a
# percentage of it. A percentage is bold when the time is more than SLOWER (10%) above the
# best earlier time with a right answer, so that a slowdown stays visible after later runs
# recover part of it. The columns are padded so that the Markdown reads as plain text too.

const SLOWER = 1.10

dir = ARGS[1]
mode = length(ARGS) >= 2 ? ARGS[2] : "abs"
mode in ("abs", "rel") || error("mode must be abs or rel, not $mode")

function readinfo(f)
    d = Dict{String,String}()
    for l in eachline(f)
        k, v = split(l, ' '; limit = 2)
        d[k] = v
    end
    d
end

labels = [splitext(f)[1] for f in readdir(dir) if endswith(f, ".tsv")]
infos = Dict(l => readinfo(joinpath(dir, l * ".info")) for l in labels)
sort!(labels; by = l -> parse(Int, infos[l]["time"]))
base = length(ARGS) >= 3 ? ARGS[3] : first(labels)
base in labels || error("no run $base")

rows = Tuple{String,String}[]         # (group, expression), in the order of the newest run
res = Dict{Tuple{String,String,String},Tuple{Float64,String}}()   # (label, group, expr) => (µs, status)
for l in labels
    for line in eachline(joinpath(dir, l * ".tsv"))
        g, e, t, s = split(line, '\t')
        key = (String(g), String(e))
        key in rows || push!(rows, key)
        res[(l, key...)] = (parse(Float64, t), String(s))
    end
end

# Text of a Markdown table with the columns padded to equal width. align: 'l' or 'r'.
function mdtable(header, body, align)
    w = [maximum(textwidth, [header[j]; [r[j] for r in body]]) for j in eachindex(header)]
    pad(s, j) = align[j] == 'r' ? lpad(s, w[j]) : rpad(s, w[j])
    line(cells) = "| " * join([pad(c, j) for (j, c) in enumerate(cells)], " | ") * " |"
    sep = "|" * join([align[j] == 'r' ? repeat("-", w[j] + 1) * ":" : repeat("-", w[j] + 2) for j in eachindex(w)], "|") * "|"
    join([line(header); sep; [line(r) for r in body]], "\n")
end

esc(s) = replace(s, "|" => "\\|")
code(s) = occursin('`', s) ? "`` " * esc(s) * " ``" : "`" * esc(s) * "`"

# "Merge branch 'name': text" -> "name: text". Other subjects are kept as they are.
shortsubject(s) = replace(s, r"^Merge branch '([^']*)'" => s"\1")

function runstable()
    body = [[l, infos[l]["commit"], infos[l]["date"], infos[l]["julia"], esc(shortsubject(infos[l]["subject"]))] for l in labels]
    mdtable(["Run", "Commit", "Date", "Julia", "Description"], body, "lllll")
end

# Absolute times, µs.

numstr(t) = string(round(t; digits = 1))

function abscell(l, k)
    haskey(res, (l, k...)) || return ""
    t, s = res[(l, k...)]
    s == "ok" ? numstr(t) : s == "wrong" ? "$(numstr(t)) (wrong)" : "error"
end

function ratio(k)
    a, b = first(labels), last(labels)
    (haskey(res, (a, k...)) && haskey(res, (b, k...))) || return ""
    (ta, sa), (tb, sb) = res[(a, k...)], res[(b, k...)]
    (sa == "ok" && sb == "ok") || return ""
    string(round(tb / ta; digits = 2))
end

function abstable()
    header = ["Group", "Expression", labels..., "$(last(labels)) / $(first(labels))"]
    body = [[k[1], code(k[2]), [abscell(l, k) for l in labels]..., ratio(k)] for k in rows]
    mdtable(header, body, "ll" * repeat("r", length(labels) + 1))
end

# Relative to the baseline run.

function timestr(us)
    x, unit = us < 1000 ? (us, "µs") : us < 1e6 ? (us / 1e3, "ms") : (us / 1e6, "s")
    x = round(x; sigdigits = 3)
    string(x >= 100 ? round(Int, x) : x, " ", unit)
end

function reltable()
    others = filter(!=(base), labels)
    header = ["Group", "Expression", "$base time", others...]
    body = Vector{String}[]
    for k in rows
        haskey(res, (base, k...)) || continue
        tb, sb = res[(base, k...)]
        row = [k[1], code(k[2]), sb == "error" ? "error" : timestr(tb) * (sb == "wrong" ? " †" : "")]
        best = sb == "ok" ? tb : Inf          # best earlier time with a right answer
        for l in labels
            l == base && continue
            if !haskey(res, (l, k...))
                push!(row, "")
                continue
            end
            t, s = res[(l, k...)]
            if s == "error" || sb == "error"
                push!(row, s == "error" ? "error" : "")
                continue
            end
            p = string(round(Int, 100 * t / tb))
            s == "wrong" && (p *= " †")
            if s == "ok"
                t > SLOWER * best && (p = "**" * p * "**")
                best = min(best, t)
            end
            push!(row, p)
        end
        push!(body, row)
    end
    mdtable(header, body, "llr" * repeat("r", length(others)))
end

if mode == "abs"
    println("""# Benchmark log

    Generated by `scripts/bench_history.sh` from `dev/bench/`; do not edit by hand. Each column
    is a commit, timed with `scripts/bench_history.jl` (minimum over about 0.3 s, µs). "(wrong)":
    the commit gives a wrong answer for that case; "error": it fails. Timings vary by about 5%
    between runs. The last column is newest / oldest, for cases right in both. The same numbers
    relative to one run are in `dev/bench_log_rel.md`.
    """)
    println(runstable(), "\n")
    println(abstable())
else
    println("""# Benchmark log, relative to $base

    Generated by `scripts/bench_history.sh` from `dev/bench/`; do not edit by hand. The same
    data as `dev/bench_log.md`. The third column is the time of run $base; every other column
    is the time of that run as a percentage of it (100: the same; 50: twice as fast).
    **Bold**: more than $(round(Int, 100 * (SLOWER - 1)))% slower than the best earlier run with a right answer.
    †: wrong answer. Timings vary by about 5% between runs; `Map(x -> x + 1, ...)` by much more
    (garbage collection).
    """)
    println(runstable(), "\n")
    println(reltable())
end
