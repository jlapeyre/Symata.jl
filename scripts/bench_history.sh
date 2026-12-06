#!/bin/sh
# Run scripts/bench_history.jl on several commits and rebuild dev/bench_log.md.
#
#   scripts/bench_history.sh [-j julia] label:commit [label:commit ...]
#
# For example, after finishing a stage:
#
#   scripts/bench_history.sh D.2:HEAD
#
# Each commit is checked out in a temporary git worktree and loaded from a scratch Julia
# environment (BENCH_ENV, default $TMPDIR/symata-bench-env), so the repository's own Manifest
# is not touched. The benchmark script is always the one in the current working tree, so
# every commit runs the same cases. Results go to dev/bench/<label>.tsv, with the commit,
# date and Julia version in dev/bench/<label>.info; then dev/bench_log.md is rebuilt from all
# of them, with dev/bench_log_rel.md (relative to the oldest run) and, if pandoc is installed,
# HTML and PDF versions (scripts/bench_render.sh). Run on an otherwise idle machine: timings
# vary by about 5% between runs. Run it after merging the stage's branch (label:HEAD on
# master, or label:<merge commit>), so that the description is the merge commit's message.

set -e
JULIA=julia-1.13
if [ "$1" = "-j" ]; then JULIA=$2; shift 2; fi
REPO=$(git rev-parse --show-toplevel)
ENV=${BENCH_ENV:-${TMPDIR:-/tmp}/symata-bench-env}
WTBASE=$(mktemp -d)
mkdir -p "$ENV" "$REPO/dev/bench"

# The description of a stage: the message of the merge commit that brought `commit` into the
# current branch (the first one on the path from `commit` to HEAD), or the commit's own subject
# if it is a merge commit or has not been merged yet. The last commit of a branch often does not
# say what the branch did.
describe() {
    if [ -n "$(git -C "$REPO" rev-list --min-parents=2 --max-count=1 "$1^!")" ]; then
        git -C "$REPO" log -1 --format=%s "$1"
        return
    fi
    m=$(git -C "$REPO" rev-list --merges --ancestry-path --reverse "$1..HEAD" | head -1)
    if [ -n "$m" ]; then
        git -C "$REPO" log -1 --format=%s "$m"
    else
        echo "warning: $1 is not merged yet; using its own subject" >&2
        git -C "$REPO" log -1 --format=%s "$1"
    fi
}

for spec in "$@"; do
    label=${spec%%:*}
    commit=$(git -C "$REPO" rev-parse --short "${spec#*:}")
    wt="$WTBASE/$label"
    echo "== $label ($commit)"
    git -C "$REPO" worktree add -q --detach "$wt" "$commit"
    env -u JULIA_CONDAPKG_BACKEND $JULIA --startup-file=no --project="$ENV" \
        -e "using Pkg; Pkg.develop(path=\"$wt\")" > /dev/null 2>&1
    env -u JULIA_CONDAPKG_BACKEND $JULIA --startup-file=no --project="$ENV" \
        "$REPO/scripts/bench_history.jl" "$REPO/dev/bench/$label.tsv" 2>/dev/null
    {
        echo "commit $commit"
        echo "date $(git -C "$REPO" log -1 --format=%ad --date=short "$commit")"
        echo "time $(git -C "$REPO" log -1 --format=%ct "$commit")"
        echo "subject $(describe "$commit")"
        echo "julia $($JULIA --startup-file=no -e 'print(VERSION)')"
        echo "run $(date +%F)"
    } > "$REPO/dev/bench/$label.info"
    git -C "$REPO" worktree remove --force "$wt"
done
rmdir "$WTBASE" 2>/dev/null || true

$JULIA --startup-file=no "$REPO/scripts/bench_history_table.jl" "$REPO/dev/bench" > "$REPO/dev/bench_log.md"
$JULIA --startup-file=no "$REPO/scripts/bench_history_table.jl" "$REPO/dev/bench" rel > "$REPO/dev/bench_log_rel.md"
echo "wrote dev/bench_log.md dev/bench_log_rel.md"
if command -v pandoc > /dev/null; then "$REPO/scripts/bench_render.sh"; fi
