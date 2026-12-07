#!/bin/sh
# Render the benchmark log tables to HTML and PDF, next to the Markdown files.
#
#   scripts/bench_render.sh [file.md ...]      (default: dev/bench_log.md dev/bench_log_rel.md)
#
# Needs pandoc; the PDF also needs typst. The HTML page uses the full window width (pandoc's
# default page is 36em wide, too narrow for the tables). The PDF is landscape, in the font
# BENCH_FONT (default DejaVu Sans). Bold cells are red in both.

set -e
REPO=$(git rev-parse --show-toplevel)
[ $# -gt 0 ] || set -- "$REPO/dev/bench_log.md" "$REPO/dev/bench_log_rel.md"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/style.html" <<'EOF'
<style>
body { max-width: none; margin: 1em 2em; padding: 0; font-size: 15px; }
p { max-width: 50em; }
table { font-size: 14px; border-collapse: collapse; }
th, td { padding: 0.15em 0.6em; white-space: nowrap; }
tbody tr:nth-child(odd) { background: #f3f3f3; }
td strong { color: #b00000; }
code { font-size: 95%; }
</style>
EOF

# A minimal template. Pandoc's default puts each table in a centered block that does not break
# across pages, and so centers every cell; the sed below aligns the tables left.
cat > "$TMP/template.typ" <<'EOF'
#set page(flipped: true, margin: 1.2cm, numbering: "1")
#set text(font: "$mainfont$", size: 7.5pt)
#show raw: set text(size: 7.5pt)
#show strong: set text(fill: rgb("#b00000"))
#show heading: set text(size: 11pt)
#show heading: set block(below: 0.8em)
#show figure: set block(breakable: true)
#set table(stroke: 0.4pt + luma(170),
           fill: (x, y) => if y == 0 { luma(225) } else if calc.even(y) { luma(245) })
$body$
EOF

for md in "$@"; do
    base=${md%.md}
    title=$(sed -n '1s/^# //p' "$md")
    pandoc "$md" -s -o "$base.html" --metadata pagetitle="$title" -H "$TMP/style.html"
    echo "wrote $base.html"
    if command -v typst > /dev/null; then
        pandoc "$md" -t typst --wrap=none -s --template="$TMP/template.typ" \
            -V mainfont="${BENCH_FONT:-DejaVu Sans}" -o "$TMP/page.typ"
        sed -i -e 's/^align(center)\[#table(/align(left)[#table(/' \
            -e 's/^  inset: 6pt,/  inset: 3pt,/' "$TMP/page.typ"
        typst compile "$TMP/page.typ" "$base.pdf"
        echo "wrote $base.pdf"
    fi
done
