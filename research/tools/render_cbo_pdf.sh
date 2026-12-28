#!/usr/bin/env bash
#------------------------------------------------------------------------------
# research/tools/render_cbo_pdf.sh
#
# Renders one research Markdown document to a PDF laid out in the manner of a
# CBO report, for reading and marking up. The Markdown stays the source of
# truth (research/CONVENTIONS.md); the PDF is a dated render.
#
# Usage (repo root, Git Bash):
#   bash research/tools/render_cbo_pdf.sh <source.md> <out.pdf> "<title>" "<subtitle>"
#
# Needs pandoc and xelatex on PATH. Writes to a temporary name and moves it
# into place, so a PDF open in Acrobat fails at the move, not mid-render.
#------------------------------------------------------------------------------
set -euo pipefail

if [ "$#" -ne 4 ]; then
  echo 'usage: render_cbo_pdf.sh <source.md> <out.pdf> "<title>" "<subtitle>"' >&2
  exit 1
fi
source_md=$1
out_pdf=$2
title=$3
subtitle=$4

style_dir=research/tools/cbo_pdf
[ -f "$source_md" ] || { echo "no source at $source_md" >&2; exit 1; }
[ -f "$style_dir/cbo_style.tex" ] || { echo 'run from the repo root' >&2; exit 1; }

render_date=$(date '+%-d %B %Y')
commit=$(git rev-parse --short HEAD)
if [ -n "$(git status --porcelain -- "$source_md")" ]; then
  commit="$commit, with uncommitted changes"
fi

build_dir=$(mktemp -d)
trap 'rm -rf "$build_dir"' EXIT

cat > "$build_dir/meta.tex" <<EOF
\\newcommand{\\reporttitle}{$title}
\\newcommand{\\reportsubtitle}{$subtitle}
\\newcommand{\\reportdate}{$render_date}
\\newcommand{\\reporttag}{$title \\textbar{} Draft for review, $render_date}
EOF
cat > "$build_dir/cover.tex" <<EOF
\\reportcover
{\\sffamily\\footnotesize\\color{cboblue}Rendered $render_date from \\nolinkurl{$source_md} at commit $commit.\\par}
\\vspace{6pt}
EOF

pandoc "$source_md" \
  --from markdown-auto_identifiers \
  --pdf-engine xelatex \
  --lua-filter "$style_dir/inline_code.lua" \
  --include-in-header "$build_dir/meta.tex" \
  --include-in-header "$style_dir/cbo_style.tex" \
  --include-before-body "$build_dir/cover.tex" \
  --variable documentclass=article \
  --variable fontsize=11pt \
  --variable colorlinks=true \
  --output "$build_dir/render.pdf"

mkdir -p "$(dirname "$out_pdf")"
mv -f "$build_dir/render.pdf" "$out_pdf"
echo "wrote $out_pdf"
