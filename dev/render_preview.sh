#!/bin/bash
# Approximate page-count preview where LaTeX isn't available: knit to
# Markdown, convert with pandoc to Typst (11pt, 0.85in margins, US letter),
# compile with typst. The real report is knitted to PDF with LaTeX.
set -e
cd "$(dirname "$0")/.."
R=/home/claude/env/mamba/envs/r625/bin
$R/Rscript -e 'rmarkdown::render("report/report.Rmd", output_format = rmarkdown::md_document(variant = "markdown", preserve_yaml = FALSE), output_file = "preview.md", output_dir = "dev", quiet = TRUE)'
python3 - <<'PY'
import re
s = open('dev/preview.md').read()
s = re.sub(r'`<img src="([^"]+)" alt="([^"]*)" width="([^"]+)" />`\{=html\}', r'![\2](\1){width=\3}', s)
open('dev/preview.md', 'w').write(s)
PY
cat > dev/preview_template.typ <<'TYP'
#set page(paper: "us-letter", margin: 0.85in)
#set text(size: 11pt)
#set par(justify: true)
#set heading(numbering: "1.")
$body$
TYP
$R/pandoc dev/preview.md -t typst --template dev/preview_template.typ -o dev/preview.typ
python3 -c "import typst; typst.compile('dev/preview.typ', output='dev/preview.pdf', root='.')"
python3 -c "import pypdf; print('pages:', len(pypdf.PdfReader('dev/preview.pdf').pages))" 2>/dev/null || echo "(install pypdf for page count)"
