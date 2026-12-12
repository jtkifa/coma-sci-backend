#!/bin/bash
# Build the manual: docs/wcs.md -> docs/wcs.html (one page with a table of
# contents) and docs/wcs.pdf.  The PDF uses Typst if it is installed,
# otherwise LuaLaTeX.
# --from=markdown-smart: keep "RA---TAN" and straight quotes as written
set -e
cd "$(dirname "$0")"
pandoc --from=markdown-smart wcs.md --to html5 --standalone --toc --toc-depth=2 \
       --css style.css --syntax-highlighting=pygments -o wcs.html
if command -v typst >/dev/null; then engine=typst; else engine=lualatex; fi
pandoc --from=markdown-smart wcs.md --toc --toc-depth=2 --pdf-engine=$engine \
       --syntax-highlighting=tango -o wcs.pdf
echo "Done: docs/wcs.html and docs/wcs.pdf ($engine)"
