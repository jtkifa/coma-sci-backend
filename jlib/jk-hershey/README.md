# hershey-fonts-jk

The Hershey vector fonts for Common Lisp: the 32 original single-stroke
fonts (Roman, Italic, Script, Gothic, Greek, Cyrillic, Japanese, astrology,
mathematical and other symbols) and the AVHershey outline fonts, in a compact
binary format with their glyphs at Unicode code points, so text is ordinary
Unicode: `"αβγ"`, `"≤ ∑ ∫ ∂ ∝"`, `"☉ ♃ ♄"`.

The Hershey fonts are the fonts of PGPLOT and of many plotting programs since
the 1960s.

## Systems

- `hershey-fonts`: loads the fonts and walks their glyphs as lines and moves,
  for drawing with any graphics library. No dependencies.
- `cl-cairo-hershey-fonts` (in `cl-cairo-hershey-fonts/`): draws them in
  [cl-cairo2](https://github.com/rpav/cl-cairo2) as thread-safe Cairo user
  fonts. Used by [cl-cairoplot](https://github.com/jetmonk/cl-cairoplot).
- `hershey-fonts/ttf`: writes the stroke fonts as TrueType files, stroked or
  as zero-area single-line paths for plotters (the results are in
  `data/TTF/`).
- `hershey-fonts/convert`: rebuilds the binary fonts from the original data;
  only needed to change the fonts.
- `hershey-fonts/otf`: reads the AVHershey OpenType fonts (needs
  `cl-freetype2`).

## Installation

With [Quicklisp](https://www.quicklisp.org/):

```sh
cd ~/quicklisp/local-projects
git clone https://github.com/jetmonk/hershey-fonts-jk.git
```

```lisp
(ql:quickload "hershey-fonts")
(hershey-fonts:load-all-fonts)
(hershey-fonts:list-fonts)        ; "rowmans" "timesr" "greek" ...

;; draw "Hi" as lines: MOVE-FN and LINE-FN receive x and y
(hershey-fonts:map-string (hershey-fonts:get-font "rowmans") "Hi"
                          (lambda (x y) (format t "move ~a ~a~%" x y))
                          (lambda (x y) (format t "line ~a ~a~%" x y)))
```

## Fonts

`data/JHF/README.md` lists the stroke fonts and how their glyphs map to
Unicode. Fonts in Greek, Cyrillic, Japanese, astrology and the symbol fonts
`mathlow`, `mathupp` and `symbolic` have their glyphs at the real Unicode code
points; glyphs with none (large brackets, stroke pieces, pictures) are kept in
the Private Use Area at U+E000 + slot.

## License

The Lisp code is MIT licensed; see [LICENSE](LICENSE). The font data keeps
its own terms: the original Hershey data in `data/JHF/` (see the
acknowledgements in `data/JHF/README.md`), and the AVHershey fonts in
`data/OTF/` and `data/SFD/` under the license in `data/OTF/COPYING`.
