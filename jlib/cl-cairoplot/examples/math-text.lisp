;;;; math-text.lisp — example math-text
;;;;
;;;; Math text: TeX between $ signs in any text (labels, legends, axis
;;;; titles), with fractions, radicals, accents, delimiters and matrices.  Each formula's source (drawn with *PARSE-MATH* off) is
;;;; next to how it is drawn; then a plot with math in its axis labels
;;;; and legend, *MATH-ITALIC*, and TEX.
;;;;
;;;; Uses: plot-text, *parse-math*, *math-italic*, tex, with-font,
;;;;       make-viewport, plot-polyline, draw-box, draw-legend, with-halo

(in-package :cl-cairoplot-examples)

(define-example math-text (d :aspect 1)
  "Math text, TeX between $ signs: scripts, Greek, symbols, fonts,
   spacing, fractions, radicals, accents, delimiters and matrices, in
   labels, axis titles and legends."
  (page-title d "Math text: TeX between $ signs")
  ;; source on the left (drawn literally), result on the right
  (loop for source in '("E = mc$^2$   H$_2$O   10$^{-3}$ W m$^{-2}$"
                        "$x_i^2 + y_{ij}^{3} = e^{-x^2}$"
                        "$M_{ref} - M_{image}$   $\\Delta_{MAG}$"
                        "$L_\\odot = 3.8\\times10^{26}$ W"
                        "$a \\leq b \\propto c$,  $\\lambda \\approx 5500\\,\\AA$"
                        "$\\frac{a+b}{2}$  $\\sqrt{x^2+y^2}$  $\\sqrt[3]{8}$"
                        "$\\hat{x}$  $\\bar{x}$  $\\vec{v}$  $\\overline{x+y}$"
                        "$\\left(\\frac{a}{b}\\right)^2$  $\\Big\\{x\\Big\\}$"
                        "$\\mathbf{bf}$ $\\mathtt{tt}$ $\\mathbb{R}$ $\\mathcal{L}$"
                        "$\\text{for all } x \\in \\Omega$   $10^{-x_i^{2}}$"
                        "costs \\$5,  or $5")
        for y downfrom 0.9 by 0.044
        do (let ((*parse-math* nil))
             (with-font (d :mono)
               (plot-text d 0.04 y source :coords :device :size 11 :valign :center)))
           (plot-text d 0.56 y source :coords :device :size 17 :valign :center))
  (plot-line d 0.04 0.43 0.96 0.43 :coords :device)
  ;; math in axis labels and a legend
  (let ((vp (make-viewport d 0.11 0.55 0.13 0.37 :window '(9 12 -2 1.6))))
    (loop for alpha in '(0.7 1.2)
          for color in '(:blue :red)
          do (multiple-value-bind (xs ys)
                 (samples (lambda (x) (+ 1 (* (- alpha) (- x 9)))) 9 12 10)
               (with-style (vp :color color :line-width 1.5)
                 (plot-polyline vp xs ys))))
    (draw-box vp :x-label "$\\log_{10} \\dfrac{\\nu}{\\mathrm{Hz}}$"
                 :y-label "$\\log_{10} F_\\nu$ (erg s$^{-1}$ cm$^{-2}$ Hz$^{-1}$)"
                 :title "$F_\\nu \\propto \\nu^{-\\alpha}$")
    (draw-legend vp '(("$\\alpha = 0.7$" :line t :color :blue :line-width 1.5)
                      ("$\\alpha = 1.2$" :line t :color :red :line-width 1.5))))
  ;; upright (the default) and italic letters, TEX, and math in any text
  (plot-text d 0.65 0.35 "upright: $f(x) = ax^2 + b$" :coords :device :size 15)
  (let ((*math-italic* t))
    (plot-text d 0.65 0.29 "italic:  $f(x) = ax^2 + b$" :coords :device :size 15))
  (plot-text d 0.65 0.23 (tex "\\chi^2_\\nu = 1.03") :coords :device :size 15)
  (with-font (d :serif)
    (plot-text d 0.65 0.17 (concatenate 'string
                                        "Times: $R = \\begin{pmatrix} \\cos\\theta & -\\sin\\theta "
                                        "\\\\ \\sin\\theta & \\cos\\theta \\end{pmatrix}$")
               :coords :device :size 14))
  (with-halo (:color :white)
    (with-color (d "#2a78d6")
      (plot-rectangle d 0.65 0.04 0.95 0.13 :fill t :coords :device))
    (plot-text d 0.8 0.085 "$\\Delta t = 3\\,\\mathrm{h}$, rotated"
               :coords :device :size 14 :halign :center :valign :center :angle 8)))
