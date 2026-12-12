;;;; math-system-font.lisp — example math-system-font
;;;;
;;;; A plot drawn entirely in a system font (Times), with math text in
;;;; its title, axis labels, legend and annotations, with TeX's italic
;;;; variables (*MATH-ITALIC*).  Symbols Times
;;;; lacks come from *SYSTEM-FALLBACK-FONTS* (STIX Two Math on macOS),
;;;; never from the Hershey fonts, so the page looks typeset.
;;;;
;;;; Uses: with-font, *math-italic*, set-window, plot-polyline, plot-points, annotate,
;;;;       plot-text, draw-box, draw-legend

(in-package :cl-cairoplot-examples)

(defun planck (lambda-microns temperature)
  "Blackbody spectral radiance B_lambda in 10^13 W m^-2 sr^-1 m^-1."
  (let ((lam (* lambda-microns 1d-6))
        (h 6.62607015d-34) (c 2.99792458d8) (k 1.380649d-23))
    (/ (/ (* 2 h c c) (expt lam 5))
       (- (exp (/ (* h c) (* lam k temperature))) 1)
       1d13)))

(define-example math-system-font (d :aspect 0.72)
  "A plot in a system font (Times) with math text throughout: title, axis
   labels, legend and annotations, symbols from STIX Two Math."
  (with-font (d :serif)
   (let ((*math-italic* t))             ; TeX's italic variables
    (set-window d 0 2.5 0 3)
    (loop for temperature in '(5772 5000 4000)
          for color in '(:orange :red "#8b1a1a")
          do (multiple-value-bind (xs ys)
                 (samples (lambda (x) (planck x temperature)) 0.05 2.5 300)
               (with-style (d :color color :line-width 1.6)
                 (plot-polyline d xs ys)))
             ;; Wien's law: the peak is at 2898 / T microns
             (let ((peak (/ 2897.8 temperature)))
               (with-color (d color)
                 (plot-points d (list peak) (list (planck peak temperature))
                              :marker :filled-circle :size 4))))
    (annotate d (/ 2897.8 5772) (planck (/ 2897.8 5772) 5772)
              "$\\lambda_\\mathrm{max} T \\approx 2898\\,\\mu\\mathrm{m\\,K}$"
              1.05 2.75 :size 14)
    (plot-text d 1.25 1.7
               "$B_\\lambda(T) = \\dfrac{2hc^2}{\\lambda^5}\\,\\dfrac{1}{e^{hc/\\lambda kT} - 1}$"
               :size 15)
    (plot-text d 1.25 1.25 "$T_\\odot = 5772$ K,  $L_\\odot = 3.83\\times10^{26}$ W"
               :size 13)
    (draw-box d :x-label "wavelength $\\lambda$ ($\\mu$m)"
                :y-label "$B_\\lambda$ (10$^{13}$ W m$^{-2}$ sr$^{-1}$ m$^{-1}$)"
                :title "Blackbody spectra and Wien's law")
    (draw-legend d '(("$T = T_\\odot$" :line t :color :orange :line-width 1.6)
                     ("$T = 5000$ K" :line t :color :red :line-width 1.6)
                     ("$T = 4000$ K" :line t :color "#8b1a1a" :line-width 1.6))))))
