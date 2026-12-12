;;;; tex-symbols.lisp — the TeX commands math text knows, as data
;;;;
;;;; Each entry is (NAME CHARACTER CLASS).  NAME is the command without
;;;; its backslash, CHARACTER the Unicode character drawn for it, and
;;;; CLASS its TeX atom class, which sets the space around it:
;;;;   :ORD    ordinary (letters, most symbols)    no extra space
;;;;   :BIN    binary operator (+ × ±)             medium space each side
;;;;   :REL    relation (= ≤ → ∈)                  thick space each side
;;;;   :OP     large operator (∑ ∫)                thin space each side
;;;;   :OPEN, :CLOSE, :PUNCT                       as TeX's
;;;; Characters typed directly into math text get the class listed for
;;;; them here, so "$a ≤ b$" is spaced like "$a \\leq b$".  Fonts that
;;;; lack a character fall back to *FALLBACK-FONTS* (fonts.lisp).
;;;;
;;;; Function names (\sin, \log ...) are in +MATH-FUNCTION-NAMES+; the
;;;; parser in mathtext.lisp handles the other commands (font changes,
;;;; spaces, escapes).

(in-package :cl-cairoplot)

(defparameter +math-symbols+
  '(;; lowercase Greek
    ("alpha" #\α :ord) ("beta" #\β :ord) ("gamma" #\γ :ord)
    ("delta" #\δ :ord) ("epsilon" #\ϵ :ord) ("varepsilon" #\ε :ord)
    ("zeta" #\ζ :ord) ("eta" #\η :ord) ("theta" #\θ :ord)
    ("vartheta" #\ϑ :ord) ("iota" #\ι :ord) ("kappa" #\κ :ord)
    ("lambda" #\λ :ord) ("mu" #\μ :ord) ("nu" #\ν :ord) ("xi" #\ξ :ord)
    ("omicron" #\ο :ord) ("pi" #\π :ord) ("varpi" #\ϖ :ord)
    ("rho" #\ρ :ord) ("varrho" #\ϱ :ord) ("sigma" #\σ :ord)
    ("varsigma" #\ς :ord) ("tau" #\τ :ord) ("upsilon" #\υ :ord)
    ("phi" #\ϕ :ord) ("varphi" #\φ :ord) ("chi" #\χ :ord)
    ("psi" #\ψ :ord) ("omega" #\ω :ord)
    ;; uppercase Greek
    ("Gamma" #\Γ :ord) ("Delta" #\Δ :ord) ("Theta" #\Θ :ord)
    ("Lambda" #\Λ :ord) ("Xi" #\Ξ :ord) ("Pi" #\Π :ord)
    ("Sigma" #\Σ :ord) ("Upsilon" #\Υ :ord) ("Phi" #\Φ :ord)
    ("Psi" #\Ψ :ord) ("Omega" #\Ω :ord)
    ;; binary operators
    ("pm" #\± :bin) ("mp" #\∓ :bin) ("times" #\× :bin) ("div" #\÷ :bin)
    ("cdot" #\⋅ :bin) ("ast" #\∗ :bin) ("star" #\⋆ :bin)
    ("circ" #\∘ :bin) ("bullet" #\• :bin) ("oplus" #\⊕ :bin)
    ("ominus" #\⊖ :bin) ("otimes" #\⊗ :bin) ("cup" #\∪ :bin)
    ("cap" #\∩ :bin) ("setminus" #\∖ :bin) ("wedge" #\∧ :bin)
    ("vee" #\∨ :bin)
    ;; relations
    ("leq" #\≤ :rel) ("le" #\≤ :rel) ("geq" #\≥ :rel) ("ge" #\≥ :rel)
    ("neq" #\≠ :rel) ("ne" #\≠ :rel) ("ll" #\≪ :rel) ("gg" #\≫ :rel)
    ("approx" #\≈ :rel) ("sim" #\∼ :rel) ("simeq" #\≃ :rel)
    ("cong" #\≅ :rel) ("equiv" #\≡ :rel) ("propto" #\∝ :rel)
    ("lesssim" #\≲ :rel) ("gtrsim" #\≳ :rel)
    ("in" #\∈ :rel) ("notin" #\∉ :rel) ("ni" #\∋ :rel)
    ("subset" #\⊂ :rel) ("supset" #\⊃ :rel) ("subseteq" #\⊆ :rel)
    ("supseteq" #\⊇ :rel) ("perp" #\⊥ :rel) ("parallel" #\∥ :rel)
    ("mid" #\∣ :rel)
    ;; arrows (relations, as in TeX)
    ("leftarrow" #\← :rel) ("gets" #\← :rel) ("rightarrow" #\→ :rel)
    ("to" #\→ :rel) ("uparrow" #\↑ :rel) ("downarrow" #\↓ :rel)
    ("leftrightarrow" #\↔ :rel) ("Leftarrow" #\⇐ :rel)
    ("Rightarrow" #\⇒ :rel) ("Leftrightarrow" #\⇔ :rel)
    ("mapsto" #\↦ :rel) ("longrightarrow" #\⟶ :rel)
    ;; large operators
    ("sum" #\∑ :op) ("prod" #\∏ :op) ("int" #\∫ :op) ("oint" #\∮ :op)
    ("bigcup" #\⋃ :op) ("bigcap" #\⋂ :op)
    ;; ordinary symbols
    ("infty" #\∞ :ord) ("partial" #\∂ :ord) ("nabla" #\∇ :ord)
    ("prime" #\′ :ord) ("degree" #\° :ord)
    ("hbar" #\ℏ :ord) ("ell" #\ℓ :ord) ("Re" #\ℜ :ord) ("Im" #\ℑ :ord)
    ("aleph" #\ℵ :ord) ("forall" #\∀ :ord) ("exists" #\∃ :ord)
    ("emptyset" #\∅ :ord) ("neg" #\¬ :ord) ("angle" #\∠ :ord)
    ("surd" #\√ :ord) ("dots" #\… :ord) ("ldots" #\… :ord)
    ("cdots" #\⋯ :ord) ("vdots" #\⋮ :ord) ("ddots" #\⋱ :ord) ("dagger" #\† :ord)
    ("ddagger" #\‡ :ord) ("S" #\§ :ord) ("P" #\¶ :ord)
    ("AA" #\Å :ord) ("permil" #\‰ :ord)
    ;; astronomy
    ("odot" #\⊙ :ord) ("sun" #\☉ :ord) ("earth" #\⊕ :ord)
    ("moon" #\☾ :ord) ("mercury" #\☿ :ord)
    ("venus" #\♀ :ord) ("mars" #\♂ :ord) ("jupiter" #\♃ :ord)
    ("saturn" #\♄ :ord) ("uranus" #\♅ :ord) ("neptune" #\♆ :ord)
    ("pluto" #\♇ :ord) ("aries" #\♈ :ord) ("ascnode" #\☊ :ord)
    ("descnode" #\☋ :ord) ("arcsec" #\″ :ord) ("arcmin" #\′ :ord)
    ;; delimiters
    ("langle" #\⟨ :open) ("rangle" #\⟩ :close)
    ("lfloor" #\⌊ :open) ("rfloor" #\⌋ :close)
    ("lceil" #\⌈ :open) ("rceil" #\⌉ :close)
    ("vert" #\| :ord) ("Vert" #\‖ :ord)
    ("lbrace" #\{ :open) ("rbrace" #\} :close))
  "The symbol commands of math text: (NAME CHARACTER CLASS).  Later
   entries with the same NAME replace earlier ones.")

(defparameter +math-function-names+
  '("sin" "cos" "tan" "sec" "csc" "cot" "arcsin" "arccos" "arctan"
    "sinh" "cosh" "tanh" "coth" "log" "ln" "lg" "exp" "lim" "limsup"
    "liminf" "max" "min" "sup" "inf" "det" "dim" "arg" "ker" "gcd" "Pr"
    "hom" "mod")
  "Commands that draw their own name upright, as an operator: \\sin, \\log ...")

(defparameter +math-character-classes+
  '((#\+ . :bin) (#\- . :bin) (#\* . :bin) (#\− . :bin)
    (#\= . :rel) (#\< . :rel) (#\> . :rel) (#\: . :rel)
    (#\, . :punct) (#\; . :punct)
    (#\( . :open) (#\[ . :open) (#\) . :close) (#\] . :close)
    (#\! . :close) (#\? . :close))
  "TeX classes of ASCII characters typed in math text (the rest are :ORD).")

(defparameter +math-character-substitutes+
  '((#\- . #\−) (#\* . #\∗))
  "Characters math text draws in place of what was typed: TeX's minus
   sign for -, and so on.  Where the font lacks the replacement, the
   typed character is kept, so Hershey fonts keep their own minus.")

(defvar *math-symbols*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name char class) in +math-symbols+
          do (setf (gethash name table) (cons char class)))
    table)
  "Command name -> (CHARACTER . CLASS), from +MATH-SYMBOLS+.")

(defvar *math-character-classes*
  (let ((table (make-hash-table)))
    (loop for (char . class) in +math-character-classes+
          do (setf (gethash char table) class))
    (loop for (nil char class) in +math-symbols+
          do (setf (gethash char table) class))
    table)
  "Character -> TeX class, for characters typed into math text.")

(defun math-symbol-names ()
  "The names of the symbol commands of math text (without backslashes),
   in the order of +MATH-SYMBOLS+."
  (remove-duplicates (mapcar #'first +math-symbols+)
                     :test #'string= :from-end t))
