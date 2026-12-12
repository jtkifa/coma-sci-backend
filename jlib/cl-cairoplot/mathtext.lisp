;;;; mathtext.lisp — math text: a subset of TeX in text strings
;;;;
;;;; Text between $ signs is math, as in TeX and matplotlib:
;;;;   "Flux (10$^{-3}$ Jy)"   "$M_{ref} - M_{image}$"   "$x_i^2$"
;;;; (In a Lisp string a backslash is written twice: "$\\alpha$".)
;;;; \$ is a dollar sign, and a string with an odd number of $ signs is
;;;; drawn as it is.  *PARSE-MATH* NIL turns $ parsing off; TEX makes
;;;; math text from a whole string regardless.
;;;;
;;;; Supported:
;;;;   x^2  x_i  x_i^2  x^{-3}  10^{x^2}   scripts, nested; a subscript
;;;;                                      and superscript stack
;;;;   \alpha \leq \odot ... ≤ α          symbols (tex-symbols.lisp), or
;;;;                                      typed directly
;;;;   \mathrm{} \mathit{} \mathbf{} \mathsf{} \mathtt{}   fonts
;;;;   \mathbb{R} \mathcal{L}             double-struck and calligraphic
;;;;                                      letters (\mathscr = \mathcal)
;;;;   \text{...}                          plain text, spaces kept
;;;;   \sin \log \exp ...                  function names
;;;;   \, \: \; \! \quad \qquad \  ~       spaces
;;;;   \{ \} \$ \_ \^ \% \& \#             literal characters
;;;;   x'                                  prime
;;;; Spaces typed in math are ignored, as in TeX: the space around
;;;; operators and relations is automatic.  Letters are upright unless
;;;; *MATH-ITALIC* is true (TeX's italic) or inside \mathit.
;;;;   \frac{a}{b} \dfrac \tfrac          fractions (\frac and \tfrac with
;;;;                                      smaller numerator and denominator,
;;;;                                      as in TeX's inline math)
;;;;   \sqrt{x}  \sqrt[3]{x}             radicals, drawn to fit
;;;;   \hat \check \bar \vec \dot \ddot   accents, drawn as lines over
;;;;   \tilde \acute \grave \breve        their argument; the wide ones
;;;;   \widehat \widetilde \overline       (and \overrightarrow) span it,
;;;;   \overrightarrow \underline          \underline goes under it
;;;;   \left( ... \middle| ... \right)     delimiters grown to fit, of
;;;;   \big( \Big[ \bigg\{ \Bigg|          ( ) [ ] \{ \} | \| / \langle \rangle
;;;;                                      \lfloor \rfloor \lceil \rceil
;;;;                                      and . (none); or fixed sizes
;;;;   \begin{pmatrix} a & b \\ c & d \end{pmatrix}
;;;;                                      matrices: matrix pmatrix bmatrix
;;;;                                      Bmatrix vmatrix Vmatrix smallmatrix,
;;;;                                      cases, and array with {lcr}
;;;;
;;;; The parser makes a list of atoms (MGLYPHS, MLIST, MSCRIPTS,
;;;; MSPACE); LAYOUT-MATH lays them out into the same segments as plain
;;;; text (see LAYOUT-TEXT), so PUT-TEXT draws both alike.

(in-package :cl-cairoplot)

(defvar *parse-math* t
  "True: text strings are split into plain text and math text at `$`
   signs.  NIL: `$` is an ordinary character (TEX still makes math text).")

(defvar *middle-delimiter-span* nil
  "While a \\left ... \\right group is laid out, the height of its
   delimiters, for its \\middle ones; NIL: natural size.")

(defvar *math-italic-spacing* 0.06
  "Extra space, in em, between italic letters in math text, and between
   an italic letter and an ordinary symbol next to it, as TeX's math
   italic font has wider sidebearings than text italics.  0 sets them
   as tightly as the font does.")

(defvar *math-italic* nil
  "True: letters in math text are italic, as in TeX (`\\mathrm` makes
   them upright).  NIL: they are upright (`\\mathit` makes them italic),
   which suits labels such as `$M_{ref}$`.")

;;; ============================================================
;;; Atoms
;;; ============================================================

(defstruct (mglyphs (:constructor make-mglyphs (string class &key style text)))
  string
  (class :ord)
  style       ; NIL (the math default), :RM :IT :BF :SF :TT :BB or :CAL
  text)       ; true for \text: spaces are kept

(defstruct (mlist (:constructor make-mlist (items &optional (class :ord))))
  items (class :ord))

(defstruct (mscripts (:constructor make-mscripts (nucleus &key sup sub)))
  nucleus sup sub)

(defstruct (mfrac (:constructor make-mfrac (num den &key display)))
  num den
  display)    ; true for \dfrac: numerator and denominator at full size

(defstruct (mradical (:constructor make-mradical (body &optional index)))
  body index)

(defstruct (maccent (:constructor make-maccent (kind body &key wide)))
  kind        ; :HAT :CHECK :BAR :VEC :DOT :DDOT :TILDE :ACUTE :GRAVE
              ; :BREVE or :UNDERLINE
  body
  wide)       ; true: as wide as BODY (\widehat, \overline ...)

(defstruct (mdelimited (:constructor make-mdelimited (left right body)))
  left right  ; delimiter characters, or NIL for none (\left.)
  body)       ; an MLIST

(defstruct (mdelim (:constructor make-mdelim (char size class)))
  char        ; or NIL for none
  size        ; height in parenthesis heights (\big ...), or :MIDDLE
  class)

(defstruct (mmatrix (:constructor make-mmatrix (rows &key aligns left right
                                                        small (column-gap 1))))
  rows        ; a list of rows, each a list of cells (MLISTs)
  aligns      ; per column :LEFT :CENTER or :RIGHT (default :CENTER)
  left right  ; delimiter characters, or NIL
  small       ; true for smallmatrix: script size, closer together
  column-gap) ; between columns, in em

(defstruct (mspace (:constructor make-mspace (em)))
  em)         ; in em, or NIL for a word space

(defstruct (math-text (:constructor %make-math-text (atoms source)))
  "Parsed math text, made by TEX (or from `$...$` in a string); drawn
   wherever text is."
  atoms source)

(defmethod print-object ((math math-text) stream)
  (print-unreadable-object (math stream :type t)
    (format stream "~S" (math-text-source math))))

(defun atom-class (atom)
  (etypecase atom
    (mglyphs (mglyphs-class atom))
    (mlist (mlist-class atom))
    (mscripts (atom-class (mscripts-nucleus atom)))
    ((or mfrac mradical maccent mdelimited mmatrix) :ord)
    (mdelim (mdelim-class atom))
    (mspace nil)))

;;; ============================================================
;;; Parsing
;;; ============================================================

(defparameter +math-spaces+
  '(("," . 3/18) ("thinspace" . 3/18) (":" . 4/18) (">" . 4/18)
    (";" . 5/18) ("!" . -3/18) ("quad" . 1) ("qquad" . 2)
    ("enspace" . 1/2) (" " . nil))
  "Space commands and their widths in em (NIL: a word space).")

(defparameter +math-accents+
  '(("hat" :hat) ("widehat" :hat t) ("check" :check) ("bar" :bar)
    ("overline" :bar t) ("underline" :underline t) ("vec" :vec)
    ("overrightarrow" :vec t) ("dot" :dot) ("ddot" :ddot) ("tilde" :tilde)
    ("widetilde" :tilde t) ("acute" :acute) ("grave" :grave) ("breve" :breve))
  "Accent commands: (NAME KIND WIDE-P).")

(defparameter +delimiter-commands+
  '(("{" . #\{) ("}" . #\}) ("lbrace" . #\{) ("rbrace" . #\}) ("|" . #\‖)
    ("vert" . #\|) ("Vert" . #\‖) ("langle" . #\⟨) ("rangle" . #\⟩)
    ("lfloor" . #\⌊) ("rfloor" . #\⌋) ("lceil" . #\⌈) ("rceil" . #\⌉)
    ("backslash" . #\\))
  "Delimiter commands after \\left, \\right, \\middle and \\big.")

(defparameter +delimiter-characters+ "()[]|/<>‖⟨⟩⌊⌋⌈⌉"
  "Characters that may follow \\left, \\right, \\middle and \\big;
   < and > mean ⟨ and ⟩.")

(defparameter +big-delimiters+
  '(("big" 1.3) ("Big" 1.75) ("bigg" 2.2) ("Bigg" 2.7))
  "\\big and its larger sizes, with their delimiters' heights as
   multiples of the font's own parenthesis height.")

(defparameter +matrix-environments+
  '(("matrix") ("pmatrix" #\( #\)) ("bmatrix" #\[ #\]) ("Bmatrix" #\{ #\})
    ("vmatrix" #\| #\|) ("Vmatrix" #\‖ #\‖) ("smallmatrix")
    ("cases" #\{ nil) ("array"))
  "Matrix environments: (NAME LEFT-DELIMITER RIGHT-DELIMITER).")

(defparameter +math-fonts+
  '(("mathrm" :rm) ("mathit" :it) ("mathbf" :bf) ("mathsf" :sf)
    ("mathtt" :tt) ("text" :rm t) ("textrm" :rm t) ("textit" :it t)
    ("textbf" :bf t) ("textsf" :sf t) ("texttt" :tt t) ("mbox" :rm t)
    ("operatorname" :rm) ("mathbb" :bb) ("mathcal" :cal) ("mathscr" :cal))
  "Font commands: (NAME STYLE TEXT-P).")

(defun ascii-letter-p (char)
  (and (alpha-char-p char) (< (char-code char) 128)))

(defun parse-math (string)
  "Parse STRING as TeX math (without $ signs) into a list of atoms."
  (let ((pos 0)
        (end (length string)))
    (labels ((peek () (and (< pos end) (char string pos)))
             (next () (prog1 (char string pos) (incf pos)))
             (skip-space ()
               (loop while (and (< pos end)
                                (member (char string pos) '(#\Space #\Tab #\Newline)))
                     do (incf pos)))
             (command-name ()
               (cond ((>= pos end) "")
                     ((alpha-char-p (peek))
                      (let ((start pos))
                        (loop while (and (< pos end) (alpha-char-p (char string pos)))
                              do (incf pos))
                        (subseq string start pos)))
                     (t (string (next)))))
             (char-atom (char style)
               (let ((class (if (alpha-char-p char)
                                :ord
                                (gethash char *math-character-classes* :ord))))
                 (make-mglyphs (string char) class :style style)))
             (group (style)
               ;; after the {: atoms up to the matching }
               (prog1 (make-mlist (parse-list style #\}))
                 (if (eql (peek) #\})
                     (next)
                     (warn "Math text ~S: missing }." string))))
             (argument (style)
               ;; one atom: a {group}, a command, or a character
               (skip-space)
               (case (peek)
                 ((nil) (warn "Math text ~S: missing argument." string)
                  (make-mlist '()))
                 (#\{ (next) (group style))
                 (#\\ (next) (or (command style) (make-mlist '())))
                 (t (char-atom (next) style))))
             (raw-argument ()
               ;; the text of a {group}, for \text
               (skip-space)
               (if (eql (peek) #\{)
                   (let ((depth 0) (out (make-string-output-stream)))
                     (next)
                     (loop for c = (peek)
                           do (cond ((null c)
                                     (warn "Math text ~S: missing }." string)
                                     (return))
                                    ((and (char= c #\\) (< (1+ pos) end)
                                          (find (char string (1+ pos)) "{}$\\_^%&#"))
                                     (next) (write-char (next) out))
                                    ((char= c #\{) (incf depth) (write-char (next) out))
                                    ((char= c #\})
                                     (next)
                                     (if (zerop depth) (return) (decf depth))
                                     (write-char #\} out))
                                    (t (write-char (next) out))))
                     (get-output-stream-string out))
                   (if (peek) (string (next)) "")))
             (looking-at-command-p (name)
               ;; at \NAME (and not a longer command, \rightarrow for \right)?
               (let ((after (+ pos 1 (length name))))
                 (and (<= after end)
                      (char= (char string pos) #\\)
                      (string= string name :start1 (1+ pos) :end1 after)
                      (or (= after end)
                          (not (alpha-char-p (char name 0)))
                          (not (alpha-char-p (char string after)))))))
             (looking-at-right-p () (looking-at-command-p "right"))
             (environment (style)
               ;; after \begin: {name} [{spec}] cells \end{name}
               (let* ((name (raw-argument))
                      (entry (or (assoc name +matrix-environments+ :test #'string=)
                                 (progn (warn "Math text ~S: unknown environment ~A; ~
                                               drawn as a matrix." string name)
                                        (list name))))
                      (aligns (when (string= name "array")
                                (loop for c across (raw-argument)
                                      when (find c "lcr")
                                        collect (ecase c (#\l :left) (#\c :center)
                                                       (#\r :right)))))
                      (rows '()) (row '()))
                 (loop
                   (push (make-mlist (parse-list style :cell)) row)
                   (cond ((eql (peek) #\&) (next))
                         ((looking-at-command-p "\\")
                          (incf pos 2)
                          (push (nreverse row) rows)
                          (setf row '()))
                         ((looking-at-command-p "end")
                          (incf pos 4)
                          (let ((end-name (raw-argument)))
                            (unless (string= end-name name)
                              (warn "Math text ~S: \\begin{~A} ended by \\end{~A}."
                                    string name end-name)))
                          (push (nreverse row) rows)
                          (return))
                         (t (warn "Math text ~S: missing \\end{~A}." string name)
                            (push (nreverse row) rows)
                            (return))))
                 ;; a \\ before \end makes an empty last row
                 (setf rows (nreverse rows))
                 (let ((last (car (last rows))))
                   (when (and (rest rows) (every (lambda (cell) (null (mlist-items cell))) last))
                     (setf rows (butlast rows))))
                 (make-mmatrix rows
                               :aligns (or aligns
                                           (when (string= name "cases") '(:left :left)))
                               :left (second entry) :right (third entry)
                               :small (string= name "smallmatrix")
                               :column-gap (cond ((string= name "smallmatrix") 0.5)
                                                 (t 1)))))
             (big-delimiter-p (name)
               (let ((stem (if (find (char name (1- (length name))) "lrm")
                               (subseq name 0 (1- (length name)))
                               name)))
                 (assoc stem +big-delimiters+ :test #'string=)))
             (delimiter ()
               ;; the delimiter after \left and the like: a character, or NIL
               (skip-space)
               (let ((c (peek)))
                 (cond ((null c)
                        (warn "Math text ~S: missing delimiter." string)
                        nil)
                       ((char= c #\\)
                        (next)
                        (let* ((name (command-name))
                               (char (cdr (assoc name +delimiter-commands+
                                                 :test #'string=))))
                          (or char
                              (progn (warn "Math text ~S: \\~A is not a delimiter."
                                           string name)
                                     nil))))
                       ((char= c #\.) (next) nil)
                       ((find c +delimiter-characters+)
                        (next)
                        (case c (#\< #\⟨) (#\> #\⟩) (t c)))
                       (t (next)
                          (warn "Math text ~S: ~C is not a delimiter." string c)
                          nil))))
             (command (style)
               ;; after the backslash: an atom, or NIL for none
               (let* ((name (command-name))
                      (symbol (gethash name *math-symbols*))
                      (font (assoc name +math-fonts+ :test #'string=))
                      (space (assoc name +math-spaces+ :test #'string=)))
                 (cond (symbol (make-mglyphs (string (car symbol)) (cdr symbol)
                                             :style style))
                       (space (make-mspace (cdr space)))
                       (font (destructuring-bind (font-style &optional text-p) (rest font)
                               (if text-p
                                   (make-mglyphs (raw-argument) :ord
                                                 :style font-style :text t)
                                   (let ((arg (argument font-style)))
                                     (if (string= name "operatorname")
                                         (make-mlist (list arg) :op)
                                         arg)))))
                       ((member name +math-function-names+ :test #'string=)
                        (make-mglyphs name :op :style :rm))
                       ((and (= (length name) 1) (find (char name 0) "{}$_^%&#\\|"))
                        (make-mglyphs (if (string= name "|") "‖" name) (case (char name 0)
                                             (#\{ :open) (#\} :close) (t :ord))
                                      :style style))
                       ((member name '("displaystyle" "textstyle" "limits" "nolimits")
                                :test #'string=)
                        ;; not supported, and harmless to ignore
                        nil)
                       ((string= name "left")
                        (let* ((left (delimiter))
                               (body (parse-list style :right)))
                          (make-mdelimited left
                                           (if (looking-at-right-p)
                                               (progn (incf pos 6) (delimiter))
                                               (progn (warn "Math text ~S: \\left without \\right."
                                                            string)
                                                      nil))
                                           (make-mlist body))))
                       ((string= name "right")
                        (warn "Math text ~S: \\right without \\left." string)
                        (let ((char (delimiter)))
                          (and char (make-mglyphs (string char) :close :style style))))
                       ((string= name "begin") (environment style))
                       ((string= name "end")
                        (warn "Math text ~S: \\end{~A} without \\begin." string
                              (raw-argument))
                        nil)
                       ((string= name "middle")
                        (make-mdelim (delimiter) :middle :ord))
                       ((big-delimiter-p name)
                        (let* ((stem (string-right-trim "lrm" name))
                               (size (second (assoc stem +big-delimiters+ :test #'string=)))
                               (char (delimiter)))
                          (make-mdelim char size
                                       (case (char name (1- (length name)))
                                         (#\l :open) (#\r :close) (#\m :rel)
                                         (t (gethash char *math-character-classes* :ord))))))
                       ((member name '("frac" "dfrac" "tfrac") :test #'string=)
                        (let* ((num (argument style)) (den (argument style)))
                          (make-mfrac num den :display (string= name "dfrac"))))
                       ((string= name "sqrt")
                        (skip-space)
                        (let ((index (when (eql (peek) #\[)
                                       (next)
                                       (prog1 (make-mlist (parse-list style #\]))
                                         (if (eql (peek) #\])
                                             (next)
                                             (warn "Math text ~S: missing ]." string))))))
                          (make-mradical (argument style) index)))
                       ((assoc name +math-accents+ :test #'string=)
                        (destructuring-bind (kind &optional wide)
                            (rest (assoc name +math-accents+ :test #'string=))
                          (make-maccent kind (argument style) :wide wide)))
                       (t
                        (warn "Math text ~S: unknown command \\~A." string name)
                        (make-mglyphs (format nil "\\~A" name) :ord :style :rm)))))
             (attach (atoms key value)
               ;; add a script to the last atom, making it a MSCRIPTS
               (let* ((last (first atoms))
                      (scripts (if (and (mscripts-p last)
                                        (null (if (eq key :sup)
                                                  (mscripts-sup last)
                                                  (mscripts-sub last))))
                                   last
                                   (make-mscripts (if (or (null last) (mspace-p last))
                                                      (make-mlist '())
                                                      last)))))
                 (if (eq key :sup)
                     (setf (mscripts-sup scripts) value)
                     (setf (mscripts-sub scripts) value))
                 (cond ((eq scripts last) atoms)
                       ((or (null last) (mspace-p last)) (cons scripts atoms))
                       (t (cons scripts (rest atoms))))))
             (add (atoms atom)
               ;; join runs of letters, or of digits, of one style
               (let ((last (first atoms)))
                 (if (and (mglyphs-p atom) (mglyphs-p last)
                          (eq (mglyphs-class atom) :ord) (eq (mglyphs-class last) :ord)
                          (not (mglyphs-text atom)) (not (mglyphs-text last))
                          (eq (mglyphs-style atom) (mglyphs-style last))
                          (or (and (every #'ascii-letter-p (mglyphs-string atom))
                                   (every #'ascii-letter-p (mglyphs-string last)))
                              (and (every #'digit-char-p (mglyphs-string atom))
                                   (every (lambda (c) (or (digit-char-p c) (char= c #\.)))
                                          (mglyphs-string last)))))
                     (progn (setf (mglyphs-string last)
                                  (concatenate 'string (mglyphs-string last)
                                               (mglyphs-string atom)))
                            atoms)
                     (cons atom atoms))))
             (parse-list (style terminator)
               ;; atoms up to TERMINATOR (#\} or #\], not consumed) or the end
               (let ((atoms '()))
                 (loop
                   (skip-space)
                   (let ((c (peek)))
                     (cond ((null c) (return))
                           ((eql c terminator) (return))
                           ((and (eq terminator :right) (char= c #\\)
                                 (looking-at-right-p))
                            (return))
                           ((and (eq terminator :cell)
                                 (or (char= c #\&)
                                     (looking-at-command-p "\\")
                                     (looking-at-command-p "end")))
                            (return))
                           ((char= c #\})
                            (next)
                            (warn "Math text ~S: unmatched }." string))
                           ((char= c #\{) (next) (setf atoms (cons (group style) atoms)))
                           ((member c '(#\^ #\_))
                            (next)
                            (setf atoms (attach atoms (if (char= c #\^) :sup :sub)
                                                (argument style))))
                           ((char= c #\')
                            (next)
                            (setf atoms (cons (make-mglyphs "′" :ord :style style) atoms)))
                           ((char= c #\~) (next) (push (make-mspace nil) atoms))
                           ((char= c #\\)
                            (next)
                            (let ((atom (command style)))
                              (when atom (setf atoms (add atoms atom)))))
                           (t (setf atoms (add atoms (char-atom (next) style)))))))
                 (nreverse atoms))))
      (parse-list nil nil))))

(defun tex (string)
  "Math text from STRING, a TeX formula without `$` signs:
   `(TEX \"x_i^2\")`.
   Text arguments may be math text, a list of runs may contain it, and
   it is drawn whatever *PARSE-MATH* is."
  (%make-math-text (parse-math string) string))

;;; Parsed strings, so text that is measured and drawn, or drawn on
;;; every frame, is parsed (and warned about) once.

(defvar *math-cache* (make-hash-table :test 'equal))
(defvar *math-cache-lock* (bt:make-lock "math text cache"))

(defun split-math-string (string)
  "STRING as a list of plain strings and MATH-TEXTs, split at $ signs
   (\\$ is a dollar sign).  A string with an odd number of $ signs is
   one plain string (still with \\$ made $)."
  (bt:with-lock-held (*math-cache-lock*)
    (multiple-value-bind (items found) (gethash string *math-cache*)
      (when found
        (return-from split-math-string items))))
  (let ((items
          (let ((dollars (loop for i below (length string)
                               when (and (char= (char string i) #\$)
                                         (or (zerop i) (char/= (char string (1- i)) #\\)))
                                 collect i)))
            (flet ((plain (start end)
                     ;; with \$ made $
                     (let ((s (subseq string start end)))
                       (loop for i = (search "\\$" s)
                             while i
                             do (setf s (concatenate 'string (subseq s 0 i)
                                                     (subseq s (1+ i)))))
                       s)))
              (if (or (null dollars) (oddp (length dollars)))
                  (list (plain 0 (length string)))
                  (let ((items '()) (start 0))
                    (loop for (open close) on dollars by #'cddr
                          do (when (< start open)
                               (push (plain start open) items))
                             (let ((source (subseq string (1+ open) close)))
                               (push (%make-math-text (parse-math source) source) items))
                             (setf start (1+ close)))
                    (when (< start (length string))
                      (push (plain start (length string)) items))
                    (nreverse items)))))))
    (bt:with-lock-held (*math-cache-lock*)
      (when (> (hash-table-count *math-cache*) 2000)
        (clrhash *math-cache*))
      (setf (gethash string *math-cache*) items))
    items))

(defun text-items (item)
  "ITEM, a run's text, as a list of plain strings and MATH-TEXTs."
  (cond ((math-text-p item) (list item))
        ((and *parse-math* (find #\$ item)) (split-math-string item))
        (t (list item))))

;;; ============================================================
;;; Fonts for math
;;; ============================================================

(defparameter +hershey-font-variants+
  '(("rowmans" :it "timesi"  :bf "rowmand" :sf "futural")
    ("rowmand" :it "timesi"  :bf "rowmant" :sf "futuram")
    ("rowmant" :it "timesib" :bf "rowmant" :sf "futuram")
    ("timesr"  :it "timesi"  :bf "timesrb" :sf "futural")
    ("timesrb" :rm "timesr"  :it "timesib" :sf "futuram")
    ("timesi"  :rm "timesr"  :bf "timesib" :sf "futural")
    ("timesib" :rm "timesr"  :it "timesib" :bf "timesib")
    ("futural" :it "timesi"  :bf "futuram")
    ("futuram" :rm "futural" :it "timesib" :bf "futuram"))
  "Hershey font name -> the Hershey fonts \\mathit, \\mathbf, \\mathsf
   and \\mathrm use with it.  Other fonts use timesi, timesrb and
   futural; \\mathtt always uses the system :MONO font.")

(defgeneric font-variant (font style)
  (:documentation "The font math text uses for STYLE (:RM, :IT, :BF, :SF
   or :TT) when its font is FONT, at FONT's size."))

(defparameter +oblique-font-families+ '("Helvetica" "Courier")
  "System font families whose slanted face is oblique, not italic (on
   macOS asking for the other gives the upright face).")

(defmethod font-variant ((font system-font) style)
  (ecase style
    (:rm (copy-font font :slant :normal :weight :normal))
    (:it (copy-font font :slant (if (member (system-font-family font)
                                            +oblique-font-families+
                                            :test #'string-equal)
                                    :oblique
                                    :italic)))
    (:bf (copy-font font :weight :bold))
    (:sf (copy-font font :family "Helvetica"))
    (:tt (copy-font font :family "Courier"))))

(defmethod font-variant ((font hershey-font) style)
  (if (eq style :tt)
      (copy-font (parse-font :mono) :size (font-size font))
      (let* ((variants (rest (assoc (hershey-font-name font) +hershey-font-variants+
                                    :test #'string=)))
             (name (getf variants style
                         (ecase style
                           (:rm (hershey-font-name font))
                           (:it "timesi")
                           (:bf "timesrb")
                           (:sf "futural")))))
        (copy-font font :name name))))

;;; ============================================================
;;; Layout
;;; ============================================================
;;;
;;; As TeX does it (The TeXbook, appendix G), simplified: scripts are
;;; 70%, and scripts of scripts 50%, of the size; spacing between atoms
;;; follows TeX's table, without the medium and thick spaces in
;;; scripts.  Sizes below are fractions of the em of the current size.

(defparameter +math-script-sizes+ '(1 0.7 0.5)
  "The size of text, scripts and scripts of scripts, as fractions of the
   math text's size.")

(defparameter +math-sup-rise+ 0.42  "Least rise of a superscript.")
(defparameter +math-sub-drop+ 0.2   "Least drop of a lone subscript.")
(defparameter +math-sub-drop-with-sup+ 0.27
  "Least drop of a subscript under a superscript.")
(defparameter +math-script-space+ 0.05 "Space after scripts.")

;;; Space between atoms of classes LEFT and RIGHT: 1 thin (3/18 em),
;;; 2 medium (4/18), 3 thick (5/18); negative where only outside scripts.
(defparameter +math-spacing+
  ;;          ord op bin rel open close punct
  '((:ord   .  (0  1  -2  -3  0    0     0))
    (:op    .  (1  1   0  -3  0    0     0))
    (:bin   .  (-2 -2  0   0 -2    0     0))
    (:rel   .  (-3 -3  0   0 -3    0     0))
    (:open  .  (0  0   0   0  0    0     0))
    (:close .  (0  1  -2  -3  0    0     0))
    (:punct .  (-1 -1  0  -1 -1   -1    -1))))

(defun math-spacing (left right level)
  "The space between atoms of classes LEFT and RIGHT, in em."
  (let* ((code (nth (position right '(:ord :op :bin :rel :open :close :punct))
                    (rest (assoc left +math-spacing+))))
         (code (if (and (minusp code) (plusp level)) 0 (abs code))))
    (ecase code (0 0) (1 3/18) (2 4/18) (3 5/18))))

(defun effective-classes (atoms)
  "The classes of ATOMS for spacing (NIL for spaces), with TeX's rule
   that a binary operator with nothing to operate on, as in -1 or
   (-x), is ordinary."
  (let ((classes (mapcar #'atom-class atoms)))
    (loop for tail on classes
          for previous = nil then (or this previous)
          for this = (first tail)
          when (and (eq this :bin)
                    (or (member previous '(nil :bin :op :rel :open :punct))
                        (member (find-if #'identity (rest tail))
                                '(nil :rel :close :punct))))
            do (setf (first tail) :ord
                     this :ord))
    classes))

(defun math-font (base level)
  (copy-font base :size (* (font-size base)
                           (nth (min level 2) +math-script-sizes+))))

(defun math-alphabet-character (char style)
  "CHAR in the Unicode mathematical alphabet of STYLE, :BB (double-struck)
   or :CAL (script), or CHAR itself if that alphabet lacks it."
  (let ((code (char-code char)))
    (flet ((in (start from holes)
             (let ((hole (assoc char holes)))
               (code-char (if hole (cdr hole) (+ start (- code (char-code from))))))))
      (ecase style
        (:bb (cond ((char<= #\A char #\Z)
                    (in #x1D538 #\A '((#\C . #x2102) (#\H . #x210D) (#\N . #x2115)
                                     (#\P . #x2119) (#\Q . #x211A) (#\R . #x211D)
                                     (#\Z . #x2124))))
                   ((char<= #\a char #\z) (in #x1D552 #\a '()))
                   ((char<= #\0 char #\9) (in #x1D7D8 #\0 '()))
                   (t char)))
        (:cal (cond ((char<= #\A char #\Z)
                     (in #x1D49C #\A '((#\B . #x212C) (#\E . #x2130) (#\F . #x2131)
                                      (#\H . #x210B) (#\I . #x2110) (#\L . #x2112)
                                      (#\M . #x2133) (#\R . #x211B))))
                    ((char<= #\a char #\z)
                     (in #x1D4B6 #\a '((#\e . #x212F) (#\g . #x210A) (#\o . #x2134))))
                    (t char)))))))

(defun math-alphabet-string (string style font)
  "STRING as drawn in STYLE: \\mathbb's letters and \\mathcal's in a
   system font become Unicode's mathematical alphabets; \\mathcal in a
   Hershey font keeps its letters, for the Hershey script font."
  (if (or (eq style :bb)
          (and (eq style :cal) (not (typep font 'hershey-font))))
      (map 'string (lambda (c) (math-alphabet-character c style)) string)
      string))

(defun math-glyphs-font (atom font)
  "The font of glyphs ATOM, given the current math FONT."
  (let ((style (mglyphs-style atom)))
    ;; mathematical alphabets from the :MATH font, so all their letters
    ;; match (other fonts have only a few, such as ℂ and ℚ)
    (cond ((or (eq style :bb)
               (and (eq style :cal) (not (typep font 'hershey-font))))
           (copy-font (parse-font :math) :size (font-size font)))
          ((eq style :cal) (copy-font font :name "scriptc"))
          (style (font-variant font style))
          ((and *math-italic*
                (some #'alpha-char-p (mglyphs-string atom))
                (every (lambda (c) (char< c (code-char 128))) (mglyphs-string atom)))
           (font-variant font :it))
          (t font))))

(defun math-substitute-characters (canvas string font)
  "STRING with characters replaced as in +MATH-CHARACTER-SUBSTITUTES+
   where FONT has the replacement."
  (if (notany (lambda (c) (assoc c +math-character-substitutes+)) string)
      string
      (progn
        (apply-font canvas font)
        (map 'string (lambda (c)
                       (let ((new (cdr (assoc c +math-character-substitutes+))))
                         (if (and new (glyph-present-p canvas new)) new c)))
             string))))

(defun layout-atom (canvas atom base level rise x)
  "Lay out ATOM at script LEVEL, its baseline RISE above the text's, at
   X.  BASE is the math text's font.  Return values SEGMENTS, the X
   after it, and the HEIGHT and DEPTH of its ink about the text's
   baseline."
  (let ((font (math-font base level)))
    (etypecase atom
      (mglyphs
       (let* ((glyphs-font (math-glyphs-font atom font))
              (string (math-alphabet-string (mglyphs-string atom) (mglyphs-style atom)
                                            font)))
         (if (and (> (length string) 1) (plusp *math-italic-spacing*)
                  (not (mglyphs-text atom)) (italic-atom-p atom))
             ;; italic letters one by one, a little apart
             (let ((segments '()) (height rise) (depth (- rise))
                   (space (* *math-italic-spacing* (font-size font))))
               (loop for char across string
                     for first = t then nil
                     do (unless first (incf x space))
                        (multiple-value-bind (char-segments next-x char-height char-depth)
                            (layout-string canvas (string char) glyphs-font rise x)
                          (setf segments (revappend char-segments segments)
                                x next-x
                                height (max height char-height)
                                depth (max depth char-depth))))
               (values (nreverse segments) x height depth))
             (layout-string canvas
                            (if (mglyphs-text atom)
                                string
                                (math-substitute-characters canvas string glyphs-font))
                            glyphs-font rise x))))
      (mspace
       (values '() (+ x (* (font-size font)
                           (or (mspace-em atom)
                               (if (typep font 'hershey-font)
                                   (or (hershey-font-space-width font)
                                       *hershey-space-width*)
                                   0.28))))
               rise (- rise)))
      (mlist
       (layout-atoms canvas (mlist-items atom) base level rise x))
      (mscripts
       (layout-scripts canvas atom base level rise x))
      (mfrac
       (layout-fraction canvas atom base level rise x))
      (mradical
       (layout-radical canvas atom base level rise x))
      (maccent
       (layout-accent canvas atom base level rise x))
      (mdelim
       (let ((size (mdelim-size atom)))
         (layout-delimiter canvas (mdelim-char atom)
                           (if (eq size :middle)
                               *middle-delimiter-span*
                               (* size (multiple-value-bind (segments end height depth)
                                           (layout-string canvas "(" font 0 0)
                                         (declare (ignore segments end))
                                         (+ height depth))))
                           font rise x)))
      (mdelimited
       (layout-delimited canvas atom base level rise x))
      (mmatrix
       (layout-matrix canvas atom base level rise x)))))

(defun layout-atoms (canvas atoms base level rise x)
  "Lay out the list ATOMS as LAYOUT-ATOM does one, with TeX's spacing."
  (let ((segments '())
        (height rise) (depth (- rise))
        (em (font-size (math-font base level))))
    (loop with previous = nil
          with previous-italic = nil
          for atom in atoms
          for class in (effective-classes atoms)
          for italic = (italic-atom-p atom)
          do (when (and previous class)
               (incf x (* em (math-spacing previous class level)))
               ;; italic letters a little apart from ordinary neighbors
               (when (and (eq previous :ord) (eq class :ord)
                          (or italic previous-italic))
                 (incf x (* em *math-italic-spacing*))))
             (when class (setf previous-italic italic))
             (multiple-value-bind (atom-segments next-x atom-height atom-depth)
                 (layout-atom canvas atom base level rise x)
               (setf segments (revappend atom-segments segments)
                     x next-x
                     height (max height atom-height)
                     depth (max depth atom-depth)))
             (when class (setf previous class)))
    (values (nreverse segments) x height depth)))

(defun layout-scripts (canvas atom base level rise x)
  "Lay out MSCRIPTS ATOM: its nucleus, then its superscript and
   subscript, one above the other."
  (let* ((em (font-size (math-font base level)))
         (script-level (1+ level))
         (script-em (font-size (math-font base script-level)))
         (nucleus (mscripts-nucleus atom))
         (sup (mscripts-sup atom))
         (sub (mscripts-sub atom))
         (simple (mglyphs-p nucleus)))
    (multiple-value-bind (nucleus-segments nucleus-x nucleus-height nucleus-depth)
        (layout-atom canvas nucleus base level rise x)
      ;; heights from here on are relative to the nucleus's baseline
      (let ((nucleus-height (- nucleus-height rise))
            (nucleus-depth (+ nucleus-depth rise))
            (sup-layout nil) (sub-layout nil)
            (u 0) (v 0))
        (flet ((measure (script)
                 ;; layout at baseline 0: segments width height depth
                 (multiple-value-bind (segments end height depth)
                     (layout-atom canvas script base script-level 0 0)
                   (list segments end height depth))))
          (when sup (setf sup-layout (measure sup)))
          (when sub (setf sub-layout (measure sub))))
        ;; TeX's rules 18a-18f, roughly
        (unless simple
          (setf u (- nucleus-height (* 0.386 script-em))
                v (+ nucleus-depth (* 0.05 script-em))))
        (when sup-layout
          (let ((sup-depth (fourth sup-layout)))
            (setf u (max u (* +math-sup-rise+ em) (+ sup-depth (* 0.11 em))))))
        (when sub-layout
          (let ((sub-height (third sub-layout)))
            (setf v (max v
                         (* (if sup-layout +math-sub-drop-with-sup+ +math-sub-drop+) em)
                         (if sup-layout 0 (- sub-height (* 0.344 em)))))))
        (when (and sup-layout sub-layout)
          ;; keep a gap between them
          (let ((gap (- (- u (fourth sup-layout)) (- (third sub-layout) v)))
                (least (* 0.16 em)))
            (when (< gap least)
              (incf v (- least gap)))))
        (let ((segments (reverse nucleus-segments))
              (end nucleus-x)
              (height (+ rise nucleus-height))
              (depth (- nucleus-depth rise)))
          (flet ((place (layout shift)
                   (destructuring-bind (script-segments width script-height script-depth)
                       layout
                     (dolist (segment script-segments)
                       (push (shift-segment segment nucleus-x (+ rise shift))
                             segments))
                     (setf end (max end (+ nucleus-x width))
                           height (max height (+ rise shift script-height))
                           depth (max depth (- script-depth rise shift))))))
            (when sup-layout (place sup-layout u))
            (when sub-layout (place sub-layout (- v))))
          (values (nreverse segments)
                  (+ end (if (or sup sub) (* +math-script-space+ em) 0))
                  height depth))))))

(defun shift-segment (segment dx dy)
  "SEGMENT (text or line) moved right DX and up DY."
  (if (eq (first segment) :line)
      (list :line (second segment)
            (loop for (px . py) in (third segment)
                  collect (cons (+ px dx) (+ py dy))))
      (destructuring-bind (sx string font srise) segment
        (list (+ sx dx) string font (+ srise dy)))))

(defun measure-atom (canvas atom base level)
  "ATOM laid out at X 0 on baseline 0: a list (SEGMENTS WIDTH HEIGHT DEPTH)."
  (multiple-value-list (layout-atom canvas atom base level 0 0)))

(defun math-rule-thickness (canvas font)
  "The thickness of fraction bars and radicals in FONT: the pen width
   of a Hershey font, so they match its strokes, else the thickness of
   its minus sign (or hyphen), within 0.035 to 0.08 em."
  (let ((size (font-size font)))
    (if (typep font 'hershey-font)
        (* size (or (hershey-font-pen-width font) (hershey-default-pen-width)))
        (progn
          (apply-font canvas font)
          (let ((h (fourth (multiple-value-list
                            (text-extents canvas (if (glyph-present-p canvas #\−) "−" "-"))))))
            (* size (max 0.035 (min 0.08 (/ h size)))))))))

(defun math-axis-height (canvas font)
  "The height of TeX's math axis in FONT, where fraction bars sit: the
   middle of its plus sign."
  (apply-font canvas font)
  (multiple-value-bind (xb yb w h) (text-extents canvas "+")
    (declare (ignore xb w))
    (if (plusp h)
        (- (+ yb (/ h 2)))
        (* 0.25 (font-size font)))))

(defun layout-fraction (canvas atom base level rise x)
  "Lay out MFRAC ATOM: numerator over denominator, centered, with a bar
   on the math axis between them (TeX's rule 15, roughly)."
  (let* ((font (math-font base level))
         (em (font-size font))
         (display (mfrac-display atom))
         (part-level (if display level (1+ level)))
         (num (measure-atom canvas (mfrac-num atom) base part-level))
         (den (measure-atom canvas (mfrac-den atom) base part-level))
         (thickness (math-rule-thickness canvas font))
         (axis (math-axis-height canvas font))
         (clearance (if display (* 3 thickness) (max thickness (* 0.06 em))))
         (u (max (* em (if display 0.677 0.394))
                 (+ axis (/ thickness 2) clearance (fourth num))))
         (v (max (* em (if display 0.686 0.345))
                 (+ (third den) clearance (- axis) (/ thickness 2))))
         (pad (* 0.1 em))
         (overhang (* 0.06 em))
         (width (max (second num) (second den)))
         (bar-start (+ x pad))
         (bar-end (+ bar-start width (* 2 overhang)))
         (bar-y (+ rise axis))
         (segments '()))
    (flet ((place (part shift)
             (dolist (segment (first part))
               (push (shift-segment segment
                                    (+ bar-start overhang (/ (- width (second part)) 2))
                                    (+ rise shift))
                     segments))))
      (place num u)
      (place den (- v)))
    (push (list :line thickness (list (cons bar-start bar-y) (cons bar-end bar-y)))
          segments)
    (values (nreverse segments)
            (+ bar-end pad)
            (+ rise u (third num))
            (- (+ v (fourth den)) rise))))

(defun layout-radical (canvas atom base level rise x)
  "Lay out MRADICAL ATOM: a radical sign drawn to fit its body, with a
   bar over the body, and its index, if any, in the crook."
  (let* ((font (math-font base level))
         (em (font-size font))
         (thickness (math-rule-thickness canvas font))
         (body (measure-atom canvas (mradical-body atom) base level))
         (index (and (mradical-index atom)
                     (measure-atom canvas (mradical-index atom) base (+ level 2))))
         ;; the sign, relative to its start and the baseline
         (top (+ (max (third body) (* 0.7 em)) (* 0.14 em)))
         (bottom (- (+ (max (fourth body) (* 0.05 em)) (* 0.1 em))))
         (span (- top bottom))
         (tick-y (+ bottom (min (* 0.42 span) (* 0.45 em))))
         (tick-x (* 0.1 em))
         (vee-x (* 0.3 em))
         (top-x (+ vee-x (* 0.22 em) (* 0.05 span)))
         (body-x (+ top-x (* 0.08 em)))
         (bar-end (+ body-x (second body) (* 0.08 em)))
         ;; an index sits above the tick, ending over the middle of the
         ;; down stroke; a wide one pushes the sign right
         (index-right (/ (+ tick-x vee-x) 2))
         (shift (if index (max 0 (- (second index) index-right)) 0))
         (x0 (+ x shift (* 0.04 em)))
         (segments '()))
    (when index
      (dolist (segment (first index))
        (push (shift-segment segment (+ x0 (- index-right (second index)))
                             (+ rise bottom (* 0.6 span)))
              segments)))
    (push (list :line thickness
                (loop for (px . py) in (list (cons 0 tick-y)
                                             (cons tick-x (+ tick-y (* 0.06 em)))
                                             (cons vee-x bottom)
                                             (cons top-x top)
                                             (cons bar-end top))
                      collect (cons (+ x0 px) (+ rise py))))
          segments)
    (dolist (segment (first body))
      (push (shift-segment segment (+ x0 body-x) rise) segments))
    (values (nreverse segments)
            (+ x0 bar-end (* 0.06 em))
            (max (+ rise top (/ thickness 2))
                 (if index (+ rise bottom (* 0.6 span) (third index)) 0))
            (- (/ thickness 2) bottom rise))))

(defun math-x-height (canvas font)
  "The height of the letter x in FONT."
  (apply-font canvas font)
  (multiple-value-bind (xb yb w h) (text-extents canvas "x")
    (declare (ignore xb w))
    (if (plusp h) (- yb) (* 0.45 (font-size font)))))

(defun italic-atom-p (atom)
  "True if ATOM is drawn as italic letters, so accents over it lean right."
  (typecase atom
    (mglyphs (let ((style (mglyphs-style atom)))
               (if style
                   (eq style :it)
                   (and *math-italic* (every #'ascii-letter-p (mglyphs-string atom))))))
    (mlist (and (= (length (mlist-items atom)) 1)
                (italic-atom-p (first (mlist-items atom)))))
    (mscripts (italic-atom-p (mscripts-nucleus atom)))
    (t nil)))

(defparameter +italic-slant+ 0.21
  "The slant of italic letters (tan 12°), for placing accents over them.")

(defun accent-strokes (kind cx y half-width em)
  "The polylines (lists of (X . Y)) of accent KIND, centered on CX with
   its bottom at Y, HALF-WIDTH wide each side of CX if that matters."
  (flet ((pt (dx dy) (cons (+ cx dx) (+ y dy))))
    (ecase kind
      (:hat (list (list (pt (- half-width) 0) (pt 0 (* 0.14 em)) (pt half-width 0))))
      (:check (list (list (pt (- half-width) (* 0.14 em)) (pt 0 0)
                          (pt half-width (* 0.14 em)))))
      ((:bar :underline) (list (list (pt (- half-width) 0) (pt half-width 0))))
      (:vec (let ((head (* 0.12 em)) (tip half-width))
              (list (list (pt (- half-width) (* 0.06 em)) (pt tip (* 0.06 em)))
                    (list (pt (- tip head) (* 0.15 em)) (pt tip (* 0.06 em))
                          (pt (- tip head) (* -0.03 em))))))
      (:dot (list (list (pt 0 (* 0.05 em)) (pt 0 (* 0.05 em)))))
      (:ddot (list (list (pt (* -0.12 em) (* 0.05 em)) (pt (* -0.12 em) (* 0.05 em)))
                   (list (pt (* 0.12 em) (* 0.05 em)) (pt (* 0.12 em) (* 0.05 em)))))
      (:tilde (list (loop for i from 0 to 12
                          for u = (/ i 12)
                          collect (pt (* half-width (- (* 2 u) 1))
                                      (+ (* 0.06 em) (* 0.05 em (sin (* 2 pi u))))))))
      (:acute (list (list (pt (* -0.06 em) 0) (pt (* 0.1 em) (* 0.15 em)))))
      (:grave (list (list (pt (* 0.06 em) 0) (pt (* -0.1 em) (* 0.15 em)))))
      (:ring (list (loop with r = (* 0.09 em)
                         for i from 0 to 16
                         for angle = (* 2 pi (/ i 16))
                         collect (pt (* r (cos angle)) (+ r (* r (sin angle)))))))
      (:breve (list (loop for i from 0 to 10
                          for angle = (+ pi (* pi (/ i 10)))
                          collect (pt (* 0.14 em (cos angle))
                                      (+ (* 0.13 em) (* 0.13 em (sin angle))))))))))

(defun layout-accent (canvas atom base level rise x)
  "Lay out MACCENT ATOM: its body with the accent drawn over it (under
   it for \\underline), clear of its ink and of the x-height."
  (let* ((font (math-font base level))
         (em (font-size font))
         (thickness (math-rule-thickness canvas font))
         (kind (maccent-kind atom))
         (wide (maccent-wide atom))
         (body (measure-atom canvas (maccent-body atom) base level))
         (width (second body))
         (body-height (third body))
         (x-height (math-x-height canvas font))
         (gap (+ (* 0.08 em) (/ thickness 2)))
         (under (eq kind :underline))
         (y (if under
                (- (+ (max (fourth body) 0) gap))
                (+ (max body-height x-height) gap)))
         ;; over a slanted letter the accent leans right with it
         (skew (if (and (not wide) (italic-atom-p (maccent-body atom)))
                   (* +italic-slant+ 0.5 body-height)
                   0))
         (cx (+ (/ width 2) skew))
         (half-width (cond (wide (max (/ width 2) (* 0.2 em)))
                           ((eq kind :bar) (max (* 0.4 width) (* 0.2 em)))
                           ((eq kind :vec) (max (* 0.4 width) (* 0.22 em)))
                           (t (* 0.2 em))))
         (strokes (accent-strokes kind cx y half-width em))
         (segments (loop for segment in (first body)
                         collect (shift-segment segment x rise))))
    (dolist (points strokes)
      (push (list :line (if (member kind '(:dot :ddot)) (* 2.2 thickness) thickness)
                  (loop for (px . py) in points
                        collect (cons (+ x px) (+ rise py))))
            segments))
    (let ((top (reduce #'max (mapcar #'cdr (reduce #'append strokes))))
          (bottom (reduce #'min (mapcar #'cdr (reduce #'append strokes)))))
      (values (nreverse segments)
              (+ x width)
              (+ rise (max body-height (+ top (/ thickness 2))))
              (- (max (fourth body) (- (/ thickness 2) bottom)) rise)))))

(defun reflect-strokes (strokes x-left x-right)
  "STROKES mirrored left to right within X-LEFT .. X-RIGHT."
  (loop for points in strokes
        collect (loop for (px . py) in points
                      collect (cons (- (+ x-left x-right) px) py))))

(defun quarter-arc (cx cy r from to &optional (n 6))
  "Points on the circle about (CX,CY) of radius R from angle FROM to TO
   (radians)."
  (loop for i from 0 to n
        for angle = (+ from (* (- to from) (/ i n)))
        collect (cons (+ cx (* r (cos angle))) (+ cy (* r (sin angle))))))

(defun delimiter-width (char span em)
  "The advance of drawn delimiter CHAR spanning SPAN, in canvas units."
  (case char
    ((#\( #\)) (+ (* 0.3 em) (* 0.05 span)))
    ((#\{ #\}) (+ (* 0.4 em) (* 0.03 span)))
    ((#\⟨ #\⟩) (+ (* 0.3 em) (* 0.08 span)))
    ((#\/ #\\) (+ (* 0.3 em) (* 0.15 span)))
    (#\| (* 0.25 em))
    (#\‖ (* 0.37 em))
    (t (* 0.33 em))))                  ; brackets, floors, ceilings

(defun delimiter-strokes (char x width top bottom em)
  "The polylines of delimiter CHAR drawn from TOP to BOTTOM in the
   WIDTH from X, or NIL for an unknown one."
  (let* ((pad (* 0.08 em))
         (l (+ x pad))
         (r (- (+ x width) pad))
         (mid (/ (+ top bottom) 2))
         (span (- top bottom))
         (center (/ (+ l r) 2)))
    (flet ((pt (px py) (cons px py)))
      (case char
        (#\( (list (loop for i from 0 to 24
                         for u = (/ i 24)
                         collect (pt (- r (* (- r l) (sin (* pi u))))
                                     (- top (* u span))))))
        (#\[ (list (list (pt r top) (pt l top) (pt l bottom) (pt r bottom))))
        (#\{ (let* ((m center)
                    (radius (min (- r m) (/ span 4))))
               (list (append (quarter-arc r (- top radius) radius (/ pi 2) pi)
                             (quarter-arc (- m radius) (+ mid radius) radius 0 (- (/ pi 2)))
                             (quarter-arc (- m radius) (- mid radius) radius (/ pi 2) 0)
                             (quarter-arc r (+ bottom radius) radius pi (* 1.5 pi))))))
        (#\⟨ (list (list (pt r top) (pt l mid) (pt r bottom))))
        (#\⌊ (list (list (pt l top) (pt l bottom) (pt r bottom))))
        (#\⌈ (list (list (pt l bottom) (pt l top) (pt r top))))
        (#\| (list (list (pt center top) (pt center bottom))))
        (#\‖ (let ((d (* 0.06 em)))
               (list (list (pt (- center d) top) (pt (- center d) bottom))
                     (list (pt (+ center d) top) (pt (+ center d) bottom)))))
        (#\/ (list (list (pt l bottom) (pt r top))))
        (#\\ (list (list (pt l top) (pt r bottom))))
        ((#\) #\] #\} #\⟩ #\⌋ #\⌉)
         (reflect-strokes (delimiter-strokes (cdr (assoc char '((#\) . #\() (#\] . #\[)
                                                               (#\} . #\{) (#\⟩ . #\⟨)
                                                               (#\⌋ . #\⌊) (#\⌉ . #\⌈))))
                                             x width top bottom em)
                          l r))))))

(defun layout-delimiter (canvas char span font rise x)
  "Lay out delimiter CHAR (NIL for none) SPAN high, centered on the math
   axis: the font's own character if that is tall enough (or SPAN is
   NIL), else drawn as lines.  Values as LAYOUT-STRING's."
  (if (null char)
      (values '() (+ x (* 0.12 (font-size font))) rise (- rise))
      (multiple-value-bind (segments end height depth)
          (layout-string canvas (string char) font rise x)
        (let ((natural (+ height depth)))
          (if (or (null span) (<= span (* 1.05 natural)))
              (values segments end height depth)
              (let* ((em (font-size font))
                     (thickness (math-rule-thickness canvas font))
                     (axis (math-axis-height canvas font))
                     (top (+ rise axis (/ span 2)))
                     (bottom (+ rise axis (- (/ span 2))))
                     (width (delimiter-width char span em))
                     (strokes (delimiter-strokes char x width top bottom em)))
                (values (loop for points in strokes
                              collect (list :line thickness points))
                        (+ x width)
                        (+ top (/ thickness 2))
                        (- (/ thickness 2) bottom))))))))

(defun layout-delimited (canvas atom base level rise x)
  "Lay out MDELIMITED ATOM: its body between delimiters grown to cover
   it, as TeX sizes them, with any \\middle delimiters as tall."
  (let* ((font (math-font base level))
         (em (font-size font))
         (axis (math-axis-height canvas font))
         (body (let ((*middle-delimiter-span* nil))
                 (measure-atom canvas (mdelimited-body atom) base level)))
         (reach (* 2 (max (- (third body) axis) (+ (fourth body) axis))))
         (span (max (* 0.901 reach) (- reach (* 0.5 em)))))
    (multiple-value-bind (left-segments x1 left-height left-depth)
        (layout-delimiter canvas (mdelimited-left atom) span font rise x)
      (multiple-value-bind (body-segments x2 body-height body-depth)
          (let ((*middle-delimiter-span* span))
            (layout-atom canvas (mdelimited-body atom) base level rise x1))
        (multiple-value-bind (right-segments x3 right-height right-depth)
            (layout-delimiter canvas (mdelimited-right atom) span font rise x2)
          (values (append left-segments body-segments right-segments)
                  x3
                  (max left-height body-height right-height)
                  (max left-depth body-depth right-depth)))))))

(defparameter +matrix-row-height+ 0.72
  "Least height of a matrix row above its baseline, in em.")
(defparameter +matrix-row-depth+ 0.28
  "Least depth of a matrix row below its baseline, in em.")
(defparameter +matrix-row-gap+ 0.2
  "Space between matrix rows, in em.")

(defun layout-matrix (canvas atom base level rise x)
  "Lay out MMATRIX ATOM: its cells in columns as wide as their widest
   cell and rows as tall as their tallest, centered on the math axis,
   between delimiters as tall as the matrix."
  (let* ((font (math-font base level))
         (em (font-size font))
         (axis (math-axis-height canvas font))
         (cell-level (if (mmatrix-small atom) (1+ level) level))
         (scale (if (mmatrix-small atom) 0.7 1))
         (rows (loop for row in (mmatrix-rows atom)
                     collect (loop for cell in row
                                   collect (measure-atom canvas cell base cell-level))))
         (columns (reduce #'max rows :key #'length :initial-value 0))
         (widths (loop for j below columns
                       collect (loop for row in rows
                                     maximize (if (< j (length row))
                                                  (second (nth j row))
                                                  0))))
         (heights (loop for row in rows
                        collect (reduce #'max row :key #'third
                                                  :initial-value (* scale +matrix-row-height+ em))))
         (depths (loop for row in rows
                       collect (reduce #'max row :key #'fourth
                                                 :initial-value (* scale +matrix-row-depth+ em))))
         (gap (* scale +matrix-row-gap+ em))
         (column-gap (* (mmatrix-column-gap atom) em))
         (total (+ (reduce #'+ heights) (reduce #'+ depths)
                   (* gap (max 0 (1- (length rows))))))
         (top (+ axis (/ total 2)))
         (span (+ total (* 0.2 em)))
         (side (* 0.2 em))
         (segments '()))
    (multiple-value-bind (left-segments grid-x left-height left-depth)
        (layout-delimiter canvas (mmatrix-left atom) span font rise x)
      (incf grid-x side)
      ;; the cells, row by row
      (loop with baseline = top
            for row in rows
            for height in heights
            for depth in depths
            do (decf baseline height)
               (loop with cell-x = grid-x
                     for cell in row
                     for width in widths
                     for j from 0
                     for align = (or (nth j (mmatrix-aligns atom)) :center)
                     do (let ((offset (ecase align
                                        (:left 0)
                                        (:center (/ (- width (second cell)) 2))
                                        (:right (- width (second cell))))))
                          (dolist (segment (first cell))
                            (push (shift-segment segment (+ cell-x offset) (+ rise baseline))
                                  segments)))
                        (incf cell-x (+ width column-gap)))
               (decf baseline (+ depth gap)))
      (let ((grid-end (+ grid-x (reduce #'+ widths)
                         (* column-gap (max 0 (1- columns)))
                         side)))
        (multiple-value-bind (right-segments end right-height right-depth)
            (layout-delimiter canvas (mmatrix-right atom) span font rise grid-end)
          (values (append left-segments (nreverse segments) right-segments)
                  end
                  (max left-height right-height (+ rise top))
                  (max left-depth right-depth (- total top rise))))))))

(defparameter +synthesized-characters+
  '((#\Å #\A :ring) (#\å #\a :ring)
    (#\Ä #\A :ddot) (#\ä #\a :ddot) (#\Ö #\O :ddot) (#\ö #\o :ddot)
    (#\Ü #\U :ddot) (#\ü #\u :ddot) (#\ë #\e :ddot) (#\Ë #\E :ddot)
    (#\É #\E :acute) (#\é #\e :acute) (#\á #\a :acute) (#\ó #\o :acute)
    (#\ú #\u :acute) (#\ý #\y :acute) (#\Á #\A :acute) (#\Ó #\O :acute)
    (#\È #\E :grave) (#\è #\e :grave) (#\à #\a :grave) (#\ò #\o :grave)
    (#\ù #\u :grave) (#\À #\A :grave)
    (#\Ê #\E :hat) (#\ê #\e :hat) (#\â #\a :hat) (#\ô #\o :hat)
    (#\û #\u :hat)
    (#\Ñ #\N :tilde) (#\ñ #\n :tilde))
  "Accented letters a Hershey font draws as its base letter with an
   accent drawn over it, when it lacks them: (CHARACTER BASE ACCENT).")

(defparameter +hershey-italic-fonts+
  '("timesi" "timesib" "scripts" "scriptc" "cursive")
  "Slanted Hershey fonts, over whose letters accents lean right.")

(defun synthesized-character (canvas char font)
  "The +SYNTHESIZED-CHARACTERS+ entry for CHAR if FONT is a Hershey font
   that lacks CHAR but has its base letter, else NIL."
  (let ((entry (assoc char +synthesized-characters+)))
    (and entry
         (typep font 'hershey-font)
         (progn (apply-font canvas font)
                (and (not (glyph-present-p canvas char))
                     (glyph-present-p canvas (second entry))))
         entry)))

(defun layout-synthesized (canvas entry font rise x)
  "Lay out a synthesized letter, ENTRY of +SYNTHESIZED-CHARACTERS+, in
   FONT: its base letter and the accent over it.  Values as
   LAYOUT-STRING's."
  (destructuring-bind (char base kind) entry
    (declare (ignore char))
    (multiple-value-bind (segments end height depth)
        (layout-string canvas (string base) font rise x)
      (let* ((em (font-size font))
             (thickness (math-rule-thickness canvas font))
             (letter-height (- height rise))
             (gap (+ (* (if (eq kind :ring) 0.02 0.07) em) (/ thickness 2)))
             (y (+ (max letter-height (math-x-height canvas font)) gap))
             (skew (if (member (hershey-font-name font) +hershey-italic-fonts+
                               :test #'string=)
                       (* +italic-slant+ 0.5 letter-height)
                       0))
             (strokes (accent-strokes kind (+ (/ (- end x) 2) skew) y (* 0.2 em) em))
             (accent (loop for points in strokes
                           collect (list :line (if (eq kind :ddot)
                                                   (* 2.2 thickness)
                                                   thickness)
                                         (loop for (px . py) in points
                                               collect (cons (+ x px) (+ rise py))))))
             (top (reduce #'max (mapcar #'cdr (reduce #'append strokes)))))
        (values (append segments accent)
                end
                (max height (+ rise top (/ thickness 2)))
                depth)))))

(defun layout-math (canvas math font rise x)
  "Lay out MATH-TEXT MATH in FONT, its baseline RISE above the text's,
   from X.  Return values SEGMENTS (as LAYOUT-STRING's), the X after
   it, and its ink HEIGHT and DEPTH."
  (layout-atoms canvas (math-text-atoms math) font 0 rise x))
