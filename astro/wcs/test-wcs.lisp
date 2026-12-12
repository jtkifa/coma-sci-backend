;; ad hoc tests for the pure-Lisp WCS package, checked against WCSLIB
;;
;; usage:
;;   (asdf:load-system "wcslib")  ;; the C library, used as the reference
;;                                ;; (it also loads cfitsio, used for SIP)
;;   (asdf:load-system "wcs")
;;   (load (asdf:system-relative-pathname "wcs" "test-wcs.lisp"))
;;   (wcs-tests:run-tests)   ;; returns T if all pass

(defpackage #:wcs-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:wcs-tests)

(defvar *failures* nil)
(defvar *n-checks* 0)

(defmacro check (name form)
  `(progn
     (incf *n-checks*)
     (let ((result (handler-case ,form
		     (error (e) (format nil "ERROR: ~A" e)))))
       (when (not (eq result t))
	 (push (list ,name result) *failures*)
	 (format t "FAIL: ~A~@[ -- ~A~]~%" ,name
		 (when (stringp result) result))))))

;; a reproducible random state, so a failure can be repeated
(defvar *rs* #+sbcl (sb-ext:seed-random-state 12345) #-sbcl (make-random-state t))

(defun rand-pixel (range)
  (+ 1000d0 (- (random (* 2 range) *rs*) range)))

(defun arcsec-apart (ra1 dec1 ra2 dec2)
  "Rough separation in arcsec of two nearby points, RA wrapped."
  (let ((dra (- (mod (+ (- ra1 ra2) 180d0) 360d0) 180d0)))
    (* 3600d0 (sqrt (+ (expt (* dra (cos (* dec2 (/ pi 180)))) 2)
		       (expt (- dec1 dec2) 2))))))

(defparameter *cd* '(-7.5d-5 1d-6 1.2d-6 7.4d-5)) ;; ~0.27"/pix, N up E left

(defun dvec (list)
  (coerce (mapcar (lambda (x) (float x 1d0)) list)
	  '(simple-array double-float (*))))

(defun make-pair (proj crval1 crval2 &key (cd *cd*) pv1 pv2)
  "Return (VALUES LISP-WCS WCSLIB-WCS) describing the same projection,
with CRPIX=(1000,1000)."
  (let ((lw (ecase proj
	      (:tan (wcs:make-wcs-radec-tan))
	      (:sin (wcs:make-wcs-radec-sin))
	      (:tpv (wcs:make-wcs-radec-tan-tpv :pv1vec (dvec pv1)
						:pv2vec (dvec pv2)))))
	(cw (wcslib:make-celestial-wcs
	     crval1 crval2 1000d0 1000d0 :cd cd
	     :projection (ecase proj (:tan "TAN") (:sin "SIN") (:tpv "TPV"))
	     :pv (when (eq proj :tpv)
		   (append
		    (loop for v in pv1 for m from 0
			  unless (zerop v) collect (list 1 m v))
		    (loop for v in pv2 for m from 0
			  unless (zerop v) collect (list 2 m v)))))))
    (setf (wcs:wcs-2d-crval1 lw) (float crval1 1d0)
	  (wcs:wcs-2d-crval2 lw) (float crval2 1d0)
	  (wcs:wcs-2d-crpix1 lw) 1000d0
	  (wcs:wcs-2d-crpix2 lw) 1000d0
	  (wcs:wcs-2d-cd1_1 lw) (float (first cd) 1d0)
	  (wcs:wcs-2d-cd1_2 lw) (float (second cd) 1d0)
	  (wcs:wcs-2d-cd2_1 lw) (float (third cd) 1d0)
	  (wcs:wcs-2d-cd2_2 lw) (float (fourth cd) 1d0))
    (values lw cw)))

(defun worst-disagreement (lw cw &key (n 500) (range 2000d0))
  "Over N random pixels, return (VALUES MAX-SKY-ERR/ARCSEC MAX-PIX-ERR
RA-ALWAYS-IN-RANGE) comparing LW (pure Lisp) with CW (WCSLIB), for
both pixel->sky and sky->pixel.  An error gives 1d99 for both, so the
check fails rather than stopping the tests."
  (handler-case (%worst-disagreement lw cw n range)
    (error (e)
      (format t "ERROR comparing WCSs: ~A~%" e)
      (values 1d99 1d99 nil))))

(defun %worst-disagreement (lw cw n range)
  (loop with max-sky = 0d0 and max-pix = 0d0 and ra-ok = t
	repeat n
	for px = (rand-pixel range)
	for py = (rand-pixel range)
	do (multiple-value-bind (ra1 dec1) (wcs:wcs-convert-pix-xy-to-ra-dec lw px py)
	     (multiple-value-bind (ra2 dec2) (wcslib:pixel-to-world-lat-lon cw px py)
	       (when (not (and (<= 0d0 ra1) (< ra1 360d0)))
		 (setf ra-ok nil))
	       (setf max-sky (max max-sky (arcsec-apart ra1 dec1 ra2 dec2)))
	       ;; sky->pixel, starting from WCSLIB's sky position
	       (multiple-value-bind (qx qy) (wcs:wcs-convert-ra-dec-to-pix-xy lw ra2 dec2)
		 (setf max-pix (max max-pix (abs (- qx px)) (abs (- qy py)))))))
	finally (return (values max-sky max-pix ra-ok))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *pointings*
  ;; ordinary, both sides of RA=0, and near both poles
  '((10 20) (359.95 -30) (0.02 45) (200 89.9) (120 -89.95)))

(defun test-simple-projections ()
  (dolist (proj '(:tan :sin))
    (dolist (p *pointings*)
      (multiple-value-bind (lw cw) (make-pair proj (first p) (second p))
	(multiple-value-bind (sky pix ra-ok) (worst-disagreement lw cw)
	  (let ((name (format nil "~A at ~A" proj p)))
	    (check (format nil "~A: pixel->sky matches WCSLIB (worst ~,2E\")" name sky)
		   (< sky 1d-5))
	    ;; near the poles the pure-Lisp inverse loses a little precision
	    (check (format nil "~A: sky->pixel matches WCSLIB (worst ~,2E px)" name pix)
		   (< pix 1d-4))
	    (check (format nil "~A: RA is in [0,360)" name)
		   ra-ok)))))))

(defun test-ra-wrapping ()
  ;; field straddling RA=0: pixels on either side of CRPIX give RAs
  ;; just above 0 and just below 360, never negative or >= 360
  (let ((lw (make-pair :tan 0d0 0d0)))
    (multiple-value-bind (ra-east) (wcs:wcs-convert-pix-xy-to-ra-dec lw 0d0 1000d0)
      (multiple-value-bind (ra-west) (wcs:wcs-convert-pix-xy-to-ra-dec lw 2000d0 1000d0)
	(check "RA east of RA=0 is small and positive"
	       (< 0d0 ra-east 1d0))
	(check "RA west of RA=0 is just below 360"
	       (< 359d0 ra-west 360d0))))
    (multiple-value-bind (ra) (wcs:wcs-convert-pix-xy-to-ra-dec lw 1000d0 1000d0)
      (check "RA at CRPIX with CRVAL1=0 is 0, not 360"
	     (= ra 0d0)))))

(defun tpv-term-power (j)
  "Total power of xi,eta,r in TPV term J, from the TPV registry."
  (cond ((= j 0) 0)
	((<= j 3) 1) ((<= j 6) 2) ((<= j 11) 3) ((<= j 16) 4)
	((<= j 23) 5) ((<= j 30) 6) (t 7)))

(defun test-tpv-each-term ()
  ;; turn on one TPV term at a time, on each axis, sized to move points
  ;; at the field edge by a few arcsec, and compare with WCSLIB.  This
  ;; checks every row of the coefficient table.
  (let ((edge 0.15d0)) ;; deg from centre at 2000 px
    (dolist (axis '(1 2))
      (loop for j from 0 below 40
	    for coeff = (/ 1d-3 (expt edge (tpv-term-power j)))
	    for pv = (let ((v (make-list 40 :initial-element 0d0)))
		       (setf (nth 1 v) 1d0)
		       (incf (nth j v) coeff)
		       v)
	    for linear = (let ((v (make-list 40 :initial-element 0d0)))
			   (setf (nth 1 v) 1d0)
			   v)
	    do (multiple-value-bind (lw cw)
		   (if (= axis 1)
		       (make-pair :tpv 10 20 :pv1 pv :pv2 linear)
		       (make-pair :tpv 10 20 :pv1 linear :pv2 pv))
		 (multiple-value-bind (sky pix) (worst-disagreement lw cw :n 100)
		   (check (format nil "TPV PV~D_~D: pixel->sky matches WCSLIB (worst ~,2E\")"
				  axis j sky)
			  (< sky 1d-5))
		   (check (format nil "TPV PV~D_~D: sky->pixel matches WCSLIB (worst ~,2E px)"
				  axis j pix)
			  (< pix 1d-4))))))))

(defun test-build-wcs-radec-tan ()
  ;; north up, east left: moving north increases y, moving east decreases x
  (let ((w (wcs:build-wcs-radec-tan 0.3d0 0 :left :crval1 50 :crval2 10
						 :crpix1 100 :crpix2 100)))
    (check "build-wcs-radec-tan: pixel scale"
	   (< (abs (- (wcs:get-pixel-scale-for-wcs w) 0.3d0)) 1d-12))
    (multiple-value-bind (x y) (wcs:wcs-convert-ra-dec-to-pix-xy w 50d0 10.01d0)
      (check "build-wcs-radec-tan: north is +y"
	     (and (< (abs (- x 100d0)) 1d-6) (> y 100d0))))
    (multiple-value-bind (x y) (wcs:wcs-convert-ra-dec-to-pix-xy w 50.01d0 10d0)
      (check "build-wcs-radec-tan: east is -x"
	     (and (< x 100d0) (< (abs (- y 100d0)) 1d-2))))))

(defun test-field-info ()
  ;; the orientation described in the MAKE-TAN-PROJ-WCS-FROM-FIELD-INFO
  ;; docstring: North turned from +Y towards East by POSITION-ANGLE
  (flet ((north-and-east (pa sx)
	   (let ((w (wcs:make-tan-proj-wcs-from-field-info 50 10 pa 100 100 sx 0.3 2000)))
	     (flet ((dir (ra dec)
		      (multiple-value-bind (x y) (wcs:wcs-convert-ra-dec-to-pix-xy w ra dec)
			(let ((n (sqrt (+ (expt (- x 100) 2) (expt (- y 100) 2)))))
			  (list (/ (- x 100) n) (/ (- y 100) n))))))
	       (values (dir 50d0 10.01d0)
		       (dir (+ 50d0 (/ 0.01d0 (cos (* 10 (/ pi 180))))) 10d0)))))
	 (near (a b) (every (lambda (p q) (< (abs (- p q)) 1d-3)) a b)))
    (multiple-value-bind (north east) (north-and-east 0 -0.3)
      (check "field-info: PA=0, negative x scale is North up, East left"
	     (and (near north '(0 1)) (near east '(-1 0)))))
    (multiple-value-bind (north east) (north-and-east 0 0.3)
      (declare (ignore north))
      (check "field-info: positive x scale puts East at +X"
	     (near east '(1 0))))
    (multiple-value-bind (north east) (north-and-east 30 -0.3)
      (check "field-info: PA=30 turns North towards East (docstring example)"
	     (and (near north '(-0.5 0.866)) (near east '(-0.866 -0.5)))))))

(defun test-linear-1d ()
  (let ((w (wcs:make-wcs-linear :crval1 5000d0 :crpix1 10d0 :cdelt1 2.5d0)))
    (check "1d linear: p->x" (= (wcs:wcs-convert-p-to-x w 12) 5005d0))
    (check "1d linear: x->p" (= (wcs:wcs-convert-x-to-p w 5005d0) 12d0))))

(defun test-far-side ()
  ;; a point more than 90 deg from the centre is put where a point at 90
  ;; deg in the same direction would be: far off the image for TAN, on
  ;; the limb for SIN.  Before this, TAN put a near-antipodal point
  ;; inside a 2000x2000 image.
  (let ((far-ra 190.02d0) (far-dec -20.02d0)) ;; ~180 deg from (10,20)
    (dolist (proj '(:tan :sin :tpv))
      (let ((lw (make-pair proj 10 20 :pv1 '(0 1 0 0 0 0.5) :pv2 '(0 1))))
	(multiple-value-bind (x y) (wcs:wcs-convert-ra-dec-to-pix-xy lw far-ra far-dec)
	  (check (format nil "~A: point 180 deg away is far off the image (~,1E ~,1E)"
			 proj x y)
		 (> (max (abs (- x 1000d0)) (abs (- y 1000d0))) 1d5)))))
    ;; SIN: beyond 90 deg gives the same answer as 90 deg in that direction
    (let ((lw (make-pair :sin 10 0)))
      (multiple-value-bind (x1 y1) (wcs:wcs-convert-ra-dec-to-pix-xy lw 100d0 0d0)
	(multiple-value-bind (x2 y2) (wcs:wcs-convert-ra-dec-to-pix-xy lw 130d0 0d0)
	  (check "SIN: 120 deg east gives the same pixel as 90 deg east"
		 (and (< (abs (- x1 x2)) 1d-6) (< (abs (- y1 y2)) 1d-6))))))))

;; SIP: write a FITS header, and read it with both cfitsio (pure Lisp
;; WCS) and WCSLIB, so the cfitsio SIP reader is checked too

(defparameter *sip-headers*
  ;; corrections of a few pixels at 2000 px from CRPIX
  '(("A_ORDER" 3) ("A_2_0" 1.2d-6) ("A_1_1" -8d-7) ("A_0_2" 5d-7)
    ("A_3_0" 4d-10) ("A_1_2" -3d-10)
    ("B_ORDER" 3) ("B_2_0" -6d-7) ("B_1_1" 9d-7) ("B_0_2" 1.1d-6)
    ("B_2_1" 2d-10) ("B_0_3" -5d-10)))

(defparameter *sip-reverse-headers*
  ;; a rough reverse, as AP,BP in real headers are only fits anyway
  '(("AP_ORDER" 2) ("AP_2_0" -1.2d-6) ("AP_1_1" 8d-7) ("AP_0_2" -5d-7)
    ("BP_ORDER" 2) ("BP_2_0" 6d-7) ("BP_1_1" -9d-7) ("BP_0_2" -1.1d-6)))

(defun temp-fits-name ()
  (format nil "~A/wcs-test-~D.fits"
	  (string-right-trim "/" (or (uiop:getenv "TMPDIR") "/tmp"))
	  (random 1000000000 (make-random-state t))))

(defun call-with-fits-wcs-pair (proj extra-headers fn &key (crval2 20d0))
  "Write a FITS file with a WCS of projection PROJ (eg \"TAN-SIP\") at
CRVAL (10,CRVAL2), CRPIX (1000,1000) and EXTRA-HEADERS, and call FN with
the WCS read by cfitsio, the WCS read by WCSLIB, and the file name."
  (let ((fits-file (temp-fits-name)))
    (unwind-protect
	 (progn
	   (cf:write-2d-image-to-new-fits-file
	    (make-array '(20 20) :element-type 'single-float :initial-element 0.0)
	    fits-file :overwrite t
	    :headers (append
		      `(("CTYPE1" ,(format nil "RA---~A" proj))
			("CTYPE2" ,(format nil "DEC--~A" proj))
			("CRVAL1" 10d0) ("CRVAL2" ,crval2)
			("CRPIX1" 1000d0) ("CRPIX2" 1000d0)
			("CD1_1" ,(first *cd*)) ("CD1_2" ,(second *cd*))
			("CD2_1" ,(third *cd*)) ("CD2_2" ,(fourth *cd*)))
		      extra-headers))
	   (funcall fn (cf:read-wcs fits-file)
		    (wcslib:read-wcs-from-fits-file fits-file)
		    fits-file))
      (when (probe-file fits-file) (delete-file fits-file)))))

(defun call-with-sip-wcs-pair (extra-headers fn)
  "Write a TAN-SIP FITS file, and call FN with the WCS read by cfitsio
and by WCSLIB."
  (call-with-fits-wcs-pair "TAN-SIP" (append *sip-headers* extra-headers)
			   (lambda (lw cw file)
			     (declare (ignore file))
			     (funcall fn lw cw))))

(defun test-sip ()
  (dolist (case '((nil "SIP without AP,BP") (t "SIP with AP,BP")))
    (destructuring-bind (reverse name) case
      (call-with-sip-wcs-pair
       (when reverse *sip-reverse-headers*)
       (lambda (lw cw)
	 (check (format nil "~A: cfitsio reads a WCS-RADEC-TAN-SIP" name)
		(wcs:wcs-radec-tan-sip-p lw))
	 (check (format nil "~A: AP,BP read only when present" name)
		(eq (not (null (wcs:wcs-radec-tan-sip-ap lw))) reverse))
	 (multiple-value-bind (sky pix) (worst-disagreement lw cw)
	   (check (format nil "~A: pixel->sky matches WCSLIB (worst ~,2E\")" name sky)
		  (< sky 1d-5))
	   (check (format nil "~A: sky->pixel matches WCSLIB (worst ~,2E px)" name pix)
		  (< pix 1d-6)))
	 ;; the distortion is really applied: away from CRPIX the SIP
	 ;; answer differs from plain TAN by pixels
	 (let ((plain (wcs:make-wcs-radec-tan)))
	   (setf (wcs:wcs-2d-crval1 plain) 10d0 (wcs:wcs-2d-crval2 plain) 20d0
		 (wcs:wcs-2d-crpix1 plain) 1000d0 (wcs:wcs-2d-crpix2 plain) 1000d0
		 (wcs:wcs-2d-cd1_1 plain) (first *cd*) (wcs:wcs-2d-cd1_2 plain) (second *cd*)
		 (wcs:wcs-2d-cd2_1 plain) (third *cd*) (wcs:wcs-2d-cd2_2 plain) (fourth *cd*))
	   (multiple-value-bind (ra1 dec1) (wcs:wcs-convert-pix-xy-to-ra-dec lw 3000d0 3000d0)
	     (multiple-value-bind (ra2 dec2) (wcs:wcs-convert-pix-xy-to-ra-dec plain 3000d0 3000d0)
	       (check (format nil "~A: differs from plain TAN at the corner" name)
		      (> (arcsec-apart ra1 dec1 ra2 dec2) 0.5d0)))))
	 ;; a point on the far side of the sky is still far off the image
	 (multiple-value-bind (x y) (wcs:wcs-convert-ra-dec-to-pix-xy lw 190.02d0 -20.02d0)
	   (check (format nil "~A: point 180 deg away is far off the image" name)
		  (> (max (abs (- x 1000d0)) (abs (- y 1000d0))) 1d5))))))))

;; TPV defaults: missing PV1_1, PV2_1 are 1, other coefficients 0.
;; WCSLIB does not apply them, so it is given the explicit equivalent.
(defun test-tpv-defaults ()
  ;; empty PV vectors are plain TAN
  (multiple-value-bind (lw cw) (make-pair :tan 10 20)
    (declare (ignore lw))
    (let ((tpv (make-pair :tpv 10 20 :pv1 nil :pv2 nil)))
      (multiple-value-bind (sky pix) (worst-disagreement tpv cw)
	(check (format nil "TPV with empty PV vectors is plain TAN (worst ~,2E\", ~,2E px)"
		       sky pix)
	       (and (< sky 1d-5) (< pix 1d-4))))))
  ;; a header missing PV1_1 or all of PV2, read by cfitsio, against WCSLIB
  ;; given the same header with the defaults written out
  (let ((explicit '(("PV1_1" 1d0) ("PV2_1" 1d0) ("PV1_5" 0.5d0))))
    (dolist (case '(((("PV1_5" 0.5d0)) "PV1_5 only")
		    ((("PV1_1" 1d0) ("PV1_5" 0.5d0)) "no PV2")
		    ((("PV2_1" 1d0) ("PV1_5" 0.5d0)) "no PV1_1")))
      (destructuring-bind (headers name) case
	(call-with-fits-wcs-pair
	 "TPV" headers
	 (lambda (lw cw-raw file)
	   (declare (ignore cw-raw file))
	   (call-with-fits-wcs-pair
	    "TPV" explicit
	    (lambda (lw-explicit cw file)
	      (declare (ignore lw-explicit file))
	      (multiple-value-bind (sky pix) (worst-disagreement lw cw :n 200)
		(check (format nil "TPV header with ~A uses the defaults (worst ~,2E\", ~,2E px)"
			       name sky pix)
		       (and (< sky 1d-5) (< pix 1d-4))))))))))
    ;; writing: a vector without PV1_1 is written with PV1_1 = 1, so
    ;; WCSLIB reads the file the same way
    (call-with-fits-wcs-pair
     "TAN" nil
     (lambda (lw cw file)
       (declare (ignore lw cw))
       (let ((tpv (make-pair :tpv 10 20 :pv1 '(0d0) :pv2 '(0d0 1d0 0d0 0d0 0d0 0.5d0))))
	 (cf:write-wcs tpv file)
	 (let ((keys (mapcar #'first (cf:read-fits-header-list file))))
	   (check "TPV writer writes PV1_1 when the vector lacks it"
		  (and (member "PV1_1" keys :test #'string-equal) t)))
	 (multiple-value-bind (sky pix)
	     (worst-disagreement tpv (wcslib:read-wcs-from-fits-file file) :n 200)
	   (check (format nil "TPV written by cfitsio reads the same in WCSLIB (worst ~,2E\", ~,2E px)"
			  sky pix)
		  (and (< sky 1d-5) (< pix 1d-4)))))))))

;; world xy is the projection plane, including any distortion
(defun check-world-xy (lw name &key (distorted nil) (n 300) (range 2000d0))
  (loop with max-sky-world = 0d0 and max-roundtrip = 0d0
	and max-linear-diff = 0d0
	repeat n
	for px = (rand-pixel range)
	for py = (rand-pixel range)
	do (multiple-value-bind (wx wy) (wcs:wcs-convert-pix-xy-to-world-xy lw px py)
	     ;; same as projecting the pixel's sky position
	     (multiple-value-bind (ra dec) (wcs:wcs-convert-pix-xy-to-ra-dec lw px py)
	       (multiple-value-bind (sx sy) (wcs:wcs-convert-ra-dec-to-world-xy lw ra dec)
		 (setf max-sky-world (max max-sky-world
					  (* 3600 (abs (- sx wx))) (* 3600 (abs (- sy wy)))))))
	     ;; and the inverse gives the pixel back
	     (multiple-value-bind (qx qy) (wcs:wcs-convert-world-xy-to-pix-xy lw wx wy)
	       (setf max-roundtrip (max max-roundtrip (abs (- qx px)) (abs (- qy py)))))
	     ;; compared with the linear part alone, CD.(pixel-CRPIX)
	     (let* ((u (- px (wcs:wcs-2d-crpix1 lw))) (v (- py (wcs:wcs-2d-crpix2 lw)))
		    (lx (+ (* (wcs:wcs-2d-cd1_1 lw) u) (* (wcs:wcs-2d-cd1_2 lw) v)))
		    (ly (+ (* (wcs:wcs-2d-cd2_1 lw) u) (* (wcs:wcs-2d-cd2_2 lw) v))))
	       (setf max-linear-diff (max max-linear-diff
					  (* 3600 (abs (- lx wx))) (* 3600 (abs (- ly wy)))))))
	finally
	   (check (format nil "~A: pixel->world matches sky->world (worst ~,2E\")"
			  name max-sky-world)
		  (< max-sky-world 1d-6))
	   (check (format nil "~A: world->pixel inverts pixel->world (worst ~,2E px)"
			  name max-roundtrip)
		  (< max-roundtrip 1d-6))
	   (if distorted
	       (check (format nil "~A: world xy includes the distortion (up to ~,2F\")"
			      name max-linear-diff)
		      (> max-linear-diff 0.5d0))
	       (check (format nil "~A: world xy is CD.(pixel-CRPIX) (worst ~,2E\")"
			      name max-linear-diff)
		      (< max-linear-diff 1d-9)))))

(defun test-world-xy ()
  (check-world-xy (make-pair :tan 10 20) "world xy, TAN")
  (check-world-xy (make-pair :sin 10 20) "world xy, SIN")
  (check-world-xy (make-pair :tan 359.95 -30) "world xy, TAN across RA=0")
  (check-world-xy (make-pair :tpv 10 20 :pv1 '(0 1.001 0.002 0 0 0.5) :pv2 '(0 1 0 0 0.3))
		  "world xy, TPV" :distorted t)
  (call-with-sip-wcs-pair nil (lambda (lw cw)
				(declare (ignore cw))
				(check-world-xy lw "world xy, SIP" :distorted t)))
  ;; sky->world is the projection alone: CRVAL itself is (0,0)
  (multiple-value-bind (x y)
      (wcs:wcs-convert-ra-dec-to-world-xy
       (make-pair :tpv 10 20 :pv1 '(0 1 0 0 0 0.5) :pv2 '(0 1)) 10d0 20d0)
    (check "world xy of CRVAL is (0,0)" (and (< (abs x) 1d-14) (< (abs y) 1d-14)))))

;; the third value of the protocol: T if the point could be converted
(defun test-ok-value ()
  (flet ((third-value (form-thunk) (nth-value 2 (funcall form-thunk))))
    (dolist (proj '(:tan :sin :tpv))
      (let ((lw (make-pair proj 10 20 :pv1 '(0 1 0 0 0 0.5) :pv2 '(0 1))))
	(check (format nil "~A: OK is T for an ordinary point, all five functions" proj)
	       (every #'identity
		      (list (third-value (lambda () (wcs:wcs-convert-pix-xy-to-ra-dec lw 1500 900)))
			    (third-value (lambda () (wcs:wcs-convert-ra-dec-to-pix-xy lw 10.1 20.1)))
			    (third-value (lambda () (wcs:wcs-convert-pix-xy-to-world-xy lw 1500 900)))
			    (third-value (lambda () (wcs:wcs-convert-world-xy-to-pix-xy lw 0.01 -0.02)))
			    (third-value (lambda () (wcs:wcs-convert-ra-dec-to-world-xy lw 10.1 20.1))))))
	(check (format nil "~A: OK is NIL for a point 180 deg away" proj)
	       (and (null (third-value (lambda () (wcs:wcs-convert-ra-dec-to-pix-xy lw 190.02 -20.02))))
		    (null (third-value (lambda () (wcs:wcs-convert-ra-dec-to-world-xy lw 190.02 -20.02))))))))
    (call-with-sip-wcs-pair nil
     (lambda (lw cw)
       (declare (ignore cw))
       (check "SIP: OK is T for an ordinary point, NIL 180 deg away"
	      (and (third-value (lambda () (wcs:wcs-convert-ra-dec-to-pix-xy lw 10.1 20.1)))
		   (third-value (lambda () (wcs:wcs-convert-pix-xy-to-ra-dec lw 1500 900)))
		   (null (third-value (lambda () (wcs:wcs-convert-ra-dec-to-pix-xy lw 190.02 -20.02))))))))
    ;; SIN: a pixel beyond the limb gives the limb and NIL, not an error
    (let ((lw (make-pair :sin 10 20 :cd '(-0.1d0 0d0 0d0 0.1d0)))) ;; limb at 573 px
      (multiple-value-bind (ra dec ok) (wcs:wcs-convert-pix-xy-to-ra-dec lw 1700 1000)
	(check "SIN: pixel beyond the limb gives OK=NIL and a position on the limb"
	       (and (null ok) (realp ra) (realp dec)
		    ;; on the limb: 90 deg from CRVAL
		    (< (abs (- (* (/ 180 pi)
				  (acos (+ (* (sin (* dec (/ pi 180))) (sin (* 20 (/ pi 180))))
					   (* (cos (* dec (/ pi 180))) (cos (* 20 (/ pi 180)))
					      (cos (* (- ra 10) (/ pi 180)))))))
			       90d0))
		       1d-6)))))))

;; the same generic functions, on a pure-Lisp WCS and on the WCSLIB WCS
;; for the same header, must agree: wcslib adds methods for WCSLIB-WCS
(defun check-protocol-agrees (lw cw name &key (n 200) (range 2000d0))
  (check (format nil "~A: a WCSLIB-WCS is a WCS:WCS" name) (wcs:wcs-p cw))
  (loop with sky = 0d0 and pix = 0d0 and world = 0d0 and all-ok = t
	repeat n
	for px = (rand-pixel range)
	for py = (rand-pixel range)
	do (flet ((both (fn a b)
		    (multiple-value-bind (l1 l2 lok) (funcall fn lw a b)
		      (multiple-value-bind (c1 c2 cok) (funcall fn cw a b)
			(when (not (and lok cok)) (setf all-ok nil))
			(values l1 l2 c1 c2)))))
	     (multiple-value-bind (ra1 dec1 ra2 dec2) (both #'wcs:wcs-convert-pix-xy-to-ra-dec px py)
	       (setf sky (max sky (* 3600 (abs (- ra1 ra2))) (* 3600 (abs (- dec1 dec2)))))
	       (multiple-value-bind (x1 y1 x2 y2) (both #'wcs:wcs-convert-ra-dec-to-pix-xy ra2 dec2)
		 (setf pix (max pix (abs (- x1 x2)) (abs (- y1 y2)))))
	       (multiple-value-bind (x1 y1 x2 y2) (both #'wcs:wcs-convert-ra-dec-to-world-xy ra2 dec2)
		 (setf world (max world (* 3600 (abs (- x1 x2))) (* 3600 (abs (- y1 y2)))))))
	     (multiple-value-bind (x1 y1 x2 y2) (both #'wcs:wcs-convert-pix-xy-to-world-xy px py)
	       (setf world (max world (* 3600 (abs (- x1 x2))) (* 3600 (abs (- y1 y2)))))
	       (multiple-value-bind (q1 r1 q2 r2) (both #'wcs:wcs-convert-world-xy-to-pix-xy x2 y2)
		 (setf pix (max pix (abs (- q1 q2)) (abs (- r1 r2)))))))
	finally
	   ;; RA compared without wrapping: both must give [0,360)
	   (check (format nil "~A: pixel->RA,Dec agrees (worst ~,2E\")" name sky) (< sky 1d-5))
	   (check (format nil "~A: ->pixel agrees (worst ~,2E px)" name pix) (< pix 1d-6))
	   (check (format nil "~A: ->world xy agrees (worst ~,2E\")" name world) (< world 1d-6))
	   (check (format nil "~A: OK is T for both" name) all-ok))
  (check (format nil "~A: pixel scale agrees" name)
	 (< (abs (- (wcs:get-pixel-scale-for-wcs lw) (wcs:get-pixel-scale-for-wcs cw))) 1d-6)))

(defun test-wcslib-protocol ()
  ;; wcslib methods' third value: NIL far from the field
  (multiple-value-bind (lw cw) (make-pair :tan 10 20)
    (declare (ignore lw))
    (multiple-value-bind (x y ok) (wcs:wcs-convert-ra-dec-to-pix-xy cw 190.02 -20.02)
      (check "WCSLIB method gives OK=NIL for a point 180 deg away"
	     (null ok))
      (check "WCSLIB method puts a point 180 deg away far off the image"
	     (> (max (abs (- x 1000d0)) (abs (- y 1000d0))) 1d5))))
  (dolist (p '((10 20) (359.95 -30)))
    (multiple-value-bind (lw cw) (make-pair :tan (first p) (second p))
      (check-protocol-agrees lw cw (format nil "protocol, TAN at ~A" p)))
    (multiple-value-bind (lw cw) (make-pair :sin (first p) (second p))
      (check-protocol-agrees lw cw (format nil "protocol, SIN at ~A" p))))
  (multiple-value-bind (lw cw) (make-pair :tpv 10 20 :pv1 '(0 1 0 0 0 0.5) :pv2 '(0 1 0 0 0.3))
    (check-protocol-agrees lw cw "protocol, TPV"))
  (call-with-sip-wcs-pair *sip-reverse-headers*
			  (lambda (lw cw) (check-protocol-agrees lw cw "protocol, SIP"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun worst-world-xy-disagreement (lw cw &key (n 200) (range 2000d0))
  "Over N random pixels, the largest difference in arcsec between the
world xy of LW and CW."
  (loop repeat n
	for px = (rand-pixel range)
	for py = (rand-pixel range)
	maximize (multiple-value-bind (x1 y1) (wcs:wcs-convert-pix-xy-to-world-xy lw px py)
		   (multiple-value-bind (x2 y2) (wcs:wcs-convert-pix-xy-to-world-xy cw px py)
		     (* 3600d0 (max (abs (- x1 x2)) (abs (- y1 y2))))))))

;; LONPOLE turns the projection plane about CRVAL.  Each projection,
;; with a non-default LONPOLE read from a header, must match WCSLIB in
;; sky, pixels and world xy; and CRVAL2=+90 exactly, where the default
;; LONPOLE is 0 rather than 180, must too.
(defparameter *lonpole-cases*
  `(("TAN" nil) ("SIN" nil)
    ("TPV" (("PV1_1" 1d0) ("PV1_4" 0.02d0) ("PV2_1" 1d0) ("PV2_6" 0.03d0)))
    ("TAN-SIP" ,*sip-headers*)))

(defun test-lonpole ()
  (dolist (case *lonpole-cases*)
    (destructuring-bind (proj headers) case
      (dolist (setting '((150d0 20d0) (0d0 20d0) (nil 90d0) (180d0 90d0) (nil -90d0)))
	(destructuring-bind (lonpole crval2) setting
	  (call-with-fits-wcs-pair
	   proj (append headers (when lonpole `(("LONPOLE" ,lonpole))))
	   (lambda (lw cw file)
	     (declare (ignore file))
	     (let ((name (format nil "~A, LONPOLE ~A, CRVAL2 ~A" proj (or lonpole "default") crval2)))
	       (check (format nil "~A: LONPOLE read" name)
		      (eql (wcs:wcs-2d-lonpole lw) lonpole))
	       (multiple-value-bind (sky pix) (worst-disagreement lw cw)
		 (check (format nil "~A: pixel->sky matches WCSLIB (worst ~,2E\")" name sky)
			(< sky 1d-5))
		 (check (format nil "~A: sky->pixel matches WCSLIB (worst ~,2E px)" name pix)
			(< pix 1d-6)))
	       (let ((wxy (worst-world-xy-disagreement lw cw)))
		 (check (format nil "~A: world xy matches WCSLIB (worst ~,2E\")" name wxy)
			(< wxy 1d-6)))))
	   :crval2 crval2)))))
  ;; LONPOLE is written only when set, and read back
  (let ((file (temp-fits-name)))
    (unwind-protect
	 (dolist (lonpole '(150d0 nil))
	   (cf:write-2d-image-to-new-fits-file
	    (make-array '(20 20) :element-type 'single-float :initial-element 0.0)
	    file :overwrite t)
	   (let ((w (wcs:make-wcs-radec-tan :crval1 10d0 :crval2 20d0 :crpix1 10d0 :crpix2 10d0
					    :cd1_1 -1d-4 :cd2_2 1d-4 :equinox 2000d0
					    :lonpole lonpole)))
	     (cf:write-wcs w file)
	     (check (format nil "LONPOLE ~A written and read back" lonpole)
		    (eql (wcs:wcs-2d-lonpole (cf:read-wcs file)) lonpole))))
      (when (probe-file file) (delete-file file))))
  ;; the position angle helper follows the turn: east at the reference
  ;; point is where a small step in RA lands
  (let ((w (wcs:make-wcs-radec-tan :crval1 10d0 :crval2 20d0 :crpix1 1000d0 :crpix2 1000d0
				   :cd1_1 -1d-4 :cd2_2 1d-4 :lonpole 130d0)))
    (multiple-value-bind (dx dy) (wcs:wcs-position-angle-to-pixel-unit-vector w 90)
      (multiple-value-bind (px py) (wcs:wcs-convert-ra-dec-to-pix-xy w 10.001d0 20d0)
	(let* ((ex (- px 1000d0)) (ey (- py 1000d0)) (n (sqrt (+ (* ex ex) (* ey ey)))))
	  (check "position angle with LONPOLE 130 points east"
		 (< (max (abs (- dx (/ ex n))) (abs (- dy (/ ey n)))) 1d-4)))))))

(defun run-tests ()
  "Run all WCS tests, printing failures.  Return T if all passed."
  (setf *failures* nil *n-checks* 0)
  (test-simple-projections)
  (test-ra-wrapping)
  (test-tpv-each-term)
  (test-tpv-defaults)
  (test-build-wcs-radec-tan)
  (test-field-info)
  (test-linear-1d)
  (test-far-side)
  (test-sip)
  (test-world-xy)
  (test-ok-value)
  (test-wcslib-protocol)
  (test-lonpole)
  (format t "WCS tests: ~D checks, ~D failed~%" *n-checks* (length *failures*))
  (null *failures*))
