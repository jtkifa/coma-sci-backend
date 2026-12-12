
;; FIXME - maybe we should move WCS stuff to separate package

#|

Note that FITS has pixels starting at (1,1) not (0,0) so that
all pixel values must have -1 added to them to correspond to
array indices.

This has been verified using xy2sky program, which conforms to
FITS 1-based standard.

The standard reference is Calabretta and Greisen, A&A, 2002, 395 1077

Basic principle of 2d transformations

1) pixels are converted to x,y (in degrees) using CRPIXi, and CDmatrix
2) x,y are converted to Rtheta, phi via trivial polar transformation
3) Rtheta is converted to theta via projection method (eg TAN, SIN)
4) theta,phi are converted to RA,Dec via spherical transformation

Important difference: we redefined C&G's theta as PSI=90-theta so that
small angles work numerically and we can apply Haversine formula.
Otherwise, roundoff errors would be a problem for the small angles
usually of interest.

PROBLEM - search for word MYSTERY - we have to set the local angle PHI to
-PHI for the conversions to work and match conventional libraries.
 
|#





(in-package wcs)



(declaim (#+cmu ext:maybe-inline
	  #+sbcl sb-ext:maybe-inline
	  #-(or cmu sbcl) inline
		wcs-convert-ra-dec-to-pix-xy-tan
		wcs-convert-ra-dec-to-pix-xy-sin
		wcs-convert-pix-xy-to-ra-dec-tan
		wcs-convert-pix-xy-to-ra-dec-tan-tpv
		wcs-convert-pix-xy-to-ra-dec-sin
		wcs-convert-p-to-x
		wcs-convert-x-to-p
		))

(declaim (inline psi-phi--to--ra-dec ra-dec--to--psi-phi
		 xy--to--ra-dec ra-dec--to--xy))
	     


(defun make-tan-proj-wcs-from-field-info
    (ra0 dec0 position-angle crpix1 crpix2 
     arcsec/pix-x arcsec/pix-y equinox)
  "Make a WCS-RADEC-TAN from the pointing, orientation and pixel scale
of a chip, using the FITS CROTA2 convention: POSITION-ANGLE is CROTA2
in degrees, and ARCSEC/PIX-X, ARCSEC/PIX-Y are CDELT1, CDELT2 in
arcsec, with their signs.

RA0,DEC0 (degrees) are at pixel CRPIX1,CRPIX2 (1-based).

ARCSEC/PIX-X > 0 puts East at +X, a mirror image of the sky as usually
shown; for the usual North up, East left, give a negative
ARCSEC/PIX-X.  With POSITION-ANGLE=0, North is +Y.  A positive
POSITION-ANGLE turns North away from +Y towards East, by that many
degrees.  For example, with ARCSEC/PIX-X=-0.3, ARCSEC/PIX-Y=0.3 and
POSITION-ANGLE=30, North points to pixel direction (-0.5, 0.866)."
  (let* ((crval1 (float ra0 1d0))
	 (crval2 (float dec0 1d0))
	 (crota2  (float position-angle 1d0))
	 (cdelt1 (/ (float arcsec/pix-x 1d0) 3600d0))
	 (cdelt2 (/ (float arcsec/pix-y 1d0) 3600d0))
	 (cos (cos (* crota2 0.017453292519943295d0)))
	 (sin (sin (* crota2 0.017453292519943295d0)))
	 (cd1_1 (* cos cdelt1))
	 (cd1_2 (* -1d0 sin cdelt2))
	 (cd2_1 (* sin cdelt1))
	 (cd2_2 (* cos cdelt2)))
    (make-wcs-radec-tan
     :crval1 (* 1d0 crval1)
     :crval2 (* 1d0 crval2)
     :crpix1 (* 1d0 crpix1)
     :crpix2 (* 1d0 crpix2)
     :cd1_1  (* 1d0 cd1_1)
     :cd1_2  (* 1d0 cd1_2)
     :cd2_1  (* 1d0 cd2_1)
     :cd2_2  (* 1d0 cd2_2)
     :equinox (* 1d0 equinox))))

	




(defmacro %2x2-lin-solve-macro (a11 a12 a21 a22 b1 b2) ;; macro to solve 2x2 linear system
  `(let ((det (- (* ,a11 ,a22) (* ,a12 ,a21))))
     (values
      (/ (- (* ,a22 ,b1) (* ,a12 ,b2)) det)
      (/ (- (* ,a11 ,b2) (* ,a21 ,b1)) det))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; conversion between RA,DEC and local angular coordinates
;; equation 2 of of C&B 2002 -  phi0=0
;; convert local coords psi, phi to ra,dec given projection center a0,d0
;; all input angles in radians, but output in degrees, with RA in [0,360)
(defun psi-phi--to--ra-dec (psi phi a0 d0) ;; return (values ra dec)
  (declare (type double-float psi phi a0 d0))
  (setf phi (- phi)) ;; MYSTERY - see note above
  (let ((sinth (sin psi))
	(costh (cos psi))
	(cosph (cos phi))
	(sinph (sin phi))	  
	(cosd0 (cos (* (/ pi 180) d0)))
	(sind0 (sin (* (/ pi 180) d0))))
	
  (values
   ;;
   ;; ra, wrapped into [0,360)
   (let ((ra (mod (+ a0
		     (* (/ 180 pi)
			(atan (- (* sinth sinph))
			      (- (* costh cosd0) (* sinth sind0 cosph)))))
		  360d0)))
     ;; MOD of a tiny negative number can round up to exactly 360
     (if (>= ra 360d0) 0d0 ra))
   ;; dec
   (* (/ 180 pi)
      (asin (the (double-float -1d0 1d0)
	      (+ (* costh sind0)
		 (* sinth cosd0 cosph))))))))



;; return radian angle between points using haversine rule - expensive, but accurate
;; for small angles
	

;; equation 5 of C&B 2002 - phi0=0
;; inputs are in degrees, outputs are in radians
(defun ra-dec--to--psi-phi (a d a0 d0)
  (declare (type double-float a d a0 d0))
  (let* ((dd (* (/ pi 180) d))
	 (aa (* (/ pi 180) a))
	 (dd0 (* (/ pi 180) d0))
	 (aa0 (* (/ pi 180) a0))
	 (cosd (cos dd))
	 (sind (sin dd))
	 (cosd0 (cos dd0))
	 (sind0 (sin dd0))
	 (da (- aa aa0))
	 (dd (- dd dd0))
	 (cosa* (cos da))
	 (sina* (sin da))
	 ;; for haversine
	 (a (+ (expt (sin (/ dd 2)) 2)
	       (* cosd cosd0 (expt (sin (/ da 2)) 2))))
	 (psi (* 2 (atan (sqrt a) (sqrt (- 1d0 a))))))
    (declare (type double-float dd aa dd0 aa0 cosd sind cosd0 sind0 da dd cosa* sina* psi)
	     (type (double-float 0d0 1d0) a))    ;;
    (values 
     ;; psi - note reversed definition PSI=PI/2-Theta
     psi
     ;; phi
     (- ;; minus is MYSTERY - see note above
      (atan (- (* cosd sina*))
	    (- (* sind cosd0) (* cosd sind0 cosa*)))))))
     ;;


 
;; convert ra,dec into a local x,y
(defun ra-dec--to--xy (a d a0 d0)
  (declare (type double-float a d a0 d0))
  (multiple-value-bind (psi phi)
      (ra-dec--to--psi-phi a d a0 d0)
    (values (* psi (sin phi)) ;; note flipped sin/cos for x/y
	    (* psi (cos phi)))))
  
   





;; not needed
;; (declaim (inline %compute-conversion-for-units))
;; (defun %compute-conversion-for-units (units)
;;   (cond ((eq units :natural) #.(/ pi 180))
;; 	((eq units :degrees) 1d0)
;; 	((eq units :arcmin)  60d0)
;; 	((eq units :arcsec)  3600d0)
;; 	(t
;; 	 (error "Units ~A unknown - should be :natural, :degrees, :arcmin, :arcsec" units))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Coordinates.  Pixels go through the CD matrix (and SIP distortion,
;; which acts on pixel offsets before it, or TPV distortion, which acts
;; after it) to "world xy", the coordinates (x,y) in degrees of the
;; projection plane, which the projection (TAN, SIN) maps to RA,Dec.
;; +x is East and +y North at CRVAL, unless a non-default LONPOLE turns
;; the plane about CRVAL.  Without distortion, world xy is
;; just CD.(pixel-CRPIX).

;; the linear step alone: CD.(pixel-CRPIX)
(declaim (inline %pix-xy-to-linear-xy %linear-xy-to-pix-xy))
(defun %pix-xy-to-linear-xy (wcs px py)
  (declare (type wcs-2d wcs)
	   (type double-float px py))
  (let* ((rx (- px (wcs-2d-crpix1 wcs)))
	 (ry (- py (wcs-2d-crpix2 wcs)))
	 (x (+ (* (wcs-2d-cd1_1 wcs) rx)
	       (* (wcs-2d-cd1_2 wcs) ry)))
	 (y (+ (* (wcs-2d-cd2_1 wcs) rx)
	       (* (wcs-2d-cd2_2 wcs) ry))))
    (values x y)))

(defun %linear-xy-to-pix-xy (wcs x y)
  (declare (type wcs-2d wcs)
	   (type double-float x y)
	   (optimize speed))
  (let ((px0 (wcs-2d-crpix1 wcs))
	(py0 (wcs-2d-crpix2 wcs))
	(cd1_1 (wcs-2d-cd1_1 wcs))
	(cd1_2 (wcs-2d-cd1_2 wcs))
	(cd2_1 (wcs-2d-cd2_1 wcs))
	(cd2_2 (wcs-2d-cd2_2 wcs)))
    (declare (type double-float px0 py0 cd1_1 cd1_2 cd2_1 cd2_2))
    (multiple-value-bind (xp yp)
	(%2x2-lin-solve-macro cd1_1 cd1_2 cd2_1 cd2_2 x y)
      (values (+ xp px0)
	      (+ yp py0)))))


;; TAN and SIN project only the hemisphere around the field centre.  A
;; point more than 90 deg from the centre has no true position, and
;; without a limit TAN would put it at the mirror point on the near side
;; - possibly inside the image - and SIN at the reflected point.  So a
;; point beyond 90 deg is given the answer for 90 deg in the same
;; direction: for TAN that is ~1d16 deg from CRPIX, far off any image,
;; and for SIN it is on the limb, 57 deg out.  Callers testing whether an
;; object is on the image get the right answer, which is all these
;; projections are used for: they are not used whole-sky.
(defconstant +max-psi+ (float (/ pi 2) 1d0) "Largest angle from field centre, radians")


;; the projections themselves, between world xy (deg) and RA,Dec.  Each
;; returns a third value, NIL if the point cannot be represented: it
;; is then put at the limit, as the WCS protocol describes.
(declaim (inline %tan-plane-to-ra-dec %ra-dec-to-tan-plane
		 %sin-plane-to-ra-dec %ra-dec-to-sin-plane
		 %lonpole-offset))

;; LONPOLE.  The angle PHI = (atan x y) of the projection plane, from +y
;; towards +x, is the native longitude as PSI-PHI--TO--RA-DEC wants it
;; for the usual LONPOLE of 180 (that is the MYSTERY sign: C&G's native
;; longitude is 180-PHI).  Another LONPOLE adds LONPOLE-180 to PHI,
;; turning the plane about CRVAL.  When CRVAL2 is exactly +90, the FITS
;; default LONPOLE is 0, not 180.
(defun %lonpole-offset (wcs)
  "Return the angle in radians to add to the plane angle PHI for the
LONPOLE of WCS."
  (declare (type wcs-2d wcs))
  (let ((lonpole (wcs-2d-lonpole wcs)))
    (cond (lonpole (* (/ pi 180) (- lonpole 180d0)))
	  ((>= (wcs-2d-crval2 wcs) 90d0) (- pi)) ;; default LONPOLE=0
	  (t 0d0))))

(defun %tan-plane-to-ra-dec (wcs x y)
  (declare (type wcs-2d wcs)
	   (type double-float x y))
  (let* ((rpsi (sqrt (+ (* x x) (* y y)))) ;; units are deg
	 (phi (+ (atan x y) (%lonpole-offset wcs)))
	 (psi (atan (* (/ pi 180) rpsi))))
    (multiple-value-bind (ra dec)
	(psi-phi--to--ra-dec psi phi (wcs-2d-crval1 wcs) (wcs-2d-crval2 wcs))
      (values ra dec t))))

(defun %ra-dec-to-tan-plane (wcs ra dec)
  "A point more than 90 deg from CRVAL is treated as being at 90 deg."
  (declare (type wcs-2d wcs)
	   (type double-float ra dec))
  (multiple-value-bind (psi phi) ;; in radians
      (ra-dec--to--psi-phi ra dec (wcs-2d-crval1 wcs) (wcs-2d-crval2 wcs))
    (decf phi (%lonpole-offset wcs))
    (let ((rpsi (* (/ 180 pi) (tan (min psi +max-psi+)))))
      (values (* (sin phi) rpsi)
	      (* (cos phi) rpsi)
	      (< psi +max-psi+)))))

(defun %sin-plane-to-ra-dec (wcs x y)
  "A point beyond the limb (more than 57.3 deg from the centre of the
plane) is treated as being on the limb."
  (declare (type wcs-2d wcs)
	   (type double-float x y))
  (let* ((rpsi (* (/ pi 180) (sqrt (+ (* x x) (* y y))))) ;; radians
	 (phi (+ (atan x y) (%lonpole-offset wcs)))
	 (psi (asin (min rpsi 1d0))))
    (multiple-value-bind (ra dec)
	(psi-phi--to--ra-dec psi phi (wcs-2d-crval1 wcs) (wcs-2d-crval2 wcs))
      (values ra dec (<= rpsi 1d0)))))

(defun %ra-dec-to-sin-plane (wcs ra dec)
  "A point more than 90 deg from CRVAL is treated as being at 90 deg."
  (declare (type wcs-2d wcs)
	   (type double-float ra dec))
  (multiple-value-bind (psi phi) ;; in radians
      (ra-dec--to--psi-phi ra dec (wcs-2d-crval1 wcs) (wcs-2d-crval2 wcs))
    (decf phi (%lonpole-offset wcs))
    (let ((rpsi (* (/ 180 pi) (sin (min psi +max-psi+)))))
      (values (* (sin phi) rpsi)
	      (* (cos phi) rpsi)
	      (<= psi +max-psi+)))))


(defun %tpv-distort (wcs x y)
  "TPV: take linear xy to world xy with the PV polynomials."
  (declare (type wcs-radec-tan-tpv wcs)
	   (type double-float x y))
  (do-pv-style-correction
    *tpv-correction-coeff* x y
    (wcs-radec-tan-tpv-pv1vec wcs)
    (wcs-radec-tan-tpv-pv2vec wcs)
    :use-r t)) ;; this correction has r term


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; the conversions for each projection, on double-floats

(defun wcs-convert-ra-dec-to-pix-xy-tan (wcs ra dec)
"Convert ra and dec back to xy sky projection coordinates.
A point more than 90 deg from CRVAL is treated as being at 90 deg."
  (declare (type wcs-radec-tan wcs)
	   (type double-float ra dec)
	   (optimize (speed 3) (safety 1)))
  (multiple-value-bind (x y ok) (%ra-dec-to-tan-plane wcs ra dec)
    (multiple-value-bind (px py) (%linear-xy-to-pix-xy wcs x y)
      (values px py ok))))
    
(defun wcs-convert-pix-xy-to-ra-dec-tan (wcs xp yp)
  (declare (type wcs-radec-tan wcs)
	   (type double-float xp yp)
	   (optimize (speed 3) (safety 1)))
  (multiple-value-bind (x y) (%pix-xy-to-linear-xy wcs xp yp)
    (%tan-plane-to-ra-dec wcs x y)))


(defun wcs-convert-ra-dec-to-pix-xy-sin (wcs ra dec)
"Convert ra and dec back to xy sky projection coordinates.
A point more than 90 deg from CRVAL is treated as being at 90 deg."
  (declare (type wcs-radec-sin wcs)
	   (type double-float ra dec)
	   (optimize (speed 3) (safety 1)))
  (multiple-value-bind (x y ok) (%ra-dec-to-sin-plane wcs ra dec)
    (multiple-value-bind (px py) (%linear-xy-to-pix-xy wcs x y)
      (values px py ok))))
    
(defun wcs-convert-pix-xy-to-ra-dec-sin (wcs xp yp)
  (declare (type wcs-radec-sin wcs)
	   (type double-float xp yp)
	   (optimize (speed 3) (safety 1)))
  (multiple-value-bind (x y) (%pix-xy-to-linear-xy wcs xp yp)
    (%sin-plane-to-ra-dec wcs x y)))


;; this is verified to work, giving same answer as wcslib
(defun wcs-convert-pix-xy-to-ra-dec-tan-tpv (wcs xp yp)
  (declare (type wcs-radec-tan-tpv wcs)
	   (type double-float xp yp)
	   (optimize (speed 3) (safety 1)))
  (multiple-value-bind (x0 y0) (%pix-xy-to-linear-xy wcs xp yp)
    (multiple-value-bind (x y) (%tpv-distort wcs x0 y0)
      (declare (type double-float x y))
      (%tan-plane-to-ra-dec wcs x y))))


;; this has been tested for one sensible tan-tpv wcs with a few hundred thousand
;; random points.  It does not seem sensitive to the starting point obtained
;; below, which assumes a guess 
(defun wcs-convert-ra-dec-to-pix-xy-tan-tpv (wcs ra dec)
  (declare (type wcs-radec-tan-tpv wcs)
	   (type double-float ra dec)
	   (optimize (speed 3) (safety 1)))
  ;; starting pixels assume that it's a simple TAN, then we iteratively fix it
  (multiple-value-bind (xp-guess yp-guess ok)
      (wcs-convert-ra-dec-to-pix-xy-tan wcs ra dec)
    (if (not ok)
	;; 90 deg or more from the centre: the TAN answer, far off the
	;; image (see +MAX-PSI+), as the distortion cannot be inverted there
	(values xp-guess yp-guess nil)
	(multiple-value-bind (xp yp)
	    (iteratively-solve-radec-to-pix wcs ra dec xp-guess yp-guess
					    #'wcs-convert-pix-xy-to-ra-dec-tan-tpv)
	  (values xp yp t)))))


;; TAN with SIP distortion, which acts on pixel offsets from CRPIX
;; before the CD matrix - see sip-corrections.lisp
(defun wcs-convert-pix-xy-to-ra-dec-tan-sip (wcs xp yp)
  (declare (type wcs-radec-tan-sip wcs)
	   (type double-float xp yp))
  (let ((crpix1 (wcs-2d-crpix1 wcs))
	(crpix2 (wcs-2d-crpix2 wcs)))
    (multiple-value-bind (uu vv)
	(sip-distort wcs (- xp crpix1) (- yp crpix2))
      (wcs-convert-pix-xy-to-ra-dec-tan wcs (+ uu crpix1) (+ vv crpix2)))))

(defun wcs-convert-ra-dec-to-pix-xy-tan-sip (wcs ra dec)
  (declare (type wcs-radec-tan-sip wcs)
	   (type double-float ra dec))
  (let ((crpix1 (wcs-2d-crpix1 wcs))
	(crpix2 (wcs-2d-crpix2 wcs)))
    ;; the distorted pixel, from plain TAN
    (multiple-value-bind (xx yy ok)
	(wcs-convert-ra-dec-to-pix-xy-tan wcs ra dec)
      (if (not ok)
	  ;; 90 deg or more from the centre: the TAN answer, far off the
	  ;; image (see +MAX-PSI+)
	  (values xx yy nil)
	  (multiple-value-bind (u v)
	      (sip-undistort wcs (- xx crpix1) (- yy crpix2))
	    (values (+ u crpix1) (+ v crpix2) t))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; methods of the WCS protocol (see wcs-protocol.lisp)

(defmacro %with-doubles ((&rest vars) &body body)
  `(let ,(mapcar (lambda (v) `(,v (float ,v 1d0))) vars)
     ,@body))

(defun %cannot-handle (wcs)
  (error "Cannot yet handle wcs of type ~A" (type-of wcs)))

;; pixel -> RA,Dec
(defmethod wcs-convert-pix-xy-to-ra-dec (wcs xp yp)
  (declare (ignore xp yp))
  (%cannot-handle wcs))
(defmethod wcs-convert-pix-xy-to-ra-dec ((wcs wcs-radec-tan) xp yp)
  (%with-doubles (xp yp) (wcs-convert-pix-xy-to-ra-dec-tan wcs xp yp)))
(defmethod wcs-convert-pix-xy-to-ra-dec ((wcs wcs-radec-tan-tpv) xp yp)
  (%with-doubles (xp yp) (wcs-convert-pix-xy-to-ra-dec-tan-tpv wcs xp yp)))
(defmethod wcs-convert-pix-xy-to-ra-dec ((wcs wcs-radec-tan-sip) xp yp)
  (%with-doubles (xp yp) (wcs-convert-pix-xy-to-ra-dec-tan-sip wcs xp yp)))
(defmethod wcs-convert-pix-xy-to-ra-dec ((wcs wcs-radec-sin) xp yp)
  (%with-doubles (xp yp) (wcs-convert-pix-xy-to-ra-dec-sin wcs xp yp)))

;; RA,Dec -> pixel
(defmethod wcs-convert-ra-dec-to-pix-xy (wcs ra dec)
  (declare (ignore ra dec))
  (%cannot-handle wcs))
(defmethod wcs-convert-ra-dec-to-pix-xy ((wcs wcs-radec-tan) ra dec)
  (%with-doubles (ra dec) (wcs-convert-ra-dec-to-pix-xy-tan wcs ra dec)))
(defmethod wcs-convert-ra-dec-to-pix-xy ((wcs wcs-radec-tan-tpv) ra dec)
  (%with-doubles (ra dec) (wcs-convert-ra-dec-to-pix-xy-tan-tpv wcs ra dec)))
(defmethod wcs-convert-ra-dec-to-pix-xy ((wcs wcs-radec-tan-sip) ra dec)
  (%with-doubles (ra dec) (wcs-convert-ra-dec-to-pix-xy-tan-sip wcs ra dec)))
(defmethod wcs-convert-ra-dec-to-pix-xy ((wcs wcs-radec-sin) ra dec)
  (%with-doubles (ra dec) (wcs-convert-ra-dec-to-pix-xy-sin wcs ra dec)))

;; pixel -> world xy: linear for any WCS-2D, plus any distortion
(defmethod wcs-convert-pix-xy-to-world-xy (wcs px py)
  (declare (ignore px py))
  (%cannot-handle wcs))
(defmethod wcs-convert-pix-xy-to-world-xy ((wcs wcs-2d) px py)
  (%with-doubles (px py)
    (multiple-value-bind (x y) (%pix-xy-to-linear-xy wcs px py)
      (values x y t))))
(defmethod wcs-convert-pix-xy-to-world-xy ((wcs wcs-radec-tan-tpv) px py)
  (%with-doubles (px py)
    (multiple-value-bind (x0 y0) (%pix-xy-to-linear-xy wcs px py)
      (multiple-value-bind (x y) (%tpv-distort wcs x0 y0)
	(values x y t)))))
(defmethod wcs-convert-pix-xy-to-world-xy ((wcs wcs-radec-tan-sip) px py)
  (%with-doubles (px py)
    (let ((crpix1 (wcs-2d-crpix1 wcs))
	  (crpix2 (wcs-2d-crpix2 wcs)))
      (multiple-value-bind (uu vv)
	  (sip-distort wcs (- px crpix1) (- py crpix2))
	(multiple-value-bind (x y)
	    (%pix-xy-to-linear-xy wcs (+ uu crpix1) (+ vv crpix2))
	  (values x y t))))))

;; world xy -> pixel
(defmethod wcs-convert-world-xy-to-pix-xy (wcs x y)
  (declare (ignore x y))
  (%cannot-handle wcs))
(defmethod wcs-convert-world-xy-to-pix-xy ((wcs wcs-2d) x y)
  (%with-doubles (x y)
    (multiple-value-bind (px py) (%linear-xy-to-pix-xy wcs x y)
      (values px py t))))
;; distorted: through the sky, where the inverse is already exact
(defun %distorted-world-xy-to-pix-xy (wcs x y)
  (%with-doubles (x y)
    (multiple-value-bind (ra dec) (%tan-plane-to-ra-dec wcs x y)
      (wcs-convert-ra-dec-to-pix-xy wcs ra dec))))
(defmethod wcs-convert-world-xy-to-pix-xy ((wcs wcs-radec-tan-tpv) x y)
  (%distorted-world-xy-to-pix-xy wcs x y))
(defmethod wcs-convert-world-xy-to-pix-xy ((wcs wcs-radec-tan-sip) x y)
  (%distorted-world-xy-to-pix-xy wcs x y))

;; RA,Dec -> world xy: the projection alone
(defmethod wcs-convert-ra-dec-to-world-xy (wcs ra dec)
  (declare (ignore ra dec))
  (%cannot-handle wcs))
(defmethod wcs-convert-ra-dec-to-world-xy ((wcs wcs-radec-tan) ra dec) ;; and TPV, SIP
  (%with-doubles (ra dec) (%ra-dec-to-tan-plane wcs ra dec)))
(defmethod wcs-convert-ra-dec-to-world-xy ((wcs wcs-radec-sin) ra dec)
  (%with-doubles (ra dec) (%ra-dec-to-sin-plane wcs ra dec)))

 
 (defun wcs-convert-p-to-x (wcs p1) 
  "For wcs-linear wcs convert pixel value p1 to x1 valu
WARNING - this assumes that the first index is 1, not 0." 
  (declare (type wcs-linear wcs)
	   (type real p1))
  (+
   (wcs-linear-crval1 wcs)
   (* (wcs-linear-cdelt1 wcs)
      (- p1 (wcs-linear-crpix1 wcs)))))




 (defun wcs-convert-x-to-p (wcs x1)
  "for wcs-linear wcs convert value x1 to pixel value p1
WARNING - this assumes that the first index is 1, not 0." 
  (declare (type wcs-linear wcs)
	   (type real x1))
  (+
   (wcs-linear-crpix1 wcs)
   (* (/ 1d0 (wcs-linear-cdelt1 wcs))
      (- x1 (wcs-linear-crval1 wcs)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun wcs-position-angle-to-pixel-unit-vector (wcs pa-degrees)
    "Convert position angle to unit vector in pixel coordinates.
  PA is measured in degrees from North towards East on the sky.
  PA=0 points North, PA=90 points East.
  World-XY is tangent plane with North=+Y, East=+X, unless LONPOLE
  turns it.
  Returns (values dx dy) as a unit vector in pixel coordinates."
   (declare (type wcs-2d wcs)
	    (type real pa-degrees))
   (let* ((pa-rad (- (* pa-degrees (/ pi 180.0d0))
                     ;; a non-default LONPOLE turns world xy
                     (%lonpole-offset wcs)))
          ;; World direction: x=East, y=North (for the default LONPOLE)
          ;; PA from North to East: world-x = sin(PA), world-y = cos(PA)
          (world-dx (/ (sin pa-rad) 3600d0)) ;; 
          (world-dy (/ (cos pa-rad) 3600d0)))
     ;; Convert origin and offset point to pixels, take difference
     (multiple-value-bind (px0 py0)
         (wcs-convert-world-xy-to-pix-xy wcs 0.0d0 0.0d0)
       (multiple-value-bind (px1 py1)
           (wcs-convert-world-xy-to-pix-xy wcs world-dx world-dy)
         (let* ((pix-dx (- px1 px0))
                (pix-dy (- py1 py0))
                (norm (sqrt (+ (* pix-dx pix-dx) (* pix-dy pix-dy)))))
           (if (zerop norm)
               (values 0.0d0 0.0d0)
               (values (/ pix-dx norm) (/ pix-dy norm))))))))
