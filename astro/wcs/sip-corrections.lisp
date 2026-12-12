
(in-package wcs)

#|
SIP distortion, as in Shupe et al 2005,
https://fits.gsfc.nasa.gov/registry/sip/SIP_distortion_v1_0.pdf

With u,v = pixel - CRPIX, the distorted pixel offsets are

   u' = u + A(u,v)    v' = v + B(u,v)

where A(u,v) = sum A_p_q u^p v^q over p+q <= A_ORDER, and similarly B.
Then u',v' go through the CD matrix and the TAN projection as usual.

The optional AP, BP polynomials give the reverse, u = U + AP(U,V) and
v = V + BP(U,V), but they are only a fit, often good to a few tenths of
a pixel.  So they are used only as the starting point for a Newton
iteration that inverts A and B exactly.

The coefficient matrix of a SIP-COR is indexed (p q), for the power p
of u and q of v.
|#

(defun %sip-eval (sip u v)
  "Evaluate SIP polynomial SIP-COR (or NIL, meaning zero) at U,V,
returning (VALUES F DF/DU DF/DV)."
  (declare (type (or null sip-cor) sip)
	   (type double-float u v)
	   (optimize speed))
  (if (null sip)
      (values 0d0 0d0 0d0)
      (let* ((m (sip-cor-matrix sip))
	     (n (if m
		    (min (sip-cor-order sip)
			 (1- (array-dimension m 0))
			 (1- (array-dimension m 1)))
		    -1))
	     (f 0d0) (dfdu 0d0) (dfdv 0d0))
	(declare (type double-float f dfdu dfdv)
		 (type fixnum n))
	(loop for p of-type fixnum from 0 to n
	      ;; u^p and u^(p-1)
	      for up of-type double-float = 1d0 then (* up u)
	      for upm1 of-type double-float = 0d0 then (if (= p 1) 1d0 (* upm1 u))
	      do (loop for q of-type fixnum from 0 to (- n p)
		       for vq of-type double-float = 1d0 then (* vq v)
		       for vqm1 of-type double-float = 0d0 then (if (= q 1) 1d0 (* vqm1 v))
		       for c of-type double-float = (float (aref m p q) 1d0)
		       when (not (zerop c))
			 do (incf f (* c up vq))
			    (incf dfdu (* c p upm1 vq))
			    (incf dfdv (* c q up vqm1))))
	(values f dfdu dfdv))))

(defun sip-distort (wcs u v)
  "For a WCS-RADEC-TAN-SIP, take pixel offsets U,V from CRPIX to
distorted offsets U',V' using A and B."
  (declare (type wcs-radec-tan-sip wcs)
	   (type double-float u v))
  (values (+ u (%sip-eval (wcs-radec-tan-sip-a wcs) u v))
	  (+ v (%sip-eval (wcs-radec-tan-sip-b wcs) u v))))

(defun sip-undistort (wcs uu vv)
  "For a WCS-RADEC-TAN-SIP, invert SIP-DISTORT: find pixel offsets U,V
from CRPIX whose distorted offsets are UU,VV.  AP,BP, if present, give
the starting point, and Newton iteration finishes the job.  Where the
distortion cannot be inverted - far outside the image, where the
polynomial folds over - the starting point is returned."
  (declare (type wcs-radec-tan-sip wcs)
	   (type double-float uu vv))
  (let* ((a (wcs-radec-tan-sip-a wcs))
	 (b (wcs-radec-tan-sip-b wcs))
	 (u0 uu) (v0 vv))
    (declare (type double-float u0 v0))
    (handler-case
	(progn
	  ;; starting point from the reverse polynomials
	  (incf u0 (nth-value 0 (%sip-eval (wcs-radec-tan-sip-ap wcs) uu vv)))
	  (incf v0 (nth-value 0 (%sip-eval (wcs-radec-tan-sip-bp wcs) uu vv)))
	  (loop with u of-type double-float = u0
		and v of-type double-float = v0
		repeat 50
		do (multiple-value-bind (fa fa/u fa/v) (%sip-eval a u v)
		     (multiple-value-bind (fb fb/u fb/v) (%sip-eval b u v)
		       (let* ((r1 (- (+ u fa) uu)) ;; residuals
			      (r2 (- (+ v fb) vv))
			      ;; Jacobian [[j11 j12] [j21 j22]] of (u+A, v+B)
			      (j11 (+ 1d0 fa/u)) (j12 fa/v)
			      (j21 fb/u)         (j22 (+ 1d0 fb/v))
			      (det (- (* j11 j22) (* j12 j21))))
			 (when (zerop det)
			   (return (values u0 v0)))
			 (let ((du (/ (- (* j22 r1) (* j12 r2)) det))
			       (dv (/ (- (* j11 r2) (* j21 r1)) det)))
			   (decf u du)
			   (decf v dv)
			   (when (and (< (abs du) 1d-10) (< (abs dv) 1d-10))
			     (return (values u v)))))))
		finally (return (values u0 v0))))
      ;; overflow from a point very far from the image
      (arithmetic-error () (values u0 v0)))))
