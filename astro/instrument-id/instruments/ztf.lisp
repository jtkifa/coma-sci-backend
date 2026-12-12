
;; ZTF (Zwicky Transient Facility) instrument support
;; Palomar 48-inch telescope
;; These are preprocessed science images from the ZTF pipeline
;;
;; Note: ZTF CCDs are 6144x6160 pixels, read out through 4 amplifiers.
;; Each IPAC science image is one quadrant (~3072x3080 pixels), not a full chip.

(in-package instrument-id)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Abstract parent class for all ZTF instruments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass %ztf (imaging-instrument)
  ((name :initform "ZTF")
   (observatory :initform "I41") ;; MPC code for Palomar 48-inch
   (aperture :initform 1.22) ;; 48-inch = 1.22m
   ;; gain keyword
   (gain-keyword :initform "GAIN"
                 :accessor instrument-gain-keyword)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ZTF quadrant images (single quadrant from IPAC pipeline)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ZTF quadrant images are preprocessed (bias/flat corrected, with WCS and
;; photometric calibration from the pipeline)
(defclass/inst ztf-quadrant (preprocessed %ztf onechip)
  (;; preprocessed fields
   (wcs-origin :initform "ZTF/IPAC")
   (phot-calib-origin :initform "ZTF/IPAC")
   ;; detector properties - saturation from SATURATE header, but provide default
   (saturation-level :initform 50000)
   (non-linear-level :initform 50000)))


(defun %ztf-identify-instrument (fits-file)
  "Identify ZTF science images by checking INSTRUME and ORIGIN headers."
  (let ((instrume (cf:read-fits-header fits-file "INSTRUME" :extension 1))
        (origin   (cf:read-fits-header fits-file "ORIGIN" :extension 1)))
    (when (and (stringp instrume)
               (stringp origin)
               (or (equalp instrume "ZTF/MOSAIC")
                   (string-utils:string-starts-with instrume "ZTF"))
               (equalp origin "Zwicky Transient Facility"))
      ;; read saturation level from header if available
      (let ((saturate (cf:read-fits-header fits-file "SATURATE" :extension 1)))
        (make-instance 'ztf-quadrant
                       :saturation-level (or saturate 50000)
                       :non-linear-level (or saturate 50000))))))

(%add-instrument-id-function '%ztf-identify-instrument)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Methods common to all ZTF instruments
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod get-critical-headers-for-instrument ((inst %ztf) fits-file)
  (declare (ignore inst fits-file))
  (remove-duplicates
   (append
    '("INSTRUME" "ORIGIN" "TELESCOP" "OBSERVAT" "FIELDID" "CCDID" "QID" "RCID"
      "EXPID" "FILTERID" "FILTER" "FILTPOS" "OBSJD" "OBSMJD" "HJD"
      "RA" "DEC" "RAD" "DECD" "TELRA" "TELDEC" "AZIMUTH" "ELVATION" "AIRMASS"
      "EXPTIME" "EXPOSURE" "GAIN" "READNOI" "DARKCUR"
      "MAGZP" "MAGZPUNC" "MAGZPRMS" "CLRCOEFF" "SATURATE" "MAGLIM" "SEEING"
      "PIXSCALE" "PIXSCALX" "PIXSCALY"
      "CCD_ID" "CCDNAME" "AMP_ID" "AMP_NAME"
      "TEMPTURE" "HUMIDITY" "WINDSPD" "WINDDIR"
      "MOONALT" "MOONILLF" "MOONPHAS" "SUNALT"
      "INFOBITS" "STATUS" "PROCVSN")
    (call-next-method))
   :test 'equalp))

(defmethod get-standard-filter-for-instrument ((inst %ztf) fits-file)
  (let ((filter (cf:read-fits-header fits-file "FILTER" :extension 1)))
    (when (or (not filter) (not (stringp filter)) (< (length filter) 1))
      (error "FILTER keyword not found in ZTF image ~A" fits-file))
    ;; ZTF filters: ZTF_g, ZTF_r, ZTF_i  - they are calibrated to PS1 system
    (cond ((or (equalp filter "ZTF_g") (equalp filter "ZTF g") (equalp filter "g")) 
           :gsdss) ;; ZTF g is close to SDSS g 
          ((or (equalp filter "ZTF_r") (equalp filter "ZTF r") (equalp filter "r"))
           :rsdss) ;; ZTF r is close to SDSS r
          ((or (equalp filter "ZTF_i") (equalp filter "ZTF i") (equalp filter "i"))
           :isdss) ;; ZTF i is close to SDSS i
          (t NIL))))

(defmethod get-exptime-for-instrument ((inst %ztf) fits-file)
  (or (cf:read-fits-header fits-file "EXPTIME" :extension 1)
      (cf:read-fits-header fits-file "EXPOSURE" :extension 1)))

(defmethod get-object-for-instrument ((inst %ztf) fits-file)
  ;; ZTF doesn't have traditional OBJECT header, use field ID
  (let ((fieldid (cf:read-fits-header fits-file "FIELDID" :extension 1))
        (qcomment (cf:read-fits-header fits-file "QCOMMENT" :extension 1)))
    (or qcomment
        (format nil "ZTF-field-~A" fieldid)
        "ZTF-SURVEY")))

(defmethod get-object-type-for-instrument ((inst %ztf) fits-file)
  (let ((imgtype (cf:read-fits-header fits-file "IMGTYPE" :extension 1)))
    (cond ((equalp imgtype "object") :OBJECT)
          ((equalp imgtype "bias") :BIAS)
          ((equalp imgtype "flat") :FLAT)
          ((equalp imgtype "dark") :DARK)
          (t :OBJECT)))) ;; science images default to OBJECT

(defmethod get-mjd-start-for-instrument ((inst %ztf) fits-file)
  (cf:read-fits-header fits-file "OBSMJD" :extension 1))

;; use default get-mjd-mid-for-instrument which adds half exptime

(defmethod get-gain-for-instrument ((inst %ztf) fits-file
                                    &key extension)
  (declare (ignore extension))
  (cf:read-fits-header fits-file "GAIN" :extension 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Methods specific to ztf-quadrant
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod is-reduced-for-instrument ((inst ztf-quadrant) fits-file)
  (declare (ignorable inst fits-file))
  :ztf-ipac)

(defmethod get-chip-id-for-instrument ((inst ztf-quadrant) fits-file
                                       &key extension)
  (declare (ignore extension))
  ;; ZTF identifies chips by CCD_ID (1-16) and quadrant QID (1-4)
  (let ((ccdid (or (cf:read-fits-header fits-file "CCDID" :extension 1)
                   (cf:read-fits-header fits-file "CCD_ID" :extension 1)))
        (qid   (cf:read-fits-header fits-file "QID" :extension 1)))
    (if (and ccdid qid)
        (format nil "c~2,'0D_q~D" ccdid qid)
        (or (cf:read-fits-header fits-file "EXTNAME" :extension 1)
            1))))

;; ZTF images are already trimmed, whole image is data section
(defmethod get-datasec-for-instrument ((inst ztf-quadrant) fits-file
                                       &key extension)
  (declare (ignore extension))
  (let ((naxis1 (cf:read-fits-header fits-file "NAXIS1" :extension 1))
        (naxis2 (cf:read-fits-header fits-file "NAXIS2" :extension 1)))
    (vector 1 naxis1 1 naxis2)))

;; image is in extension 1 (primary HDU with data)
(defmethod get-image-extension-for-onechip-instrument ((inst ztf-quadrant)
                                                       fits-file)
  (declare (ignore inst fits-file))
  1)

;; ZTF has calibrated zeropoints in header
;; MAGZP includes color term correction; ZPMED/ZPAVG are direct comparisons
;; Use ZPMED for general photometry without color corrections
;;
;; IPAC zeropoints (MAGZP, ZPMED, ZPAVG) are for the TOTAL counts (DN) in the
;; exposure, mag = ZPMED - 2.5 log10(DN), NOT per second as ATLAS's MAGZPT is.
;; Check: on a 30s quadrant, the header 5-sigma MAGLIM (20.86) is reproduced
;; from the sky noise only with the whole-exposure reading (20.87); a per-second
;; reading gives 24.56.  Treating it as per second made every ZTF magnitude
;; 2.5 log10(30) = 3.69 mag too faint.
;;
;; PS1 -> SDSS.  ZPMED is the median of (m_PS1 - m_inst) over the ZTF
;; calibrators, a PS1-system zeropoint.  MAGZP+CLRCOEFF is the color-term fit
;;    m_PS1 - m_inst = MAGZP + CLRCOEFF * (g-r)_PS1.
;;
;; Our standard filters for ZTF are :xSDSS (our name for the AB bands), and
;; phot-calib calibrates :xSDSS by color-transforming PS1 catalog mags to
;; SDSS (phot-calib/mag-trans.lisp, Tonry et al 2012), so PCZPMAG is
;; effectively ZP_PS1 + T(c) at the median color c of the calibrators.  To be
;; consistent we return ZPMED + T(c) here.  c is not in the header, but since
;; ZPMED ~ MAGZP + CLRCOEFF*c, it is estimated as (ZPMED-MAGZP)/CLRCOEFF.  On a
;; 52-frame test (~/scratch/ztf-calib, Dec 2026) this matched our own
;; SDSS-minus-PS1 ZP to ~0.013 mag rms in g (vs ~0.035 using a fixed c=0.6).
;; In r and i T(c) is nearly color independent (~0.027 and ~0.005).

;; PS1 -> SDSS transforms  x_SDSS = x_PS1 + a0 + a1*c + a2*c^2, c=(g-r)_PS1.
;; DUPLICATED from phot-calib/mag-trans.lisp MAG-TRANS-FUNC-PS1-TO-xSDSS
;; (instrument-id cannot depend on phot-calib); keep the two in step.
(defparameter *ztf-ps1-to-sdss-coeffs*
  '((:gsdss  0.013               0.145 0.019)
    (:rsdss  0.0223 0.004 0.007) ;; = -0.001 + 0.0233 DRAVG correction
    (:isdss -0.005               0.011 0.010)))

(defparameter *ztf-default-calibrator-color* 0.6d0
  "Typical median (g-r)_PS1 of ZTF calibrators, used when it can't be
estimated from the header.")

(defparameter *ztf-sdss-conversion-error* 0.01d0
  "Error (mag) added in quadrature for the PS1->SDSS zeropoint conversion.")

(defun %ztf-calibrator-color (fits-file)
  "Estimate the median (g-r)_PS1 of the ZTF calibrators from
(ZPMED-MAGZP)/CLRCOEFF.  Falls back to *ZTF-DEFAULT-CALIBRATOR-COLOR* when
CLRCOEFF is too small to divide by, and clamps to a sane stellar range."
  (let ((zpmed    (cf:read-fits-header fits-file "ZPMED" :extension 1))
        (magzp    (cf:read-fits-header fits-file "MAGZP" :extension 1))
        (clrcoeff (cf:read-fits-header fits-file "CLRCOEFF" :extension 1)))
    (if (and (realp zpmed) (realp magzp) (realp clrcoeff)
             (> (abs clrcoeff) 0.03))
        (max 0.2d0 (min 1.5d0 (/ (- zpmed magzp) clrcoeff)))
        *ztf-default-calibrator-color*)))

(defun %ztf-ps1-to-sdss-zp-offset (inst fits-file)
  "ZP_SDSS - ZP_PS1 for FITS-FILE's filter at the calibrators' color, or NIL
if the filter has no transform."
  (let ((coeffs (cdr (assoc (get-standard-filter-for-instrument inst fits-file)
                            *ztf-ps1-to-sdss-coeffs*)))
        (c (%ztf-calibrator-color fits-file)))
    (when coeffs
      (destructuring-bind (a0 a1 a2) coeffs
        (+ a0 (* a1 c) (* a2 c c))))))

(defmethod get-calibrated-zeropoint-for-instrument
    ((inst ztf-quadrant) fits-file
     &key extension
       (flux-units :adu)
       (exposure   :one-second))
  "ZTF's ZPMED converted from PS1 to our :xSDSS system (see comments above).
EXPOSURE :EXPTIME gives the zeropoint for total counts (ZPMED as is);
:ONE-SECOND gives it for counts/sec, ZP - 2.5 log10(EXPTIME)."
  (declare (type (member :adu :electrons) flux-units)
           (type (member :one-second :exptime) exposure)
           (ignore extension))
  (let* ((zpmed    (cf:read-fits-header fits-file "ZPMED" :extension 1))
         (zprmsall (cf:read-fits-header fits-file "ZPRMSALL" :extension 1))
         (nmatches (cf:read-fits-header fits-file "NMATCHES" :extension 1))
         (zp-err   (if (and zprmsall nmatches (plusp nmatches))
                       (/ zprmsall (sqrt nmatches))
                       0.02d0)) ;; fallback error estimate
         (sdss-offset (ignore-errors (%ztf-ps1-to-sdss-zp-offset inst fits-file)))
         (gain     (get-gain-for-instrument inst fits-file))
         (exptime  (get-exptime-for-instrument inst fits-file)))
    ;;
    (when (and zpmed sdss-offset gain exptime)
      ;; ZPMED is zeropoint in ADU for the whole exposure (no color term),
      ;; shifted from PS1 to our :xSDSS system
      (let ((zp (+ zpmed sdss-offset)))
        ;; convert to electrons if requested: ZP_e = ZP_adu + 2.5 log(gain)
        (when (eq flux-units :electrons)
          (incf zp (* +2.5d0 (log gain 10))))
        ;; convert to one second if requested: ZP_1s = ZP_exptime - 2.5 log(exptime)
        (when (eq exposure :one-second)
          (decf zp (* +2.5d0 (log exptime 10))))
        ;;
        (values zp (sqrt (+ (expt zp-err 2)
                            (expt *ztf-sdss-conversion-error* 2))))))))

;; bright flux limit uses saturation from header
(defmethod get-bright-flux-limit-for-instrument ((inst ztf-quadrant) fits-file)
  (let ((saturate (cf:read-fits-header fits-file "SATURATE" :extension 1)))
    (or saturate
        (saturation-level inst))))

