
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
    ;; ZTF filters: ZTF_g, ZTF_r, ZTF_i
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
(defmethod get-calibrated-zeropoint-for-instrument
    ((inst ztf-quadrant) fits-file
     &key extension
       (flux-units :adu)
       (exposure   :one-second))
  (declare (type (member :adu :electrons) flux-units)
           (type (member :one-second :exptime) exposure)
           (ignore extension))
  (let* ((zpmed    (cf:read-fits-header fits-file "ZPMED" :extension 1))
         (zprmsall (cf:read-fits-header fits-file "ZPRMSALL" :extension 1))
         (nmatches (cf:read-fits-header fits-file "NMATCHES" :extension 1))
         (zp-err   (if (and zprmsall nmatches (plusp nmatches))
                       (/ zprmsall (sqrt nmatches))
                       0.02d0)) ;; fallback error estimate
         (gain     (get-gain-for-instrument inst fits-file))
         (exptime  (get-exptime-for-instrument inst fits-file)))
    ;;
    (when (and zpmed gain exptime)
      ;; ZPMED is zeropoint in ADU for the whole exposure (no color term)
      (let ((zp zpmed))
        ;; convert to electrons if requested: ZP_e = ZP_adu + 2.5 log(gain)
        (when (eq flux-units :electrons)
          (incf zp (* +2.5d0 (log gain 10))))
        ;; convert to one second if requested: ZP_1s = ZP_exptime - 2.5 log(exptime)
        (when (eq exposure :one-second)
          (decf zp (* +2.5d0 (log exptime 10))))
        ;;
        (values zp zp-err)))))

;; bright flux limit uses saturation from header
(defmethod get-bright-flux-limit-for-instrument ((inst ztf-quadrant) fits-file)
  (let ((saturate (cf:read-fits-header fits-file "SATURATE" :extension 1)))
    (or saturate
        (saturation-level inst))))

