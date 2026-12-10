;; Regression test for the ZTF zeropoint (ztf.lisp GET-CALIBRATED-ZEROPOINT-FOR-INSTRUMENT).
;;
;; IPAC's ZPMED is a zeropoint for the TOTAL counts in the exposure. It was
;; once treated as per-second, which put every ZTF magnitude 2.5 log10(30)
;; = 3.69 mag too faint. This writes a small fake ZTF quadrant with known
;; header values and checks all four FLUX-UNITS x EXPOSURE combinations.
;;
;; Run:  sbcl --non-interactive --load ztf-zeropoint.lisp
;; Exits non-zero on failure.

(eval-when (:load-toplevel :execute)
  (asdf:load-system "instrument-id"))

(defparameter *zpmed*   26.236d0)
(defparameter *gain*    6.1d0)
(defparameter *exptime* 30d0)

(defun make-fake-ztf-file (path)
  (cf:with-new-fits-file (path ff :overwrite t)
    (cf:add-image-to-fits-file ff :float (vector 8 8)
                               :create-data (make-array '(8 8)
                                                        :element-type 'single-float
                                                        :initial-element 0.0))
    (loop for (key value) in `(("INSTRUME" "ZTF/MOSAIC")
                               ("ORIGIN"   "Zwicky Transient Facility")
                               ("FILTER"   "ZTF_r")
                               ("EXPTIME"  ,*exptime*)
                               ("GAIN"     ,*gain*)
                               ("ZPMED"    ,*zpmed*)
                               ("ZPRMSALL" 0.033304d0)
                               ("NMATCHES" 1855)
                               ("SATURATE" 57734.4d0))
          do (cf:write-fits-header ff key value)))
  path)

(defun ztf-zeropoint-test ()
  (let* ((path (format nil "~A/ztf-zeropoint-test-~D.fits"
                       (string-right-trim "/" (namestring (uiop:temporary-directory)))
                       (random 1000000 (make-random-state t))))
         (failures 0))
    (unwind-protect
         (progn
           (make-fake-ztf-file path)
           (let ((inst (instrument-id:identify-instrument path)))
             (unless (typep inst 'instrument-id:ztf-quadrant)
               (error "Fake file identified as ~A, not ZTF-QUADRANT" inst))
             (loop for (units exposure expected)
                     in `((:adu       :exptime    ,*zpmed*)
                          (:adu       :one-second ,(- *zpmed* (* 2.5d0 (log *exptime* 10))))
                          (:electrons :exptime    ,(+ *zpmed* (* 2.5d0 (log *gain* 10))))
                          (:electrons :one-second ,(+ *zpmed* (* 2.5d0 (log *gain* 10))
                                                      (* -2.5d0 (log *exptime* 10)))))
                   do (let ((zp-inst (instrument-id:get-calibrated-zeropoint-for-instrument
                                      inst path :flux-units units :exposure exposure))
                            ;; the -FOR-FITS wrapper is what the calibrate step calls
                            (zp-fits (instrument-id:get-calibrated-zeropoint-for-fits
                                      path :flux-units units :exposure exposure)))
                        (dolist (zp (list zp-inst zp-fits))
                          (let ((ok (and zp (< (abs (- zp expected)) 1d-6))))
                            (format t "~:[FAIL~;ok  ~] ~10A ~11A zp=~,4F expected=~,4F~%"
                                    ok units exposure zp expected)
                            (unless ok (incf failures))))))))
      (when (probe-file path) (delete-file path)))
    (format t "~:[~D FAILURE(S)~;all passed~*~]~%" (zerop failures) failures)
    (zerop failures)))

(uiop:quit (if (ztf-zeropoint-test) 0 1))
