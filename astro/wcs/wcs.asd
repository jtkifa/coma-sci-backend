

;; asdf file for wcs


(asdf:defsystem wcs
    :depends-on ()
    ;;
    :components
  ((:file "wcs-package")
   (:file "wcs-structs" :depends-on ("wcs-package" "wcs-protocol"))
   (:file "wcs-protocol" :depends-on ("wcs-package"))
   (:file "pv-corrections" :depends-on ("wcs-package" "wcs-structs"))
   (:file "sip-corrections" :depends-on ("wcs-package" "wcs-structs"))
   (:file "wcs" :depends-on ("wcs-package" "wcs-protocol" "pv-corrections"
			     "sip-corrections" "wcs-structs"))
   (:file "wcs-build" :depends-on ("wcs-package" "wcs-structs"))))




    
