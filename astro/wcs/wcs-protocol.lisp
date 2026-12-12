
(in-package wcs)

#|
The WCS protocol: generic functions for converting between pixels,
world xy and RA,Dec, for any 2d sky WCS.  This package has methods for
its own WCS structures (TAN, SIN, TAN with TPV or SIP distortion), and
other packages add methods for theirs - eg WCSLIB adds them for a
WCSLIB:WCSLIB-WCS, whose structure includes WCS:WCS.

Conventions, the same for every method:

 - pixels are 1-based, the FITS convention: to use 0-based array
   indices, add 1 to pixels given, and subtract 1 from pixels returned
 - RA,Dec (or other longitude,latitude) are in degrees, longitude in
   [0,360)
 - world xy are the coordinates (x,y), in degrees, of the projection
   plane that the projection (TAN, SIN, ...) maps to RA,Dec, with +x
   East and +y North at CRVAL (for the usual LONPOLE).  They include any distortion (SIP, TPV).
   They are WCSLIB's "intermediate world coordinates" for celestial
   axes.
 - each function returns a third value, true if the point could be
   converted.  It is NIL for a point that the projection cannot
   represent, such as one more than 90 deg from CRVAL for TAN and SIN,
   or a pixel beyond the limb for SIN.  The first two values are then
   a stand-in.  Pixels returned with OK=NIL are always far off any
   image, so that callers testing only whether a point is on the image
   get the right answer.  For the WCS structures of this package the
   stand-in is the answer for the nearest representable point (eg at
   90 deg for TAN, ~1d16 deg out).  Bad input, or a WCS that the method
   cannot handle, signals an error instead.

Methods for WCS structures of this package are thread safe; a WCSLIB
WCS is not, and must be used by one thread at a time (see WCSLIB:WCS-COPY).
|#

(defgeneric wcs-convert-pix-xy-to-ra-dec (wcs xp yp)
  (:documentation
   "Convert pixel XP,YP (1-based) to RA,Dec in degrees, returning
 (VALUES RA DEC OK).  See the WCS protocol in wcs-protocol.lisp."))

(defgeneric wcs-convert-ra-dec-to-pix-xy (wcs ra dec)
  (:documentation
   "Convert RA,DEC in degrees to pixel XP,YP (1-based), returning
 (VALUES XP YP OK).  See the WCS protocol in wcs-protocol.lisp."))

(defgeneric wcs-convert-pix-xy-to-world-xy (wcs px py)
  (:documentation
   "Convert pixel PX,PY (1-based) to world x,y in degrees: the
coordinates of the projection plane, which the projection (TAN, SIN)
maps to RA,Dec, with +x East and +y North at CRVAL.  This includes any
SIP or TPV distortion; without distortion it is CD.(pixel-CRPIX).
Returns (VALUES X Y OK).  See the WCS protocol in wcs-protocol.lisp."))

(defgeneric wcs-convert-world-xy-to-pix-xy (wcs x y)
  (:documentation
   "Convert world x,y in degrees (see WCS-CONVERT-PIX-XY-TO-WORLD-XY)
to pixel PX,PY (1-based), inverting any SIP or TPV distortion exactly.
Returns (VALUES PX PY OK).  See the WCS protocol in wcs-protocol.lisp."))

(defgeneric wcs-convert-ra-dec-to-world-xy (wcs ra dec)
  (:documentation
   "Convert RA,DEC in degrees to world x,y in degrees (see
WCS-CONVERT-PIX-XY-TO-WORLD-XY).  This is the projection alone, so it
does not depend on CRPIX, the CD matrix or any distortion.  Returns
 (VALUES X Y OK).  See the WCS protocol in wcs-protocol.lisp."))

(defgeneric get-pixel-scale-for-wcs (wcs)
  (:documentation
   "Return the pixel scale in arcsec, the square root of the area of a
pixel at the reference point."))
