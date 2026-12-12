---
title: "wcs"
subtitle: "World coordinate systems for sky images, in pure Common Lisp"
lang: en
toc-title: Contents
---

# What it is

The `wcs` system converts between pixel coordinates of a sky image and
RA, Dec, in pure Lisp, with no foreign libraries and no other dependencies.
It handles the projections used for ordinary optical images:

- TAN (gnomonic), the usual one;
- SIN (orthographic);
- TAN with TPV distortion (SCAMP's, also written as TAN with PV keywords);
- TAN with SIP distortion (astrometry.net's, and Spitzer's).

It also has a one-dimensional linear WCS, for spectra and the like.

For any other projection, or a WCS with more than two axes, use `wcslib` in
`astro/wcslib`, the Lisp interface to WCSLIB. The two share the conversion
functions described here (see [Working with wcslib](#working-with-wcslib)).

Load it with

```lisp
(asdf:load-system "wcs")
```

The package is `wcs`; the examples below use its symbols with the `wcs:`
prefix.

# Getting a WCS

## From a FITS file

The usual way is to read the WCS of an image with the `cfitsio` system,
which makes the right structure from the header's `CTYPE` keywords:

```{.lisp .norun}
(cf:read-wcs "image.fits")                  ; the primary HDU
(cf:read-wcs "image.fits" :extension 2)
```

and `cf:write-wcs` writes one back to a header. A header whose axes are
latitude first (`CTYPE1 = 'DEC--TAN'`) is read into the usual order.

## Making one

Each WCS is a structure, and can be made directly:

```lisp
(defparameter *wcs*
  (wcs:make-wcs-radec-tan :crval1 150d0 :crval2 2d0
                          :crpix1 1024.5d0 :crpix2 1024.5d0
                          :cd1_1 (/ -1d0 3600) :cd1_2 0d0
                          :cd2_1 0d0 :cd2_2 (/ 1d0 3600)
                          :equinox 2000d0))
```

This is a TAN WCS with 1 arcsecond pixels, north up and east to the left.
The slots are double floats. The structures are:

| structure | projection | extra slots |
|---|---|---|
| `wcs-radec-tan` | TAN | |
| `wcs-radec-sin` | SIN | |
| `wcs-radec-tan-tpv` | TAN with TPV | `pv1vec`, `pv2vec` |
| `wcs-radec-tan-sip` | TAN with SIP | `a`, `b`, `ap`, `bp` |
| `wcs-radec-zpn` | ZPN (stored only, no conversions) | `np`, `pvec` |
| `wcs-linear` | 1-d linear | `crval1`, `crpix1`, `cdelt1` |

All the two-dimensional ones include `wcs-2d`, whose slots `crval1`,
`crval2`, `crpix1`, `crpix2`, `cd1_1`, `cd1_2`, `cd2_1`, `cd2_2`,
`equinox` and `lonpole` are read with `wcs:wcs-2d-crval1` and so on. All of
them include `wcs`, the type of every WCS.

`lonpole` is the FITS `LONPOLE` in degrees, or NIL (the usual case) for
the default: 180, or 0 when `CRVAL2` is exactly +90. A non-default value
turns the projection plane about `CRVAL` by `LONPOLE` − 180°. `cf:read-wcs`
reads it, and `cf:write-wcs` writes it only when it is not NIL. `LATPOLE`
has no effect on these projections, so it is not kept.

Two functions make a TAN WCS from a pixel scale and an orientation.
`build-wcs-radec-tan` takes the scale in arcseconds, the angle of north from
+y, and which side east is on:

```lisp
(wcs:build-wcs-radec-tan 0.3d0 0 :left :crval1 150 :crval2 2
                                       :crpix1 1024.5 :crpix2 1024.5)
;; CD matrix: -8.333333333333333d-5, 0, 0, 8.333333333333333d-5
```

`make-tan-proj-wcs-from-field-info` follows the FITS `CROTA2` convention
instead: the angle is `CROTA2`, and the x and y scales are `CDELT1` and
`CDELT2` in arcseconds, with their signs, so north up and east left needs a
negative x scale. See their docstrings for the details.

# Converting coordinates

## The functions

| function | returns |
|---|---|
| `(wcs-convert-pix-xy-to-ra-dec wcs x y)` | RA, Dec, OK |
| `(wcs-convert-ra-dec-to-pix-xy wcs ra dec)` | x, y, OK |
| `(wcs-convert-pix-xy-to-world-xy wcs x y)` | world x, y, OK |
| `(wcs-convert-world-xy-to-pix-xy wcs wx wy)` | x, y, OK |
| `(wcs-convert-ra-dec-to-world-xy wcs ra dec)` | world x, y, OK |
| `(get-pixel-scale-for-wcs wcs)` | arcseconds per pixel |

```lisp
(wcs:wcs-convert-pix-xy-to-ra-dec *wcs* 1124.5 1024.5)
;; => 149.97220529261645d0, 1.9999997648602243d0, T

(wcs:wcs-convert-ra-dec-to-pix-xy *wcs* 149.99 2.01)
;; => 1060.4580876334192d0, 1060.5000760325024d0, T

(wcs:get-pixel-scale-for-wcs *wcs*)
;; => 1.0d0
```

The conventions:

- **Pixels are counted from 1**, as in FITS: the centre of the first pixel
  is (1, 1). To use 0-based array indices, add 1 to pixels given and
  subtract 1 from pixels returned.
- The arguments can be any real numbers.
- RA and Dec are in degrees, and RA is always in [0, 360).
- The third value, OK, is T if the point could be converted (see
  [Points that cannot be converted](#points-that-cannot-be-converted)).

These are generic functions, so other kinds of WCS can have methods too;
`wcslib` adds them for a WCSLIB WCS. Converting one point takes about 100
ns for TAN.

## World xy

World xy are the coordinates, in degrees, of the plane of the projection:
the plane that TAN or SIN maps onto the sky. +x is east and +y north at the
reference point, CRVAL, which is at world xy (0, 0), unless a
non-default `LONPOLE` turns them. They include any distortion. They are what FITS and WCSLIB call intermediate world
coordinates.

```lisp
(wcs:wcs-convert-pix-xy-to-world-xy *wcs* 1124.5 1024.5)
;; => -0.027777777777777776d0, 0.0d0, T

(wcs:wcs-convert-world-xy-to-pix-xy *wcs* -0.01d0 0.01d0)
;; => 1060.5d0, 1060.5d0, T

(wcs:wcs-convert-ra-dec-to-world-xy *wcs* 149.99 2.01)
;; => -0.009988357675949747d0, 0.010000021120139549d0, T
```

Without distortion, world xy is the CD matrix times (pixel − CRPIX).
`wcs-convert-ra-dec-to-world-xy` is the projection alone, so it does not
depend on CRPIX, the CD matrix or any distortion.

## Points that cannot be converted

TAN and SIN show only the half of the sky around the reference point. A
point more than 90° from it cannot be converted. It is not an error: the
third value is NIL, and the point is put where one at 90° in the same
direction would be. For TAN that is far off any image, about 10^16^ degrees
out; for SIN it is on the limb:

```lisp
(wcs:wcs-convert-ra-dec-to-pix-xy *wcs* 330 -2)
;; => -3.3685599209617983d21, 207289.30624709636d0, NIL
```

So a test of whether a point is on the image gives the right answer even if
it ignores OK. Without this limit, TAN would put a point on the far side of
the sky at its mirror image on the near side, possibly on the image.

Likewise, for SIN, a pixel beyond the limb of the projection gives the
point on the limb and NIL.

# Distortion

## TPV

A TPV WCS (`wcs-radec-tan-tpv`) has polynomials in world xy, with the
coefficients `PV1_0` to `PV1_39` and `PV2_0` to `PV2_39` in the vectors
`pv1vec` and `pv2vec`, indexed as in the header. They are applied after the
CD matrix. The coefficients follow the [TPV
convention](https://fits.gsfc.nasa.gov/registry/tpvwcs/tpv.html), including
its defaults: a coefficient missing from the end of a vector is 0, except
`PV1_1` and `PV2_1`, which are 1. Empty vectors are plain TAN.

```lisp
(defparameter *tpv*
  (wcs:make-wcs-radec-tan-tpv
   :crval1 150d0 :crval2 2d0 :crpix1 1024.5d0 :crpix2 1024.5d0
   :cd1_1 (/ -1d0 3600) :cd2_2 (/ 1d0 3600)
   :pv1vec (coerce '(0d0 1d0 0d0 0d0 0d0 0.01d0)
                   '(simple-array double-float (*)))
   :pv2vec (coerce '(0d0 1d0) '(simple-array double-float (*)))))

(wcs:wcs-convert-pix-xy-to-ra-dec *tpv* 1824.5 1824.5)
;; => 149.77711913229123d0, 2.222204311346485d0, T
```

The polynomials have no closed-form inverse, so sky to pixel is found by
Newton iteration, starting from plain TAN. It signals an error if it does
not converge, which can happen far outside the image, where the polynomials
are not meant to be used.

## SIP

A SIP WCS (`wcs-radec-tan-sip`) has polynomials in the pixel offsets from
CRPIX, applied before the CD matrix. Each of `a`, `b`, `ap` and `bp` is a
`sip-cor`, or NIL if absent, with the order and a matrix of coefficients
indexed (p q) for `A_p_q`:

```lisp
(defparameter *sip*
  (wcs:make-wcs-radec-tan-sip
   :crval1 150d0 :crval2 2d0 :crpix1 1024.5d0 :crpix2 1024.5d0
   :cd1_1 (/ -1d0 3600) :cd2_2 (/ 1d0 3600)
   :a (wcs:make-sip-cor
       :order 2
       :matrix (make-array '(3 3) :element-type 'double-float
                                  :initial-contents '((0d0 0d0 0d0)
                                                      (0d0 0d0 0d0)
                                                      (1d-6 0d0 0d0))))))

(wcs:wcs-convert-pix-xy-to-world-xy *sip* 2024.5 1024.5)
;; => -0.27805555555555556d0, 0.0d0, T     (plain TAN: -0.2777...)
```

Sky to pixel inverts A and B exactly, by Newton iteration. The reverse
polynomials AP and BP, if present, are only the starting point, as they are
a fit that is often good to only a few tenths of a pixel.

The polynomials are applied about the current CRPIX. WCSLIB instead keeps
them about the CRPIX of the header they were read from, so the two differ if
CRPIX is changed after reading.

# One-dimensional WCS

`wcs-linear` is a linear WCS for one axis, for spectra and the like:

```lisp
(defparameter *lin*
  (wcs:make-wcs-linear :crval1 5000d0 :crpix1 10d0 :cdelt1 2.5d0))

(wcs:wcs-convert-p-to-x *lin* 12)
;; => 5005.0d0

(wcs:wcs-convert-x-to-p *lin* 5005)
;; => 12.0d0
```

# Other functions

`wcs-position-angle-to-pixel-unit-vector` gives the direction, in pixels,
of a position angle on the sky (degrees from north through east), at the
reference point:

```lisp
(wcs:wcs-position-angle-to-pixel-unit-vector *wcs* 90)   ; east
;; => -1.0d0, 0.0d0
```

# Working with wcslib

`wcslib`, in `astro/wcslib`, adds methods for its `wcslib-wcs` to the
conversion functions above, and a `wcslib-wcs` is also a `wcs:wcs`. So code
written with these functions works with either kind of WCS, with the same
conventions. For the same header the two agree to about 10^-13^ arcseconds
in world xy. Loading `wcs` does not load `wcslib`.

The system `cairoplot-wcs`, in `astro/cairoplot-wcs`, uses these functions
to place images and contours on `cl-cairoplot` sky plots, so it takes any
`wcs:wcs`.

# Limits

- Only zenithal projections about the reference point are handled.
- ZPN structures can be read and written, but not converted.
- The structures are thread safe; a `wcslib-wcs` is not.

# Tests

`test-wcs.lisp` checks the conversions against WCSLIB, so it needs the
`wcslib` system and the WCSLIB C library:

```{.lisp .norun}
(asdf:load-system "wcslib")
(asdf:load-system "wcs")
(load (asdf:system-relative-pathname "wcs" "test-wcs.lisp"))
(wcs-tests:run-tests)   ; T if all passed
```

It checks TAN and SIN at several pointings, each of the 40 TPV terms, the TPV
defaults, SIP with and without AP and BP, world xy, the third value, `LONPOLE` and
the poles, and that
the same functions give the same answers for an `astro/wcs` and a WCSLIB WCS
of one header.
