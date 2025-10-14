;;;; package.lisp

(defpackage #:svg
  (:use #:cl #:3d-vectors)
  (:export
   #:comment
   #:rectangle
   #:circle
   #:ellipse
   #:rectangle
   #:ellipse
   #:circle
   #:polyline
   #:line
   #:polygon
   #:regular-polygon
   #:star
   #:begin-svg
   #:end-svg
   #:with-svg
   #:text
   #:default-style
   #:*default-alpha*
   #:*default-stroke-width*
   #:*default-stroke-color*
   #:*default-fill-color*
   #:*default-text-style*
   #:style
   ))
