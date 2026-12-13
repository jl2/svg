;; svg.lisp

(defpackage #:svg-examples
  (:use #:cl #:3d-vectors)
  (:export
   #:start-examples
   #:poly-example
   #:mandel-svg
   #:polygon-art
   #:mandel-example
   #:polygon-example
   #:gen-wat-art
   ))

(in-package #:svg-examples)

(defun start-examples ()
  (let ((easy-handler (make-instance 'hunchentoot:easy-acceptor :port 4242)))
    (hunchentoot:start easy-handler)
    (format t "Visit:~%~{~a~}" (mapcar #'car hunchentoot::*easy-handler-alist*))
    easy-handler))

(defun poly-example (&key
                       (stream *standard-output*)
                       (count (+ 180 (random 180)))
                       (center (vec2 0 0))
                       (sides (+ 3 (random 7)))
                       (spins (1+ (random 5.0)))
                       (offset (random (/ pi 2)))
                       (step (1+ (random 5))))
  (svg:with-svg (stream 1200 1200 :default-stroke-width 0.0015)
    (let ((msg  (format nil "(svg-examples:poly-example :count ~a :center ~a :sides ~a :spins ~a :offset ~a :step ~a)"
                        count center sides spins offset step)))
      (svg:comment stream msg)
      (when (boundp 'hunchentoot:*acceptor*)
        (hunchentoot:log-message* :info msg)))
    (loop :for i :below count :by step :do
      (svg:regular-polygon
       stream
       center
       sides
       (- 1.0 (/ i count))
       :angle-offset (+ offset (* i (/ pi (/ count spins))))
       :stroke-color (vec4 0 0.8 0 1)
       :fill-color (vec4 (random 1.0) (+ 0.2 (random 0.5)) (random 1.0) 0.25)))))

(hunchentoot:define-easy-handler (gensvg :uri "/") ()
  (setf (hunchentoot:content-type*) "image/svg+xml")
  (with-output-to-string (stream)
    (poly-example :stream stream)))

(defun complex-to-vector (num)
  (vec2 (realpart num) (imagpart num)))

(defun random-complex (&optional (width 5.0) (height 5.0))
  (complex (- (/ width 2.0) (random width))
           (- (/ height 2.0) (random height))))

(defun mandel-iterate (z &optional (c 0.0) (exp 2.0))
  (+ c (expt z exp)))

(defun mandel-svg (&key (stream *standard-output*)
                     (c (random-complex 3.8 3.80))
                     (exp (+ 1.0  (random pi))))
  (svg:with-svg (stream
                     2048 2048
                     :default-stroke-width 0.000015
                     :view-min (vec2 -2.5 -2.5)
                     :view-width (vec2 5.0 5.0)
                     :title (format nil "C: ~a exp: ~a" c exp))
    (let ((msg (format nil "(svg-examples:mandel-svg :c ~a :exp ~a)"
                       c exp)))
      (svg:comment stream msg)
      (when (boundp 'hunchentoot:*acceptor*)
        (hunchentoot:log-message* :info msg)))

    (loop
      :with xmin = -1.25
      :with xmax = 1.25
      :with xcount = 8
      :with dx = (/ (- xmax xmin)
                    xcount)
      :for i :below xcount
      :for curx = (+ xmin (* dx i))
      :do
         (loop
           :with ymin = -1.25
           :with ymax = 1.25
           :with ycount = 256
           :with dy = (/ (- ymax ymin)
                         ycount)
           :for j :below ycount
           :for cury = (+ ymin (* dy j))
           :for pt = (complex curx cury)

           :do
              (loop
                :with alpha = 0.2
                :for mpt = pt :then goes-to
                :for i :below 9
                :while (< (abs mpt) 4.0)
                :for goes-to = (mandel-iterate mpt c exp)
                  :then (mandel-iterate goes-to c exp)
                :with green = (random 0.2)
                :for color :in (list (vec4 (random 0.2) green (random 1.0) alpha)
                                     (vec4 (random 0.3) green (random 0.9) alpha)
                                     (vec4 (random 0.4) green (random 0.8) alpha)
                                     (vec4 (random 0.5) green (random 0.7) alpha)
                                     (vec4 (random 0.6) green (random 0.6) alpha)
                                     (vec4 (random 0.7) green (random 0.5) alpha)
                                     (vec4 (random 0.8) green (random 0.4) alpha)
                                     (vec4 (random 0.9) green (random 0.3) alpha)
                                     (vec4 (random 1.0) green (random 0.2) alpha))
                :do
                   (svg:line stream
                             (complex-to-vector mpt)
                             (complex-to-vector goes-to)
                             :stroke-width 0.002
                             :stroke-color color)

                )
           ))
        (svg:circle stream (complex-to-vector c) (/ 2.5 120) :fill-color (vec4 1.0 0.0 0.0 0.5))
        ;; (let* ((count 3600))
        ;;   (loop
        ;;     :for pts = (sort (loop :for pt = (+ (random-complex)) :then (+ (mandel-iterate pt))
        ;;                            :for j :below 3
        ;;                            :collecting pt)
        ;;                      #'<
        ;;                      :key #'abs)
        ;;     :for i :below count :by 1
        ;;     :do
        ;;        (svg:polygon stream (mapcar #'complex-to-vector pts)
        ;;                     :stroke-color (vec4 (random 0.2) (random 0.2) (random 0.2) 0.8)
        ;;                     :stroke-width 0.0014
        ;;                     :fill-color (vec4 (random 0.5) (+ 0.2 (random 0.125)) (random 0.5) 0.000125)
        ;;                     )))
        ))
(hunchentoot:define-easy-handler (mandelsvg :uri "/mandel") ()
  (setf (hunchentoot:content-type*) "image/svg+xml")
  (with-output-to-string (outf)
    (mandel-svg :stream outf)))

(hunchentoot:define-easy-handler (testsvg :uri "/test") ()
  (setf (hunchentoot:content-type*) "image/svg+xml")
  (with-output-to-string (outf)
    (svg:with-svg (outf
                   600 600
                   :default-stroke-width 0.0015
                   :view-min (vec2 -1.5 -1.5)
                   :view-width (vec2 3.0 3.0))
      (let* ((count 100))
        (loop
          :for i :below count :by 1
          :for pt1 = (random-complex)
          :for pt2 = (mandel-iterate pt1)
          :for pt3 = (mandel-iterate pt2 )
          :for pt4 = (mandel-iterate pt3 )
          :for pt5 = (mandel-iterate pt4 )
          :for pt6 = (mandel-iterate pt5)
          :do
             (svg:polygon outf (mapcar #'complex-to-vector
                                       (list pt1 pt2 pt3))
                          :stroke-color (vec4 (random 1.0) (+ 0.2 (random 0.5)) (random 1.0) 0.25)
                          :stroke-width 0.014
                          :fill-color (vec4 (random 1.0) (+ 0.2 (random 0.5)) (random 1.0) 0.125)
                          ))))))

(hunchentoot:define-easy-handler (poly-art :uri "/poly-art") ()
  (setf (hunchentoot:content-type*) "image/svg+xml")
  (with-output-to-string (outf)
    (polygon-art :stream outf)))

(defun polygon-art (&key (stream *standard-output*)
                      (count (+ 180 (random 180)))
                      (center (vec2 0 0.0))
                      (sides (+ 3 (random 4)))
                      (spins (1+ (random 2.0)))
                      (offset (random (* pi 7)))
                      (step (1+ (random 5)))
                      )

  (svg:with-svg (stream 1200 1200 :default-stroke-width 0.0015)
    (let ((msg (format nil "(svg-examples:polygon-art :count ~a :center ~a :sides ~a :spins ~a :offset ~a :step ~a)"
                       count center sides spins offset step)))
      (svg:comment stream msg)
      (when (boundp 'hunchentoot:*acceptor*) (hunchentoot:log-message* :info msg)))
    (loop
      :with dt = (/ (* 2 pi) count)
      :for i :below count :by step
      :for tval = (* dt i)
      :do
         (svg:regular-polygon stream
                              (v+ (vec2 (* 0.85 (cos (* 2.0 (+ offset tval))))
                                        (* 0.85 (sin (* offset (+ offset tval)))))
                                  center)
                              sides
                              (* 0.1 (+ 0.1  (* 1.2 (abs (sin (* 9.5 tval))))))
                              :angle-offset (+ offset
                                               (* i
                                                  (/ pi
                                                     (/ count
                                                        spins))))
                              :stroke-color (vec4 0 0.8 0 1)
                              :fill-color (vec4 (random 1.0)
                                                (+ 0.2 (random 0.5))
                                                (random 1.0)
                                                0.25)))))

(defun gen-wat-art (
                    &key
                      (stream *standard-output*)
                      (count (+ 280 (random 900)))
                      (center (vec2 0.0 0.0))
                      (spins (1+ (random 3.0)))
                      (offset (random pi))
                      (step (1+ (random 8)))
                      (c (+ (complex -1.4 -1.4) (random-complex 2.8 2.80)))
                      (exp (+ 1.1  (random pi)))
                      (color-map (list (vec4 (random 1.0) #1=(random 0.3) (random 1.0) (random 0.4))
                                       (vec4 (random 0.9) #1# (random 0.9) (random 0.4))
                                       (vec4 (random 0.7) #1# (random 0.8) (random 0.4))
                                       (vec4 (random 0.4) #1# (random 0.7) (random 0.4))
                                       (vec4 (random 0.6) #1# (random 0.6) (random 0.4))
                                       (vec4 (random 0.7) #1# (random 0.5) (random 0.4))
                                       (vec4 (random 0.8) #1# (random 0.4) (random 0.4))
                                       (vec4 (random 0.9) #1# (random 0.9) (random 0.4))
                                       (vec4 (random 1.0) #1# (random 0.2) (random 0.4))))
                      (xmin -2.25)
                      (xmax 2.25)
                      (xcount 40)
                      (ymin -2.25)
                      (ymax 2.25)
                      (ycount 40))


  (svg:with-svg (stream 1000 1000 :default-stroke-width 0.0015)
    (let ((msg (format nil "~%(svg-examples:gen-wat-art :count ~a :center ~a ~
 :spins ~a :offset ~a :step ~a ~
 :c ~a :exp ~a :color-map ~a ~
 :xmin ~a :xmax ~a :xcount ~a :ymin ~a :ymax ~a :ycount ~a)"
                       count
                       center
                       spins
                       offset
                       step
                       c
                       exp
                       (format nil "(~{~a~^ ~})" color-map)
                       xmin
                       xmax
                       xcount
                       ymin
                       ymax
                       ycount
                       )))
      (svg:comment stream msg)
      (when (boundp 'hunchentoot:*acceptor*)
        (hunchentoot:log-message* :info msg)))
    (loop
      :with dx = (/ (- xmax xmin)
                    xcount)
      :for i :below xcount
      :for curx = (+ xmin (* dx i))
      :do
         (loop
           :with dy = (/ (- ymax ymin)
                         ycount)
           :for j :below ycount
           :for cury = (+ ymin (* dy j))
           :for pt = (complex curx cury)

           :do
              (loop
                :for mpt = pt :then goes-to
                :for i :below 8
                :while (< (abs mpt) 6.0)
                :for goes-to = (mandel-iterate mpt c exp)
                  :then (mandel-iterate goes-to c exp)
                :for color :in color-map

                :do
                   (svg:regular-polygon stream
                                        (v* 0.0125 (v+ center
                                                       (complex-to-vector goes-to)
                                                      (vec2 curx cury)
                                                   ))
                                        (+ 3 i)
                                        (* (/ 1 (+ 30 i)) (sqrt (abs mpt)))
                                        :angle-offset (+ spins (+ offset
                                                                  (* (realpart goes-to)
                                                                     (1+ i) 
                                                                     pi
                                                                     )))
                                        :stroke-color (vec4 0 0.8 (random 0.3) 1)
                                        :fill-color color))))))



(hunchentoot:define-easy-handler (wat-art :uri "/wat-art") ()
  (setf (hunchentoot:content-type*) "image/svg+xml")
  (with-output-to-string (outf)
    (gen-wat-art :stream outf)))

