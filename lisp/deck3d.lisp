;;;; PS1/PS2-Era 3D Cassette & NAB Reel-to-Reel Transport Bay Renderer for DEFTAPE.
;;;; Adapted from cl-LILAC/defmech's pure-Lisp software PS1 rasterizer (whole-pixel
;;;; vertex snap, affine UV mapping, 4x4 Bayer dithering, Gouraud shading, Z-buffer,
;;;; monochrome 64x64 cutout textures) tuned for a subtle studio-hardware aesthetic.
;;;; Zero external dependencies; 0 B steady-state allocation when cached/idle.

(defpackage #:deftape.deck3d
  (:use #:cl)
  (:export #:deck3d
           #:make-deck3d
           #:deck3d-w
           #:deck3d-h
           #:deck3d-rgba
           #:render-tape-bay))

(in-package #:deftape.deck3d)

(deftype f () 'single-float)
(deftype tex64 () '(simple-array (unsigned-byte 8) (4096)))
(deftype fvec () '(simple-array single-float (*)))
(deftype u8vec () '(simple-array (unsigned-byte 8) (*)))
(deftype i32vec () '(simple-array (signed-byte 32) (*)))

(defconstant +near+ 40.0f0)
(defconstant +stride+ 8) ; x y z u v r g b
(defconstant +max-verts+ 12)
(defconstant +pi+ 3.1415927f0)
(defconstant +tau+ 6.2831855f0)

;;; ---------------------------------------------------------------------------
;;; Raster Surface & Persistent State
;;; ---------------------------------------------------------------------------

(defclass deck3d ()
  ((w            :initarg :w            :initform 264    :accessor deck3d-w)
   (h            :initarg :h            :initform 82     :accessor deck3d-h)
   (rgba         :initarg :rgba         :initform nil    :accessor deck3d-rgba)
   (depth        :initarg :depth        :initform nil    :accessor deck3d-depth)
   ;; Camera: eye(0..2) fwd(3..5) right(6..8) up(9..11)
   (view         :initarg :view         :initform (make-array 12 :element-type 'f :initial-element 0.0f0) :accessor deck3d-view)
   (focal        :initarg :focal        :initform 280.0f0 :accessor deck3d-focal)
   (cx           :initarg :cx           :initform 132.0f0 :accessor deck3d-cx)
   (cy           :initarg :cy           :initform 41.0f0  :accessor deck3d-cy)
   (in           :initarg :in           :initform (make-array (* +stride+ +max-verts+) :element-type 'f :initial-element 0.0f0) :accessor deck3d-in)
   (cut          :initarg :cut          :initform (make-array (* +stride+ +max-verts+) :element-type 'f :initial-element 0.0f0) :accessor deck3d-cut)
   (vcount       :initarg :vcount       :initform 0      :accessor deck3d-vcount)
   ;; Dirty cache keys so idle frames do 0 work and allocate 0 B
   (last-angle-q :initarg :last-angle-q :initform -99999 :accessor deck3d-last-angle-q)
   (last-engage-q :initarg :last-engage-q :initform -1   :accessor deck3d-last-engage-q)
   (last-ratio-q :initarg :last-ratio-q :initform -1     :accessor deck3d-last-ratio-q)
   (last-play    :initarg :last-play    :initform -1     :accessor deck3d-last-play)
   (last-rec     :initarg :last-rec     :initform -1     :accessor deck3d-last-rec))
  (:documentation "PS1/PS2 software 3D tape bay rasterizer state (CLOS for live hot-reload safety)."))

(defun make-deck3d (&optional (w 264) (h 82))
  "Create a DECK3D 3D tape-bay surface of dimensions W x H."
  (let ((d (make-instance 'deck3d
            :w w :h h
            :rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 0)
            :depth (make-array (* w h) :element-type '(signed-byte 32) :initial-element 0))))
    (setup-camera d 0.0f0 -284.0f0 102.0f0 0.0f0 4.0f0 -5.0f0 :fov-width 1.22f0)
    d))

(defun setup-camera (d ex ey ez tx ty tz &key (fov-width 1.18f0))
  (let* ((v (deck3d-view d))
         (dx (- tx ex)) (dy (- ty ey)) (dz (- tz ez))
         (flat (max 1.0f0 (sqrt (+ (* dx dx) (* dy dy)))))
         (dist (sqrt (+ (* flat flat) (* dz dz))))
         (fx (/ dx dist)) (fy (/ dy dist)) (fz (/ dz dist))
         (rx (- (/ dy flat))) (ry (/ dx flat))
         (ux (* (- fz) (/ dx flat)))
         (uy (* (- fz) (/ dy flat)))
         (uz (/ flat dist)))
    (setf (aref v 0) ex  (aref v 1) ey  (aref v 2) ez
          (aref v 3) fx  (aref v 4) fy  (aref v 5) fz
          (aref v 6) rx  (aref v 7) ry  (aref v 8) 0.0f0
          (aref v 9) ux  (aref v 10) uy (aref v 11) uz
          (deck3d-focal d) (/ (float (deck3d-w d) 1.0f0) fov-width)
          (deck3d-cx d) (* 0.5f0 (float (deck3d-w d) 1.0f0))
          (deck3d-cy d) (* 0.5f0 (float (deck3d-h d) 1.0f0)))
    d))

;;; ---------------------------------------------------------------------------
;;; 4x4 Ordered Bayer Dithering (Subtle PS1/PS2 Hardware Quantization)
;;; ---------------------------------------------------------------------------

(declaim (type (simple-array fixnum (16)) *bayer*))
(defparameter *bayer*
  (make-array 16 :element-type 'fixnum
                 :initial-contents '(-4 0 -3 1 2 -2 3 -1 -3 1 -4 0 3 -1 2 -2)))

(declaim (inline put-rgba-dithered))
(defun put-rgba-dithered (rgba idx x y r g b)
  "Write Bayer-dithered 6-bit-feel RGB pixel (opaque) into straight-alpha RGBA8 buffer."
  (declare (type u8vec rgba) (type fixnum idx x y r g b) (optimize (speed 3) (safety 0)))
  (let ((d (ash (aref *bayer* (logior (logand x 3) (ash (logand y 3) 2))) -1)))
    (flet ((q6 (v)
             (declare (type fixnum v))
             (let ((c (logand #xfc (max 0 (min 255 (+ v d))))))
               (logior c (ash c -6)))))
      (setf (aref rgba idx)       (q6 r)
            (aref rgba (+ idx 1)) (q6 g)
            (aref rgba (+ idx 2)) (q6 b)
            (aref rgba (+ idx 3)) 255))))

;;; ---------------------------------------------------------------------------
;;; Procedural 64x64 Monochrome Brightness Textures (128 = Neutral, 0 = Cutout)
;;; ---------------------------------------------------------------------------

(defun make-tex64 (fn)
  (let ((arr (make-array 4096 :element-type '(unsigned-byte 8))))
    (dotimes (y 64 arr)
      (dotimes (x 64)
        (setf (aref arr (+ x (ash y 6)))
              (max 0 (min 255 (round (funcall fn x y)))))))))

(defun hash2 (x y s)
  (let ((h (logand #xffffffff (+ (* x 374761393) (* y 668265263) (* s 1274126177)))))
    (setf h (logand #xffffffff (* 1103515245 (logxor h (ash h -13)))))
    (logand 255 (ash h -16))))

(defparameter *tex-plain*
  (make-tex64 (lambda (x y) (declare (ignore x y)) 128)))

(defparameter *tex-deck*
  (make-tex64
   (lambda (x y)
     (let ((grain (/ (- (hash2 x y 3) 128) 18.0f0))
           (brush (* 4.0f0 (sin (* (float y 1.0f0) 1.4f0)))))
       (cond
         ((or (= y 0) (= y 63) (= x 0) (= x 63)) 88)
         ((or (= y 31) (= y 32)) 106)
         (t (+ 124 grain brush)))))))

(defparameter *tex-metal*
  (make-tex64
   (lambda (x y)
     (let ((grain (/ (- (hash2 x y 7) 128) 22.0f0))
           (line (* 10.0f0 (sin (* (float y 1.0f0) 0.95f0)))))
       (cond
         ((or (< x 2) (> x 61) (< y 2) (> y 61)) 96)
         (t (+ 132 grain line)))))))

(defparameter *tex-tape*
  (make-tex64
   (lambda (x y)
     (let* ((dx (- (float x 1.0f0) 31.5f0))
            (dy (- (float y 1.0f0) 31.5f0))
            (r (sqrt (+ (* dx dx) (* dy dy))))
            (rings (* 14.0f0 (sin (* r 1.85f0))))
            (grain (/ (- (hash2 x y 11) 128) 24.0f0)))
       (+ 124 rings grain)))))

(defparameter *tex-flange*
  ;; Brushed aluminum NAB flange with 3 crisp kidney cutout holes (0 = transparent!)
  (make-tex64
   (lambda (x y)
     (let* ((dx (- (float x 1.0f0) 31.5f0))
            (dy (- (float y 1.0f0) 31.5f0))
            (r (sqrt (+ (* dx dx) (* dy dy)))))
       (cond
         ((> r 30.8f0) 0)
         (t
          (let* ((theta (atan dy dx))
                 (sec (mod (+ theta +tau+) 2.0943951f0))
                 (sdist (abs (- sec 1.0471976f0)))
                 (ang-w (+ 0.34f0 (* 0.11f0 (max 0.0f0 (min 1.0f0 (/ (- r 11.0f0) 16.0f0))))))
                 (in-cutout (and (> r 11.8f0) (< r 26.2f0) (< sdist ang-w))))
            (if in-cutout
                0
                (let* ((aniso (* 18.0f0 (cos (* 2.0f0 (+ theta 0.55f0)))))
                       (rings (* 5.0f0 (sin (* r 1.6f0))))
                       (rim (if (> r 28.5f0) 24.0f0 0.0f0))
                       (bevel (if (and (> r 10.6f0) (< r 27.4f0) (< sdist (+ ang-w 0.07f0)))
                                  -26.0f0 0.0f0)))
                  (+ 132 aniso rings rim bevel))))))))))

(defparameter *tex-glow*
  (make-tex64
   (lambda (x y)
     (let* ((dx (- (float x 1.0f0) 31.5f0))
            (dy (- (float y 1.0f0) 31.5f0))
            (d (/ (sqrt (+ (* dx dx) (* dy dy))) 31.5f0)))
       (if (>= d 1.0f0) 0 (* 250.0f0 (expt (- 1.0f0 d) 1.7f0)))))))

;;; ---------------------------------------------------------------------------
;;; Core PS1/PS2 Polygon Pipeline (Adapted from defmech/src/raster.lisp)
;;; ---------------------------------------------------------------------------

(defun clear-surface (d r g b)
  (declare (type deck3d d) (type (unsigned-byte 8) r g b) (optimize (speed 3) (safety 0)))
  (let ((rgba (deck3d-rgba d))
        (depth (deck3d-depth d))
        (n (* (deck3d-w d) (deck3d-h d))))
    (declare (type u8vec rgba) (type i32vec depth) (type fixnum n))
    (fill depth 0)
    (loop for i fixnum from 0 below n
          for off fixnum = (ash i 2) do
            (setf (aref rgba off) r
                  (aref rgba (+ off 1)) g
                  (aref rgba (+ off 2)) b
                  (aref rgba (+ off 3)) 255))))

(declaim (inline begin-poly push-corner))
(defun begin-poly (d)
  (setf (deck3d-vcount d) 0))

(defun push-corner (d x y z u v r g b)
  "Project world point into camera space and append to current polygon."
  (declare (type deck3d d) (type f x y z u v r g b) (optimize (speed 3) (safety 0)))
  (let ((n (deck3d-vcount d)))
    (when (< n +max-verts+)
      (let* ((cam (deck3d-view d))
             (dx (- x (aref cam 0)))
             (dy (- y (aref cam 1)))
             (dz (- z (aref cam 2)))
             (k (* n +stride+))
             (in (deck3d-in d)))
        (setf (aref in k)       (+ (* dx (aref cam 6)) (* dy (aref cam 7)))
              (aref in (+ k 1)) (+ (* dx (aref cam 9)) (* dy (aref cam 10)) (* dz (aref cam 11)))
              (aref in (+ k 2)) (+ (* dx (aref cam 3)) (* dy (aref cam 4)) (* dz (aref cam 5)))
              (aref in (+ k 3)) u
              (aref in (+ k 4)) v
              (aref in (+ k 5)) r
              (aref in (+ k 6)) g
              (aref in (+ k 7)) b
              (deck3d-vcount d) (1+ n))))))

(defun clip-near (d)
  (declare (type deck3d d) (optimize (speed 3) (safety 0)))
  (let ((in (deck3d-in d))
        (out (deck3d-cut d))
        (n (deck3d-vcount d))
        (made 0))
    (declare (type fixnum n made))
    (dotimes (a n made)
      (let* ((b (if (= (1+ a) n) 0 (1+ a)))
             (ai (* +stride+ a))
             (bi (* +stride+ b))
             (za (aref in (+ ai 2)))
             (zb (aref in (+ bi 2)))
             (ina (> za +near+))
             (inb (> zb +near+)))
        (when ina
          (dotimes (k +stride+)
            (setf (aref out (+ (* +stride+ made) k)) (aref in (+ ai k))))
          (incf made))
        (when (not (eq ina inb))
          (let ((at (/ (- +near+ za) (- zb za))))
            (dotimes (k +stride+)
              (setf (aref out (+ (* +stride+ made) k))
                    (+ (aref in (+ ai k)) (* at (- (aref in (+ bi k)) (aref in (+ ai k))))))))
          (incf made))))))

(defun fill-tri (d ai bi ci tex mode alpha bias)
  (declare (type deck3d d) (type fixnum ai bi ci alpha bias)
           (type tex64 tex) (type symbol mode)
           (optimize (speed 3) (safety 0)))
  (let* ((c (deck3d-cut d))
         (w (deck3d-w d))
         (h (deck3d-h d))
         (rgba (deck3d-rgba d))
         (depths (deck3d-depth d)))
    (declare (type (integer 0 2048) w h))
    (macrolet ((at (i k) `(aref c (+ ,i ,k)))
               (int (form) `(the (signed-byte 32) (truncate (the (single-float -1f9 1f9) ,form)))))
      (let* ((x0 (at ai 0)) (y0 (at ai 1))
             (x1 (at bi 0)) (y1 (at bi 1))
             (x2 (at ci 0)) (y2 (at ci 1))
             (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0)))))
        (declare (type f area))
        (when (< (abs area) 0.5f0) (return-from fill-tri nil))
        (let* ((left (max 0 (int (min x0 x1 x2))))
               (right (min (1- w) (int (max x0 x1 x2))))
               (top (max 0 (int (min y0 y1 y2))))
               (bottom (min (1- h) (int (max y0 y1 y2)))))
          (declare (type (signed-byte 32) left right top bottom))
          (macrolet
              ((with-slopes (specs &body body)
                 `(let* ,(loop for (name k scale) in specs
                               for dx = (intern (format nil "~a/X" name))
                               for dy = (intern (format nil "~a/Y" name))
                               append `((a (* ,scale (at ai ,k)))
                                        (b (- (* ,scale (at bi ,k)) a))
                                        (dd (- (* ,scale (at ci ,k)) a))
                                        (gx (/ (- (* b (- y2 y0)) (* dd (- y1 y0))) area))
                                        (gy (/ (- (* dd (- x1 x0)) (* b (- x2 x0))) area))
                                        (,dx (int (max -1f9 (min 1f9 gx))))
                                        (,dy (int (max -1f9 (min 1f9 gy))))
                                        (,name (the fixnum
                                                    (truncate
                                                     (the (single-float -1f15 1f15)
                                                          (+ a (* gx (- left x0)) (* gy (- top y0)))))))))
                    (declare (type fixnum ,@(loop for (name) in specs append
                                              (list name (intern (format nil "~a/X" name))
                                                    (intern (format nil "~a/Y" name)))))
                             (ignorable ,@(loop for (name) in specs append
                                            (list name (intern (format nil "~a/X" name))
                                                  (intern (format nil "~a/Y" name))))))
                    ,@body)))
            (with-slopes ((iz 2 1.0f0) (u 3 65536.0f0) (v 4 65536.0f0)
                          (r 5 65536.0f0) (g 6 65536.0f0) (b* 7 65536.0f0))
              (loop for y of-type fixnum from top to bottom do
                (let ((fy (+ 0.5f0 (float y 1.0f0)))
                      (from 1.0f6)
                      (to -1.0f6))
                  (declare (type f fy from to))
                  (flet ((edge (xa ya xb yb)
                           (declare (type f xa ya xb yb))
                           (when (> ya yb) (rotatef xa xb) (rotatef ya yb))
                           (when (and (< ya fy) (< fy yb))
                             (let ((xx (+ xa (/ (* (- fy ya) (- xb xa)) (- yb ya)))))
                               (when (< xx from) (setf from xx))
                               (when (> xx to) (setf to xx))))))
                    (declare (inline edge))
                    (edge x0 y0 x1 y1) (edge x1 y1 x2 y2) (edge x2 y2 x0 y0))
                  (let ((lo (max left (int (fceiling (- from 0.5f0)))))
                        (hi (min right (1- (int (fceiling (- to 0.5f0)))))))
                    (declare (type (signed-byte 32) lo hi))
                    (when (<= lo hi)
                      (let ((skip (- lo left))
                            (down (- y top))
                            (row (* y w)))
                        (declare (type (signed-byte 32) skip down) (type fixnum row))
                        (macrolet ((start (name)
                                     (let ((dx (intern (format nil "~a/X" name)))
                                           (dy (intern (format nil "~a/Y" name))))
                                       `(the (signed-byte 60)
                                             (+ ,name
                                                (the (signed-byte 58) (* skip (the (signed-byte 32) ,dx)))
                                                (the (signed-byte 58) (* down (the (signed-byte 32) ,dy))))))))
                          (let ((ziz (start iz)) (zu (start u)) (zv (start v))
                                (zr (start r)) (zg (start g)) (zb (start b*)))
                            (declare (type (signed-byte 60) ziz zu zv zr zg zb))
                            (loop for x of-type fixnum from lo to hi do
                              (let* ((pi-idx (+ row x))
                                     (near (the (signed-byte 31)
                                                (max 0 (min 1000000000 (the (signed-byte 60) (+ ziz bias))))))
                                     (texel (aref tex (logior (logand 63 (ash zu -16))
                                                              (ash (logand 63 (ash zv -16)) 6)))))
                                (when (and (> texel 0) (>= near (aref depths pi-idx)))
                                  (let* ((pr (min 255 (ash (* texel (the (integer 0 255) (max 0 (min 255 (ash zr -16))))) -7)))
                                         (pg (min 255 (ash (* texel (the (integer 0 255) (max 0 (min 255 (ash zg -16))))) -7)))
                                         (pb (min 255 (ash (* texel (the (integer 0 255) (max 0 (min 255 (ash zb -16))))) -7)))
                                         (off (ash pi-idx 2)))
                                    (declare (type (integer 0 255) pr pg pb) (type fixnum off))
                                    (case mode
                                      (:solid
                                       (setf (aref depths pi-idx) near)
                                       (put-rgba-dithered rgba off x y pr pg pb))
                                      (:add
                                       (put-rgba-dithered rgba off x y
                                                          (min 255 (+ (aref rgba off) pr))
                                                          (min 255 (+ (aref rgba (+ off 1)) pg))
                                                          (min 255 (+ (aref rgba (+ off 2)) pb))))
                                      (otherwise
                                       (let* ((a (min 256 (ash (* alpha texel) -7)))
                                              (keep (- 256 a)))
                                         (put-rgba-dithered
                                          rgba off x y
                                          (min 255 (ash (+ (* a pr) (* keep (aref rgba off))) -8))
                                          (min 255 (ash (+ (* a pg) (* keep (aref rgba (+ off 1)))) -8))
                                          (min 255 (ash (+ (* a pb) (* keep (aref rgba (+ off 2)))) -8)))))))))
                              (incf ziz iz/x) (incf zu u/x) (incf zv v/x)
                              (incf zr r/x) (incf zg g/x) (incf zb b*/x))))))))))
            nil))))))

(defun emit-poly (d tex &key (mode :solid) (alpha 256) (bias 0))
  (declare (type deck3d d) (type tex64 tex) (type fixnum alpha bias) (optimize (speed 3) (safety 0)))
  (let ((n (clip-near d))
        (c (deck3d-cut d))
        (focal (deck3d-focal d))
        (cx (deck3d-cx d))
        (cy (deck3d-cy d)))
    (declare (type (integer 0 13) n))
    (when (>= n 3)
      (dotimes (i n)
        (let* ((k (* i +stride+))
               (scale (/ focal (aref c (+ k 2)))))
          ;; Subtle PS1/PS2 half-pixel snap (keeps crisp hardware solidity with gentle retro charm)
          (flet ((snap (val)
                   (* 0.5f0 (float (the (signed-byte 32)
                                        (round (the (single-float -1f9 1f9)
                                                    (max -20000.0f0 (min 20000.0f0 (* 2.0f0 val))))))
                                   1.0f0))))
            (setf (aref c k)       (snap (+ cx (* (aref c k) scale)))
                  (aref c (+ k 1)) (snap (- cy (* (aref c (+ k 1)) scale)))
                  (aref c (+ k 2)) (/ 1.0f10 (aref c (+ k 2)))))))
      (loop for i fixnum from 1 below (1- n)
            do (fill-tri d 0 (* i +stride+) (* (1+ i) +stride+) tex mode alpha bias))
      t)))

(defun emit-glow-sprite (d x y z size r g b &key (bias 500000))
  (let* ((cam (deck3d-view d))
         (h (* 0.5f0 size))
         (rx (* h (aref cam 6))) (ry (* h (aref cam 7)))
         (ux (* h (aref cam 9))) (uy (* h (aref cam 10))) (uz (* h (aref cam 11))))
    (begin-poly d)
    (push-corner d (+ (- x rx) ux) (+ (- y ry) uy) (+ z uz) 0.0f0 0.0f0 r g b)
    (push-corner d (+ x rx ux) (+ y ry uy) (+ z uz) 63.9f0 0.0f0 r g b)
    (push-corner d (- (+ x rx) ux) (- (+ y ry) uy) (- z uz) 63.9f0 63.9f0 r g b)
    (push-corner d (- x rx ux) (- y ry uy) (- z uz) 0.0f0 63.9f0 r g b)
    (emit-poly d *tex-glow* :mode :add :bias bias)))

;;; ---------------------------------------------------------------------------
;;; Studio Lighting Helper (Warm Key + Cool VFD-Cyan Rim Bounce + Hemisphere)
;;; ---------------------------------------------------------------------------

(defun shade-rgb (nx ny nz base-r base-g base-b &optional (rim-p nil))
  "Compute studio-lit vertex RGB (0..255) from unit normal (NX NY NZ) and base color."
  (declare (type f nx ny nz base-r base-g base-b))
  ;; Warm studio overhead-front-left key light normalized ~(-0.38, -0.62, 0.69)
  (let* ((key (max 0.0f0 (+ (* -0.38f0 nx) (* -0.62f0 ny) (* 0.69f0 nz))))
         ;; Subtle cool VFD-cyan bounce from below-front ~(0.15, -0.55, -0.82)
         (vfd (max 0.0f0 (+ (* 0.15f0 nx) (* -0.55f0 ny) (* -0.82f0 nz))))
         ;; Back-right rim kick ~(0.65, 0.35, 0.67)
         (rim (if rim-p (expt (max 0.0f0 (+ (* 0.65f0 nx) (* 0.35f0 ny) (* 0.67f0 nz))) 2.0f0) 0.0f0))
         (hemi (+ 0.28f0 (* 0.14f0 nz)))
         (lr (+ hemi (* 0.86f0 key) (* 0.08f0 vfd) (* 0.26f0 rim)))
         (lg (+ hemi (* 0.84f0 key) (* 0.24f0 vfd) (* 0.30f0 rim)))
         (lb (+ (* 1.08f0 hemi) (* 0.78f0 key) (* 0.22f0 vfd) (* 0.36f0 rim))))
    (values (max 0.0f0 (min 255.0f0 (* base-r lr)))
            (max 0.0f0 (min 255.0f0 (* base-g lg)))
            (max 0.0f0 (min 255.0f0 (* base-b lb))))))

;;; ---------------------------------------------------------------------------
;;; Low-Poly 3D Hardware Primitives (Zero-Alloc Loop Emission)
;;; ---------------------------------------------------------------------------

(defun draw-quad (d x0 y0 z0 x1 y1 z1 x2 y2 z2 x3 y3 z3 nx ny nz
                    tex br bg bb &key (u0 0.0f0) (v0 0.0f0) (u1 63.9f0) (v1 63.9f0)
                                      (mode :solid) (alpha 256) (bias 0) rim-p)
  (multiple-value-bind (r g b) (shade-rgb nx ny nz br bg bb rim-p)
    (begin-poly d)
    (push-corner d x0 y0 z0 u0 v0 r g b)
    (push-corner d x1 y1 z1 u1 v0 r g b)
    (push-corner d x2 y2 z2 u1 v1 r g b)
    (push-corner d x3 y3 z3 u0 v1 r g b)
    (emit-poly d tex :mode mode :alpha alpha :bias bias)))

(defun draw-box (d cx cy cz hx hy hz tex br bg bb &key rim-p)
  "Draw a 6-sided chamfer-lit low-poly box centered at (CX CY CZ) with half-extents (HX HY HZ)."
  (let ((x0 (- cx hx)) (x1 (+ cx hx))
        (y0 (- cy hy)) (y1 (+ cy hy))
        (z0 (- cz hz)) (z1 (+ cz hz)))
    ;; Front (-Y)
    (draw-quad d x0 y0 z1 x1 y0 z1 x1 y0 z0 x0 y0 z0 0.0f0 -1.0f0 0.0f0 tex br bg bb :rim-p rim-p)
    ;; Top (+Z)
    (draw-quad d x0 y1 z1 x1 y1 z1 x1 y0 z1 x0 y0 z1 0.0f0 0.0f0 1.0f0 tex br bg bb :rim-p rim-p)
    ;; Left (-X)
    (draw-quad d x0 y1 z1 x0 y0 z1 x0 y0 z0 x0 y1 z0 -1.0f0 0.0f0 0.0f0 tex br bg bb :rim-p rim-p)
    ;; Right (+X)
    (draw-quad d x1 y0 z1 x1 y1 z1 x1 y1 z0 x1 y0 z0 1.0f0 0.0f0 0.0f0 tex br bg bb :rim-p rim-p)
    ;; Bottom (-Z)
    (draw-quad d x0 y0 z0 x1 y0 z0 x1 y1 z0 x0 y1 z0 0.0f0 0.0f0 -1.0f0 tex br bg bb)))

(defun draw-y-cylinder (d cx cy0 cy1 cz radius segs angle tex br bg bb
                          &key (cap-front-p t) (cap-tex nil) rim-p)
  "Draw a cylinder whose axis runs along Y from CY0 (front) to CY1 (back) with Gouraud rim shading."
  (let ((step (/ +tau+ (float segs 1.0f0))))
    ;; Cylindrical side wall
    (dotimes (i segs)
      (let* ((a0 (+ angle (* (float i 1.0f0) step)))
             (a1 (+ angle (* (float (1+ i) 1.0f0) step)))
             (c0 (cos a0)) (s0 (sin a0))
             (c1 (cos a1)) (s1 (sin a1))
             (x0 (+ cx (* radius c0))) (z0 (+ cz (* radius s0)))
             (x1 (+ cx (* radius c1))) (z1 (+ cz (* radius s1)))
             (u0 (* 63.0f0 (/ (float i 1.0f0) (float segs 1.0f0))))
             (u1 (* 63.0f0 (/ (float (1+ i) 1.0f0) (float segs 1.0f0)))))
        (multiple-value-bind (r0 g0 b0) (shade-rgb c0 0.0f0 s0 br bg bb rim-p)
          (multiple-value-bind (r1 g1 b1) (shade-rgb c1 0.0f0 s1 br bg bb rim-p)
            (begin-poly d)
            (push-corner d x0 cy0 z0 u0 0.0f0 r0 g0 b0)
            (push-corner d x1 cy0 z1 u1 0.0f0 r1 g1 b1)
            (push-corner d x1 cy1 z1 u1 63.0f0 r1 g1 b1)
            (push-corner d x0 cy1 z0 u0 63.0f0 r0 g0 b0)
            (emit-poly d tex)))))
    ;; Front disc cap (at CY0, facing camera -Y)
    (when cap-front-p
      (let ((ctex (or cap-tex tex)))
        (multiple-value-bind (r g b) (shade-rgb 0.0f0 -1.0f0 0.15f0 br bg bb rim-p)
          (let* ((ca (cos angle))
                 (sa (sin angle)))
            ;; Draw as a textured quad if using cutout texture (so UV rotates cleanly),
            ;; or as low-poly fan for solid discs
            (if (eq ctex *tex-flange*)
                (let* ((r-q (* radius 1.03f0))
                       ;; Rotate 4 corners of quad by ANGLE so NAB cutouts spin smoothly
                       (dx0 (* r-q (- (- ca) sa))) (dz0 (* r-q (- (- sa) (- ca))))
                       (dx1 (* r-q (- ca sa)))     (dz1 (* r-q (+ sa ca)))
                       (dx2 (* r-q (+ ca sa)))     (dz2 (* r-q (- sa ca)))
                       (dx3 (* r-q (+ (- ca) sa))) (dz3 (* r-q (- (- sa) ca))))
                  (begin-poly d)
                  (push-corner d (+ cx dx0) cy0 (+ cz dz0) 0.0f0 0.0f0 r g b)
                  (push-corner d (+ cx dx1) cy0 (+ cz dz1) 63.9f0 0.0f0 r g b)
                  (push-corner d (+ cx dx2) cy0 (+ cz dz2) 63.9f0 63.9f0 r g b)
                  (push-corner d (+ cx dx3) cy0 (+ cz dz3) 0.0f0 63.9f0 r g b)
                  (emit-poly d ctex :bias 12000))
                (dotimes (i segs)
                  (let* ((a0 (+ angle (* (float i 1.0f0) step)))
                         (a1 (+ angle (* (float (1+ i) 1.0f0) step)))
                         (c0 (cos a0)) (s0 (sin a0))
                         (c1 (cos a1)) (s1 (sin a1)))
                    (begin-poly d)
                    (push-corner d cx cy0 cz 31.5f0 31.5f0 r g b)
                    (push-corner d (+ cx (* radius c0)) cy0 (+ cz (* radius s0))
                                 (+ 31.5f0 (* 28.0f0 c0)) (+ 31.5f0 (* 28.0f0 s0)) r g b)
                    (push-corner d (+ cx (* radius c1)) cy0 (+ cz (* radius s1))
                                 (+ 31.5f0 (* 28.0f0 c1)) (+ 31.5f0 (* 28.0f0 s1)) r g b)
                    (emit-poly d ctex))))))))))

;;; ---------------------------------------------------------------------------
;;; Complete 3D Portastudio Cassette & Reel-to-Reel Deck Scene
;;; ---------------------------------------------------------------------------

(defun draw-nab-reel (d cx cz angle tape-r rec-p)
  "Draw a complete 3D NAB aluminum tape reel: rear flange, ferric-oxide tape pack,
front spinning cutout aluminum flange, and protruding 3-prong hub spindle."
  ;; 1. Rear brushed-aluminum flange (recessed at Y=+14..+18)
  (draw-y-cylinder d cx 13.0f0 18.0f0 cz 42.0f0 18 angle *tex-metal* 130.0f0 142.0f0 156.0f0
                   :cap-front-p t :cap-tex *tex-flange*)
  ;; 2. 3D Wound Ferric-Oxide Magnetic Tape Pack Cylinder (Y=-5..+13)
  (draw-y-cylinder d cx -5.0f0 13.0f0 cz tape-r 16 angle *tex-tape* 104.0f0 68.0f0 48.0f0
                   :cap-front-p t :cap-tex *tex-tape*)
  ;; 3. Front beveled aluminum flange rim + cutout disc (Y=-12..-7)
  (draw-y-cylinder d cx -12.0f0 -8.0f0 cz 42.0f0 18 angle *tex-metal* 178.0f0 192.0f0 208.0f0
                   :cap-front-p t :cap-tex *tex-flange* :rim-p t)
  ;; 4. Protruding machined NAB hub collar (ruby during REC, brushed silver otherwise)
  (if rec-p
      (draw-y-cylinder d cx -19.0f0 -11.0f0 cz 13.5f0 12 angle *tex-metal* 232.0f0 68.0f0 74.0f0
                       :cap-front-p t :cap-tex *tex-metal* :rim-p t)
      (draw-y-cylinder d cx -19.0f0 -11.0f0 cz 13.5f0 12 angle *tex-metal* 198.0f0 212.0f0 226.0f0
                       :cap-front-p t :cap-tex *tex-metal* :rim-p t))
  ;; 5. Recessed dark center spindle socket + steel pin
  (draw-y-cylinder d cx -21.0f0 -18.5f0 cz 5.8f0 10 angle *tex-plain* 26.0f0 32.0f0 40.0f0
                   :cap-front-p t :cap-tex *tex-plain*)
  (draw-y-cylinder d cx -23.0f0 -20.5f0 cz 2.6f0 8 angle *tex-metal* 190.0f0 205.0f0 220.0f0
                   :cap-front-p t :cap-tex *tex-metal*))

(defun draw-tape-ribbon (d ax az bx bz y0 y1)
  "Draw a 3D vertical magnetic tape ribbon spanning from (AX AZ) to (BX BZ) across depth [Y0..Y1]."
  (let* ((dx (- bx ax))
         (dz (- bz az))
         (len (max 1.0f0 (sqrt (+ (* dx dx) (* dz dz)))))
         (nx (/ (- dz) len))
         (nz (/ dx len)))
    (draw-quad d ax y0 az bx y0 bz bx y1 bz ax y1 az
               nx -0.35f0 nz *tex-plain* 126.0f0 86.0f0 58.0f0 :bias 8000)))

(defun render-tape-bay (d angle head-engage tape-ratio playing-p recording-p)
  "Render the PS1/PS2 3D cassette/reel bay into DECK3D's RGBA8 buffer if changed.
Returns (DECK3D-RGBA D) with 0 B allocation on steady-state/idle frames."
  (declare (type deck3d d) (type f angle head-engage tape-ratio))
  (let* ((aq (mod (round (* angle 24.0f0)) 151))
         (eq (round (* (max 0.0f0 (min 1.0f0 head-engage)) 20.0f0)))
         (rq (round (* (max 0.0f0 (min 1.0f0 tape-ratio)) 24.0f0)))
         (pf (if playing-p 1 0))
         (rf (if recording-p 1 0)))
    (when (and (= aq (deck3d-last-angle-q d))
               (= eq (deck3d-last-engage-q d))
               (= rq (deck3d-last-ratio-q d))
               (= pf (deck3d-last-play d))
               (= rf (deck3d-last-rec d)))
      (return-from render-tape-bay (deck3d-rgba d)))
    (setf (deck3d-last-angle-q d) aq
          (deck3d-last-engage-q d) eq
          (deck3d-last-ratio-q d) rq
          (deck3d-last-play d) pf
          (deck3d-last-rec d) rf)

    ;; 1. Clear to deep smoked-chassis void
    (clear-surface d 9 13 18)

    ;; 2. Recessed brushed-gunmetal deck cavity (back wall, floor, ceiling, angled side walls)
    ;; Back wall (Y = +26)
    (draw-quad d -168.0f0 26.0f0 58.0f0 168.0f0 26.0f0 58.0f0
                 168.0f0 26.0f0 -54.0f0 -168.0f0 26.0f0 -54.0f0
               0.0f0 -1.0f0 0.0f0 *tex-deck* 38.0f0 48.0f0 60.0f0)
    ;; Deck floor plate (Z = -48, catches studio key light!)
    (draw-quad d -168.0f0 26.0f0 -48.0f0 168.0f0 26.0f0 -48.0f0
                 168.0f0 -38.0f0 -48.0f0 -168.0f0 -38.0f0 -48.0f0
               0.0f0 0.0f0 1.0f0 *tex-deck* 46.0f0 56.0f0 70.0f0)
    ;; Recessed metallic guide plate rail across lower half of backplate
    (draw-box d 0.0f0 21.0f0 -29.0f0 132.0f0 3.0f0 12.0f0 *tex-metal* 58.0f0 70.0f0 84.0f0)
    ;; Left & Right side walls of cassette bay
    (draw-quad d -164.0f0 -36.0f0 56.0f0 -164.0f0 26.0f0 56.0f0
                 -164.0f0 26.0f0 -48.0f0 -164.0f0 -36.0f0 -48.0f0
               1.0f0 0.0f0 0.0f0 *tex-deck* 36.0f0 46.0f0 58.0f0)
    (draw-quad d 164.0f0 26.0f0 56.0f0 164.0f0 -36.0f0 56.0f0
                 164.0f0 -36.0f0 -48.0f0 164.0f0 26.0f0 -48.0f0
               -1.0f0 0.0f0 0.0f0 *tex-deck* 36.0f0 46.0f0 58.0f0)

    ;; 3. Dynamic supply / take-up tape pack radii (physical transfer from L -> R reel!)
    (let* ((ratio (max 0.0f0 (min 1.0f0 tape-ratio)))
           (r-left  (+ 25.0f0 (* 14.0f0 (- 1.0f0 ratio))))
           (r-right (+ 25.0f0 (* 14.0f0 ratio)))
           (reel-z 6.0f0)
           (lx -78.0f0)
           (rx 78.0f0)
           ;; Guide roller coordinates
           (gx1 -52.0f0) (gx2 52.0f0) (gz -28.0f0)
           ;; Headblock rises smoothly on PLAY/REC (engage 0 -> 1 lifts Z by +10mm into tape!)
           (eng (max 0.0f0 (min 1.0f0 head-engage)))
           (head-z (+ -41.0f0 (* 10.0f0 eng))))

      ;; 4. Twin 3D Brushed-Aluminum NAB Reels
      (draw-nab-reel d lx reel-z angle r-left recording-p)
      (draw-nab-reel d rx reel-z (* angle 1.04f0) r-right recording-p)

      ;; 5. Magnetic Tape Ribbon Path (Left Pack -> Left Roller -> Across Heads -> Right Roller -> Right Pack)
      (draw-tape-ribbon d (- lx (* r-left 0.72f0)) (- reel-z (* r-left 0.68f0)) gx1 gz -3.0f0 9.0f0)
      (draw-tape-ribbon d gx1 (- gz 4.0f0) gx2 (- gz 4.0f0) -3.0f0 9.0f0)
      (draw-tape-ribbon d gx2 gz (+ rx (* r-right 0.72f0)) (- reel-z (* r-right 0.68f0)) -3.0f0 9.0f0)

      ;; 6. Spinning Stainless Tape-Guide Rollers (Left & Right)
      (draw-y-cylinder d gx1 -12.0f0 16.0f0 gz 7.2f0 10 (* -2.2f0 angle)
                       *tex-metal* 195.0f0 208.0f0 224.0f0 :cap-front-p t :rim-p t)
      (draw-y-cylinder d gx2 -12.0f0 16.0f0 gz 7.2f0 10 (* -2.2f0 angle)
                       *tex-metal* 195.0f0 208.0f0 224.0f0 :cap-front-p t :rim-p t)

      ;; 7. Articulated 3-Head Bridge (Erase / Record / Play) + Rubber Pinch Roller
      ;; Machined sled carrier plate
      (draw-box d 0.0f0 2.0f0 (- head-z 6.0f0) 40.0f0 14.0f0 4.0f0 *tex-metal* 78.0f0 90.0f0 106.0f0 :rim-p t)
      ;; Erase head (left)
      (draw-box d -24.0f0 0.0f0 (+ head-z 2.0f0) 6.5f0 9.0f0 6.5f0 *tex-metal* 150.0f0 164.0f0 178.0f0 :rim-p t)
      ;; Record/Sync head (center, taller polished permalloy block)
      (draw-box d 0.0f0 -1.0f0 (+ head-z 3.5f0) 8.5f0 10.0f0 8.0f0 *tex-metal* 188.0f0 202.0f0 218.0f0 :rim-p t)
      ;; Dark center head gap slit
      (draw-box d 0.0f0 -11.4f0 (+ head-z 3.5f0) 1.2f0 0.6f0 5.5f0 *tex-plain* 16.0f0 20.0f0 26.0f0)
      ;; Play/Repro head (right)
      (draw-box d 22.0f0 0.0f0 (+ head-z 2.0f0) 6.5f0 9.0f0 6.5f0 *tex-metal* 150.0f0 164.0f0 178.0f0 :rim-p t)
      ;; Black neoprene Pinch Roller + bright steel capstan shaft (engages on right of bridge)
      (draw-y-cylinder d 37.0f0 -11.0f0 12.0f0 (+ head-z 2.0f0) 6.5f0 10 (* 2.5f0 angle)
                       *tex-plain* 42.0f0 48.0f0 56.0f0 :cap-front-p t)
      (draw-y-cylinder d 37.0f0 -13.0f0 -10.0f0 (+ head-z 2.0f0) 2.5f0 8 angle
                       *tex-metal* 210.0f0 220.0f0 232.0f0 :cap-front-p t)

      ;; 8. Additive Glowing Head Tally Lamp (Ruby Red on REC, Emerald Green on PLAY)
      (cond
        (recording-p
         (emit-glow-sprite d 0.0f0 -13.0f0 (+ head-z 13.5f0) 20.0f0 255.0f0 54.0f0 58.0f0)
         (emit-glow-sprite d 0.0f0 -14.0f0 (+ head-z 13.5f0) 8.0f0 255.0f0 190.0f0 195.0f0))
        (playing-p
         (emit-glow-sprite d 0.0f0 -13.0f0 (+ head-z 13.5f0) 18.0f0 46.0f0 235.0f0 140.0f0)
         (emit-glow-sprite d 0.0f0 -14.0f0 (+ head-z 13.5f0) 7.0f0 185.0f0 255.0f0 215.0f0))))

    ;; 9. Subtle smoked-acrylic glass reflection band along top edge
    (let ((rgba (deck3d-rgba d))
          (w (deck3d-w d)))
      (dotimes (py 11)
        (let ((boost (max 0 (- 18 (* py 2)))))
          (dotimes (px w)
            (let ((off (ash (+ (* py w) px) 2)))
              (setf (aref rgba off)       (min 255 (+ (aref rgba off) boost))
                    (aref rgba (+ off 1)) (min 255 (+ (aref rgba (+ off 1)) (+ boost 3)))
                    (aref rgba (+ off 2)) (min 255 (+ (aref rgba (+ off 2)) (+ boost 7)))))))))
    (deck3d-rgba d)))
