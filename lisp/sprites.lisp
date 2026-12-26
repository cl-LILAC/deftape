;;;; Procedural Anti-Aliased Hardware Sprite Atlas for DEFTAPE Portastudio 3240.
;;;; Pre-renders 2x supersampled straight-alpha RGBA8 studio-hardware sprites ONCE
;;;; at startup so steady-state ui-render allocates 0 bytes while looking razor-sharp
;;;; at 1x, 1.5x, and 2x HiDPI.

(defpackage #:deftape.sprites
  (:use #:cl)
  (:export #:sprite-atlas
           #:ensure-sprite-atlas
           #:knob-sprite
           #:reel-sprite
           #:fader-cap-sprite
           #:transport-glyph-sprite
           #:led-pip-sprite
           #:screw-sprite
           #:star-sprite
           #:+knob-tex-size+
           #:+knob-steps+
           #:+reel-tex-size+
           #:+reel-steps+
           #:+fader-cap-w+
           #:+fader-cap-h+
           #:+glyph-w+
           #:+glyph-h+
           #:+pip-size+
           #:+screw-size+))

(in-package #:deftape.sprites)

(defconstant +knob-tex-size+ 64)
(defconstant +knob-steps+ 41)
(defconstant +reel-tex-size+ 128)
(defconstant +reel-steps+ 36)
(defconstant +fader-cap-w+ 56)
(defconstant +fader-cap-h+ 44)
(defconstant +glyph-w+ 36)
(defconstant +glyph-h+ 24)
(defconstant +pip-size+ 16)
(defconstant +screw-size+ 16)

(defclass sprite-atlas ()
  ((trim-knobs       :initarg :trim-knobs       :initform nil :accessor sprite-atlas-trim-knobs)
   (pan-knobs        :initarg :pan-knobs        :initform nil :accessor sprite-atlas-pan-knobs)
   (reels-norm       :initarg :reels-norm       :initform nil :accessor sprite-atlas-reels-norm)
   (reels-rec        :initarg :reels-rec        :initform nil :accessor sprite-atlas-reels-rec)
   (fader-ch         :initarg :fader-ch         :initform nil :accessor sprite-atlas-fader-ch)
   (fader-master     :initarg :fader-master     :initform nil :accessor sprite-atlas-fader-master)
   (glyph-rtz-light  :initarg :glyph-rtz-light  :initform nil :accessor sprite-atlas-glyph-rtz-light)
   (glyph-rtz-dark   :initarg :glyph-rtz-dark   :initform nil :accessor sprite-atlas-glyph-rtz-dark)
   (glyph-rew-light  :initarg :glyph-rew-light  :initform nil :accessor sprite-atlas-glyph-rew-light)
   (glyph-rew-dark   :initarg :glyph-rew-dark   :initform nil :accessor sprite-atlas-glyph-rew-dark)
   (glyph-stop-light :initarg :glyph-stop-light :initform nil :accessor sprite-atlas-glyph-stop-light)
   (glyph-stop-dark  :initarg :glyph-stop-dark  :initform nil :accessor sprite-atlas-glyph-stop-dark)
   (glyph-play-light :initarg :glyph-play-light :initform nil :accessor sprite-atlas-glyph-play-light)
   (glyph-play-dark  :initarg :glyph-play-dark  :initform nil :accessor sprite-atlas-glyph-play-dark)
   (glyph-rec-light  :initarg :glyph-rec-light  :initform nil :accessor sprite-atlas-glyph-rec-light)
   (glyph-rec-dark   :initarg :glyph-rec-dark   :initform nil :accessor sprite-atlas-glyph-rec-dark)
   (glyph-rec-idle   :initarg :glyph-rec-idle   :initform nil :accessor sprite-atlas-glyph-rec-idle)
   (pip-off          :initarg :pip-off          :initform nil :accessor sprite-atlas-pip-off)
   (pip-red          :initarg :pip-red          :initform nil :accessor sprite-atlas-pip-red)
   (pip-green        :initarg :pip-green        :initform nil :accessor sprite-atlas-pip-green)
   (pip-amber        :initarg :pip-amber        :initform nil :accessor sprite-atlas-pip-amber)
   (pip-cyan         :initarg :pip-cyan         :initform nil :accessor sprite-atlas-pip-cyan)
   (screw            :initarg :screw            :initform nil :accessor sprite-atlas-screw)
   (star-dark        :initarg :star-dark        :initform nil :accessor sprite-atlas-star-dark)
   (star-amber       :initarg :star-amber       :initform nil :accessor sprite-atlas-star-amber))
  (:documentation "Pre-baked 2x supersampled RGBA8 hardware sprite atlas (CLOS for hot-reload safety)."))

(defun make-sprite-atlas (&rest args)
  "Construct a SPRITE-ATLAS instance."
  (apply #'make-instance 'sprite-atlas args))

(defvar *sprite-atlas* nil)

;;; ---------------------------------------------------------------------------
;;; Math & Compositing Helpers (startup-only, zero runtime cost)
;;; ---------------------------------------------------------------------------

(declaim (inline clampf smoothstep lerpf dist-to-seg put-rgba))

(defun clampf (v lo hi)
  (declare (type single-float v lo hi))
  (cond ((< v lo) lo) ((> v hi) hi) (t v)))

(defun lerpf (a b k)
  (declare (type single-float a b k))
  (+ a (* (- b a) k)))

(defun smoothstep (e0 e1 x)
  (declare (type single-float e0 e1 x))
  (let ((k (clampf (/ (- x e0) (max 1.0f-5 (- e1 e0))) 0.0f0 1.0f0)))
    (* k k (- 3.0f0 (* 2.0f0 k)))))

(defun dist-to-seg (px py ax ay bx by)
  "Euclidean distance from (PX, PY) to line segment (AX, AY)-(BX, BY)."
  (declare (type single-float px py ax ay bx by))
  (let* ((vx (- bx ax))
         (vy (- by ay))
         (wx (- px ax))
         (wy (- py ay))
         (len2 (+ (* vx vx) (* vy vy)))
         (u (if (< len2 1.0f-6)
                0.0f0
                (clampf (/ (+ (* wx vx) (* wy vy)) len2) 0.0f0 1.0f0)))
         (dx (- wx (* u vx)))
         (dy (- wy (* u vy))))
    (sqrt (+ (* dx dx) (* dy dy)))))

(defun put-rgba (buf idx r g b a)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum idx)
           (type single-float r g b a))
  (setf (aref buf idx)       (round (* 255.0f0 (clampf r 0.0f0 1.0f0)))
        (aref buf (+ idx 1)) (round (* 255.0f0 (clampf g 0.0f0 1.0f0)))
        (aref buf (+ idx 2)) (round (* 255.0f0 (clampf b 0.0f0 1.0f0)))
        (aref buf (+ idx 3)) (round (* 255.0f0 (clampf a 0.0f0 1.0f0)))))

(defun blend-over (dr dg db da sr sg sb sa)
  "Porter-Duff source-over in straight-alpha float [0..1]."
  (declare (type single-float dr dg db da sr sg sb sa))
  (let* ((inv (- 1.0f0 sa))
         (oa (+ sa (* da inv))))
    (if (< oa 1.0f-5)
        (values 0.0f0 0.0f0 0.0f0 0.0f0)
        (values (/ (+ (* sr sa) (* dr da inv)) oa)
                (/ (+ (* sg sa) (* dg da inv)) oa)
                (/ (+ (* sb sa) (* db da inv)) oa)
                oa))))

;;; ---------------------------------------------------------------------------
;;; 1. Supersampled Studio Rotary Knob (Tascam 424 Knurled Skirt + Colored Cap)
;;; ---------------------------------------------------------------------------

(defun bake-knob-frame (val cap-r cap-g cap-b ptr-r ptr-g ptr-b)
  "Render a 64x64 anti-aliased rotary potentiometer with etched dial ticks,
fluted rubber skirt, directional bevel lighting, and tapered pointer groove."
  (let* ((sz +knob-tex-size+)
         (buf (make-array (* 4 sz sz) :element-type '(unsigned-byte 8) :initial-element 0))
         (cx (* 0.5f0 (float sz 1.0f0)))
         (cy (* 0.5f0 (float sz 1.0f0)))
         ;; -135 deg to +135 deg relative to 12 o'clock (-pi/2)
         (ang (+ -1.5707964f0 (* (- val 0.5f0) 4.712389f0)))
         (ca (cos ang))
         (sa (sin ang))
         (r-skirt 21.5f0)
         (r-cap 15.2f0)
         (r-tick-in 25.0f0)
         (r-tick-out 29.2f0))
    (dotimes (py sz)
      (dotimes (px sz)
        (let ((ar 0.0f0) (ag 0.0f0) (ab 0.0f0) (aa 0.0f0))
          ;; 2x2 subpixel supersampling
          (dotimes (sy 2)
            (dotimes (sx 2)
              (let* ((x (+ (float px 1.0f0) (if (= sx 0) 0.25f0 0.75f0)))
                     (y (+ (float py 1.0f0) (if (= sy 0) 0.25f0 0.75f0)))
                     (dx (- x cx))
                     (dy (- y cy))
                     (dist (sqrt (+ (* dx dx) (* dy dy))))
                     (r 0.0f0) (g 0.0f0) (b 0.0f0) (a 0.0f0))
                ;; Soft cast drop shadow beneath knob (shifted slightly down-right)
                (let* ((sdx (- dx 1.2f0))
                       (sdy (- dy 3.0f0))
                       (sdist (sqrt (+ (* sdx sdx) (* sdy sdy))))
                       (sh (if (< sdist (+ r-skirt 5.5f0))
                               (* 0.62f0 (- 1.0f0 (smoothstep (- r-skirt 1.0f0) (+ r-skirt 5.5f0) sdist)))
                               0.0f0)))
                  (when (> sh 0.001f0)
                    (setf r 0.02f0 g 0.03f0 b 0.04f0 a sh)))

                ;; Etched dial ticks (11 marks from -135 to +135 deg)
                (when (and (>= dist (- r-tick-in 1.5f0)) (<= dist (+ r-tick-out 1.5f0)))
                  (let* ((theta (atan dy dx))
                         ;; Shift so 12 o'clock (-pi/2) is 0
                         (rel (+ theta 1.5707964f0))
                         (rel (cond ((> rel 3.1415927f0) (- rel 6.2831855f0))
                                    ((< rel -3.1415927f0) (+ rel 6.2831855f0))
                                    (t rel))))
                    (when (<= (abs rel) 2.48f0)
                      (let* ((step-ang 0.4712389f0) ; 27 deg -> 11 ticks across 270 deg
                             (k (round rel step-ang))
                             (tick-ang (* (float k 1.0f0) step-ang))
                             (ta (- tick-ang 1.5707964f0))
                             (is-center (= k 0))
                             (is-end (= (abs k) 5))
                             (t0 (if (or is-center is-end) (- r-tick-in 0.8f0) r-tick-in))
                             (t1 (if is-center (+ r-tick-out 1.2f0) r-tick-out))
                             (dseg (dist-to-seg dx dy (* (cos ta) t0) (* (sin ta) t0)
                                                (* (cos ta) t1) (* (sin ta) t1)))
                             (w (if is-center 1.35f0 0.95f0))
                             (cov (- 1.0f0 (smoothstep (- w 0.45f0) (+ w 0.45f0) dseg))))
                        (when (> cov 0.01f0)
                          (multiple-value-setq (r g b a)
                            (blend-over r g b a
                                        (if is-center 0.36f0 0.54f0)
                                        (if is-center 0.92f0 0.62f0)
                                        (if is-center 0.80f0 0.72f0)
                                        (* cov (if is-center 0.92f0 0.62f0)))))))))

                ;; Knurled rubberized outer skirt
                (when (<= dist (+ r-skirt 1.0f0))
                  (let* ((theta (atan dy dx))
                         (flute (* 0.55f0 (cos (* 16.0f0 (+ theta (- ang))))))
                         (eff-r (+ r-skirt (* 0.45f0 flute)))
                         (cov (- 1.0f0 (smoothstep (- eff-r 0.6f0) (+ eff-r 0.6f0) dist))))
                    (when (> cov 0.005f0)
                      (let* ((nx (/ dx (max 1.0f0 dist)))
                             (ny (/ dy (max 1.0f0 dist)))
                             ;; Top-left studio key light
                             (lit (+ 0.14f0 (* -0.07f0 ny) (* -0.04f0 nx) (* 0.032f0 flute)))
                             (rim (smoothstep (- eff-r 2.6f0) (- eff-r 0.4f0) dist))
                             (rim-hi (* rim (max 0.0f0 (+ (* -0.6f0 ny) (* -0.4f0 nx))) 0.18f0))
                             (sr (+ lit rim-hi))
                             (sg (+ (* lit 1.05f0) rim-hi))
                             (sb (+ (* lit 1.16f0) (* rim-hi 1.1f0))))
                        (multiple-value-setq (r g b a)
                          (blend-over r g b a sr sg sb cov))))))

                ;; Recessed collar groove around cap
                (when (and (>= dist (- r-cap 0.8f0)) (<= dist (+ r-cap 1.9f0)))
                  (let ((cov (* (- 1.0f0 (smoothstep (+ r-cap 0.8f0) (+ r-cap 1.8f0) dist))
                                (smoothstep (- r-cap 0.6f0) (+ r-cap 0.3f0) dist))))
                    (when (> cov 0.01f0)
                      (multiple-value-setq (r g b a)
                        (blend-over r g b a 0.03f0 0.04f0 0.06f0 (* 0.85f0 cov))))))

                ;; Colored chamfered top cap with top-lit sheen & specular bevel ring
                (when (<= dist (+ r-cap 0.8f0))
                  (let ((cov (- 1.0f0 (smoothstep (- r-cap 0.6f0) (+ r-cap 0.6f0) dist))))
                    (when (> cov 0.005f0)
                      (let* ((ny (/ dy r-cap))
                             (nx (/ dx r-cap))
                             (shade (+ 1.0f0 (* -0.18f0 ny) (* -0.08f0 nx)))
                             ;; Crisp bevel highlight near rim of cap
                             (bevel-zone (* (smoothstep (- r-cap 2.4f0) (- r-cap 0.8f0) dist)
                                            (- 1.0f0 (smoothstep (- r-cap 0.8f0) (+ r-cap 0.2f0) dist))))
                             (bev-lit (* bevel-zone (+ (* -0.22f0 ny) (* -0.12f0 nx))))
                             (cr (+ (* cap-r shade) bev-lit))
                             (cg (+ (* cap-g shade) bev-lit))
                             (cb (+ (* cap-b shade) bev-lit)))
                        ;; Tapered pointer notch from near center to cap edge
                        (let* ((p0x (* ca 3.2f0))
                               (p0y (* sa 3.2f0))
                               (p1x (* ca (- r-cap 1.1f0)))
                               (p1y (* sa (- r-cap 1.1f0)))
                               (pd (dist-to-seg dx dy p0x p0y p1x p1y))
                               (pcov (- 1.0f0 (smoothstep 1.25f0 2.05f0 pd))))
                          (when (> pcov 0.005f0)
                            (setf cr (lerpf cr ptr-r pcov)
                                  cg (lerpf cg ptr-g pcov)
                                  cb (lerpf cb ptr-b pcov))))
                        (multiple-value-setq (r g b a)
                          (blend-over r g b a cr cg cb cov))))))

                (incf ar (* r a))
                (incf ag (* g a))
                (incf ab (* b a))
                (incf aa a))))
          (let ((idx (* 4 (+ (* py sz) px))))
            (if (> aa 1.0f-5)
                (put-rgba buf idx (/ ar aa) (/ ag aa) (/ ab aa) (* 0.25f0 aa))
                (put-rgba buf idx 0.0f0 0.0f0 0.0f0 0.0f0))))))
    buf))

;;; ---------------------------------------------------------------------------
;;; 2. Supersampled Brushed-Aluminum NAB Tape Reel (36 rotation frames)
;;; ---------------------------------------------------------------------------

(defun bake-reel-frame (angle rec-p)
  "Render a 128x128 anti-aliased brushed-metal NAB tape reel with 3 kidney
cutout windows, wound ferric-oxide tape pancake, and machined 3-prong hub."
  (let* ((sz +reel-tex-size+)
         (buf (make-array (* 4 sz sz) :element-type '(unsigned-byte 8) :initial-element 0))
         (cx (* 0.5f0 (float sz 1.0f0)))
         (cy (* 0.5f0 (float sz 1.0f0)))
         (r-outer 56.0f0)
         (r-tape-outer 49.0f0)
         (r-tape-inner 21.0f0)
         (r-hub 16.5f0)
         (r-spindle 6.8f0))
    (dotimes (py sz)
      (dotimes (px sz)
        (let ((ar 0.0f0) (ag 0.0f0) (ab 0.0f0) (aa 0.0f0))
          (dotimes (sy 2)
            (dotimes (sx 2)
              (let* ((x (+ (float px 1.0f0) (if (= sx 0) 0.25f0 0.75f0)))
                     (y (+ (float py 1.0f0) (if (= sy 0) 0.25f0 0.75f0)))
                     (dx (- x cx))
                     (dy (- y cy))
                     (dist (sqrt (+ (* dx dx) (* dy dy))))
                     (r 0.0f0) (g 0.0f0) (b 0.0f0) (a 0.0f0))
                ;; Soft drop shadow under reel
                (let* ((sdx (- dx 1.5f0))
                       (sdy (- dy 3.5f0))
                       (sd (sqrt (+ (* sdx sdx) (* sdy sdy))))
                       (sh (if (< sd (+ r-outer 6.0f0))
                               (* 0.65f0 (- 1.0f0 (smoothstep (- r-outer 2.0f0) (+ r-outer 6.0f0) sd)))
                               0.0f0)))
                  (when (> sh 0.001f0)
                    (setf r 0.01f0 g 0.02f0 b 0.03f0 a sh)))

                ;; Reel interior + flange
                (when (<= dist (+ r-outer 1.2f0))
                  (let ((outer-cov (- 1.0f0 (smoothstep (- r-outer 0.7f0) (+ r-outer 0.7f0) dist))))
                    (when (> outer-cov 0.005f0)
                      (let* ((theta (atan dy dx))
                             ;; Rotated angle in [0, 2pi)
                             (rot (mod (- theta angle) 6.2831855f0))
                             ;; Fold into 3 sectors of 120 deg (2.0944 rad)
                             (sec (mod rot 2.0943951f0))
                             (sec-dist (abs (- sec 1.0471976f0)))
                             ;; Trapezoid/kidney cutout window inside aluminum flange:
                             ;; r in [22.5, 48.5], angular half-width widens slightly outward
                             (ang-half (lerpf 0.34f0 0.44f0 (clampf (/ (- dist 22.0f0) 27.0f0) 0.0f0 1.0f0)))
                             (in-rad-win (* (smoothstep 22.2f0 23.4f0 dist)
                                            (- 1.0f0 (smoothstep 47.4f0 48.6f0 dist))))
                             (in-ang-win (- 1.0f0 (smoothstep (- ang-half 0.035f0) (+ ang-half 0.035f0) sec-dist)))
                             (window-mask (* in-rad-win in-ang-win))
                             ;; Ferric-oxide magnetic tape pancake visible through cutouts
                             (tape-groove (* 0.035f0 (sin (* dist 1.7f0))))
                             (tape-lit (+ 1.0f0 (* -0.14f0 (/ dy r-outer))))
                             (tr (* (+ 0.25f0 tape-groove) tape-lit))
                             (tg (* (+ 0.16f0 (* 0.8f0 tape-groove)) tape-lit))
                             (tb (* (+ 0.11f0 (* 0.6f0 tape-groove)) tape-lit))
                             ;; Outside tape radius inside window -> dark smoked deck well
                             (tape-cov (* (smoothstep (- r-tape-inner 0.5f0) (+ r-tape-inner 0.5f0) dist)
                                          (- 1.0f0 (smoothstep (- r-tape-outer 0.8f0) (+ r-tape-outer 0.8f0) dist))))
                             (wr (lerpf 0.06f0 tr tape-cov))
                             (wg (lerpf 0.08f0 tg tape-cov))
                             (wb (lerpf 0.10f0 tb tape-cov))
                             ;; Brushed anodized aluminum flange with anisotropic radial sheen
                             (aniso (* 0.075f0 (cos (* 2.0f0 (+ theta 0.6f0)))))
                             (ring-brush (* 0.018f0 (sin (* dist 2.4f0))))
                             (top-lit (* -0.09f0 (/ dy r-outer)))
                             (rim-hi (if (> dist (- r-outer 2.6f0))
                                         (* 0.16f0 (- 1.0f0 (smoothstep (- r-outer 1.2f0) r-outer dist)))
                                         0.0f0))
                             (fr (+ 0.50f0 aniso ring-brush top-lit rim-hi))
                             (fg (+ 0.55f0 aniso ring-brush top-lit rim-hi))
                             (fb (+ 0.61f0 aniso ring-brush top-lit (* 1.08f0 rim-hi)))
                             ;; Subtle dark bevel around cutout edges
                             (edge-shadow (* 0.35f0 (* 4.0f0 window-mask (- 1.0f0 window-mask))))
                             (mr (- (lerpf fr wr window-mask) edge-shadow))
                             (mg (- (lerpf fg wg window-mask) edge-shadow))
                             (mb (- (lerpf fb wb window-mask) edge-shadow)))
                        (multiple-value-setq (r g b a)
                          (blend-over r g b a mr mg mb outer-cov))))))

                ;; Machined central NAB hub & 3-prong clamp
                (when (<= dist (+ r-hub 1.2f0))
                  (let ((hcov (- 1.0f0 (smoothstep (- r-hub 0.7f0) (+ r-hub 0.7f0) dist))))
                    (when (> hcov 0.005f0)
                      (let* ((lit (+ 1.0f0 (* -0.22f0 (/ dy r-hub)) (* -0.10f0 (/ dx r-hub))))
                             (hr (* (if rec-p 0.86f0 0.74f0) lit))
                             (hg (* (if rec-p 0.24f0 0.79f0) lit))
                             (hb (* (if rec-p 0.26f0 0.85f0) lit))
                             ;; Subtle outer ring groove
                             (ring (smoothstep (- r-hub 2.2f0) (- r-hub 0.8f0) dist)))
                        (setf hr (* hr (- 1.0f0 (* 0.28f0 ring)))
                              hg (* hg (- 1.0f0 (* 0.28f0 ring)))
                              hb (* hb (- 1.0f0 (* 0.28f0 ring))))
                        (multiple-value-setq (r g b a)
                          (blend-over r g b a hr hg hb hcov))))))

                ;; Center capstan spindle hole + 3 NAB keyway notches
                (when (<= dist (+ r-spindle 3.2f0))
                  (let* ((theta (atan dy dx))
                         (rot (mod (- theta angle) 2.0943951f0))
                         (notch-d (abs (- rot 1.0471976f0)))
                         (in-notch (and (< dist (+ r-spindle 2.8f0)) (< notch-d 0.16f0)))
                         (scov (if in-notch
                                   1.0f0
                                   (- 1.0f0 (smoothstep (- r-spindle 0.6f0) (+ r-spindle 0.6f0) dist)))))
                    (when (> scov 0.01f0)
                      (multiple-value-setq (r g b a)
                        (blend-over r g b a 0.05f0 0.07f0 0.09f0 scov)))))

                ;; Inner steel capstan pin
                (when (<= dist 3.4f0)
                  (let ((pcov (- 1.0f0 (smoothstep 2.2f0 3.2f0 dist))))
                    (when (> pcov 0.01f0)
                      (let ((pl (+ 0.55f0 (* -0.22f0 (/ dy 3.2f0)))))
                        (multiple-value-setq (r g b a)
                          (blend-over r g b a pl (* 1.03f0 pl) (* 1.08f0 pl) pcov))))))

                (incf ar (* r a))
                (incf ag (* g a))
                (incf ab (* b a))
                (incf aa a))))
          (let ((idx (* 4 (+ (* py sz) px))))
            (if (> aa 1.0f-5)
                (put-rgba buf idx (/ ar aa) (/ ag aa) (/ ab aa) (* 0.25f0 aa))
                (put-rgba buf idx 0.0f0 0.0f0 0.0f0 0.0f0))))))
    buf))

;;; ---------------------------------------------------------------------------
;;; 3. Sculpted Concave Studio Fader Cap (56x44 RGBA, with soft drop shadow)
;;; ---------------------------------------------------------------------------

(defun bake-fader-cap (master-p)
  "Render a concave brushed-aluminum (or crimson Master) studio fader cap
with realistic concave thumb-scoop lighting, datum hairline, and soft shadow."
  (let* ((w +fader-cap-w+)
         (h +fader-cap-h+)
         (buf (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 0))
         ;; Cap body sits in [4..w-5] x [2..h-11], leaving bottom margin for soft shadow
         (x0 4.0f0) (x1 (- (float w 1.0f0) 4.0f0))
         (y0 2.0f0) (y1 (- (float h 1.0f0) 10.0f0))
         (ym (* 0.5f0 (+ y0 y1)))
         (hh (* 0.5f0 (- y1 y0)))
         (br (if master-p 0.78f0 0.66f0))
         (bg (if master-p 0.19f0 0.72f0))
         (bb (if master-p 0.21f0 0.79f0)))
    (dotimes (py h)
      (dotimes (px w)
        (let* ((x (+ (float px 1.0f0) 0.5f0))
               (y (+ (float py 1.0f0) 0.5f0))
               (r 0.0f0) (g 0.0f0) (b 0.0f0) (a 0.0f0))
          ;; Soft drop shadow below & slightly right of cap
          (let* ((sdx (max 0.0f0 (- x0 (- x 1.0f0)) (- (- x 1.0f0) x1)))
                 (sdy (max 0.0f0 (- y0 (- y 5.5f0)) (- (- y 5.5f0) y1)))
                 (sd (sqrt (+ (* sdx sdx) (* sdy sdy))))
                 (sh (* 0.68f0 (- 1.0f0 (smoothstep 0.0f0 5.5f0 sd)))))
            (when (> sh 0.005f0)
              (setf r 0.01f0 g 0.02f0 b 0.03f0 a sh)))

          ;; Rounded-rectangle SDF for sculpted cap body
          (let* ((rad 3.2f0)
                 (bx (- (* 0.5f0 (- x1 x0)) rad))
                 (by (- (* 0.5f0 (- y1 y0)) rad))
                 (cx (* 0.5f0 (+ x0 x1)))
                 (qx (- (abs (- x cx)) bx))
                 (qy (- (abs (- y ym)) by))
                 (outd (sqrt (+ (* (max qx 0.0f0) (max qx 0.0f0))
                                (* (max qy 0.0f0) (max qy 0.0f0)))))
                 (sdf (+ outd (min (max qx qy) 0.0f0) (- rad)))
                 (cov (- 1.0f0 (smoothstep -0.6f0 0.6f0 sdf))))
            (when (> cov 0.005f0)
              (let* ((ny (/ (- y ym) hh)) ; -1 at top, 0 at center valley, +1 at bottom
                     ;; Concave finger-scoop shading: bright upper lip, shaded upper slope,
                     ;; deep valley at center, bright lower catch-light, dark bottom chamfer
                     (scoop (cond
                              ((< ny -0.78f0) (lerpf 1.38f0 1.24f0 (/ (+ ny 1.0f0) 0.22f0)))
                              ((< ny 0.0f0)   (lerpf 1.18f0 0.68f0 (/ (+ ny 0.78f0) 0.78f0)))
                              ((< ny 0.76f0)  (lerpf 0.74f0 1.24f0 (/ ny 0.76f0)))
                              (t              (lerpf 1.10f0 0.48f0 (/ (- ny 0.76f0) 0.24f0)))))
                     ;; Subtle side bevel darkening
                     (side (smoothstep (- (* 0.5f0 (- x1 x0)) 4.5f0) (* 0.5f0 (- x1 x0)) (abs (- x cx))))
                     (shade (* scoop (- 1.0f0 (* 0.24f0 side))))
                     ;; Horizontal brushed metal micro-texture
                     (brush (* 0.022f0 (sin (* y 3.1f0))))
                     (cr (+ (* br shade) brush))
                     (cg (+ (* bg shade) brush))
                     (cb (+ (* bb shade) brush)))
                ;; Subtle dark outer hairline border
                (let ((border (smoothstep -1.8f0 -0.4f0 sdf)))
                  (setf cr (* cr (- 1.0f0 (* 0.48f0 border)))
                        cg (* cg (- 1.0f0 (* 0.48f0 border)))
                        cb (* cb (- 1.0f0 (* 0.48f0 border)))))
                ;; Crisp center datum pointer groove
                (let* ((dy-mid (abs (- y ym)))
                       (in-x (- 1.0f0 (smoothstep (- (* 0.5f0 (- x1 x0)) 4.5f0)
                                                  (- (* 0.5f0 (- x1 x0)) 3.0f0)
                                                  (abs (- x cx)))))
                       (line-cov (* in-x (- 1.0f0 (smoothstep 0.9f0 1.6f0 dy-mid)))))
                  (when (> line-cov 0.005f0)
                    (setf cr (lerpf cr (if master-p 0.98f0 0.07f0) line-cov)
                          cg (lerpf cg (if master-p 0.99f0 0.09f0) line-cov)
                          cb (lerpf cb (if master-p 1.00f0 0.12f0) line-cov))))
                (multiple-value-setq (r g b a)
                  (blend-over r g b a cr cg cb cov)))))
          (put-rgba buf (* 4 (+ (* py w) px)) r g b a))))
    buf))

;;; ---------------------------------------------------------------------------
;;; 4. Anti-Aliased Transport Glyphs, Star Icon, LED Jewels & Faceplate Screws
;;; ---------------------------------------------------------------------------

(defun point-in-tri-dist (px py ax ay bx by cx cy)
  "Signed distance to triangle ABC (negative inside, positive outside)."
  (declare (type single-float px py ax ay bx by cx cy))
  (let* ((d1 (dist-to-seg px py ax ay bx by))
         (d2 (dist-to-seg px py bx by cx cy))
         (d3 (dist-to-seg px py cx cy ax ay))
         (d (min d1 d2 d3))
         (s1 (- (* (- px bx) (- ay by)) (* (- ax bx) (- py by))))
         (s2 (- (* (- px cx) (- by cy)) (* (- bx cx) (- py cy))))
         (s3 (- (* (- px ax) (- cy ay)) (* (- cx ax) (- py ay))))
         (neg (or (< s1 0.0f0) (< s2 0.0f0) (< s3 0.0f0)))
         (pos (or (> s1 0.0f0) (> s2 0.0f0) (> s3 0.0f0))))
    (if (not (and neg pos)) (- d) d)))

(defun box-sdf (px py cx cy hx hy rad)
  (declare (type single-float px py cx cy hx hy rad))
  (let* ((qx (- (abs (- px cx)) (- hx rad)))
         (qy (- (abs (- py cy)) (- hy rad)))
         (outd (sqrt (+ (* (max qx 0.0f0) (max qx 0.0f0))
                        (* (max qy 0.0f0) (max qy 0.0f0))))))
    (+ outd (min (max qx qy) 0.0f0) (- rad))))

(defun bake-transport-glyph (kind rr gg bb)
  "Render a crisp 36x24 anti-aliased transport icon (:rtz :rew :stop :play :rec)."
  (let* ((w +glyph-w+)
         (h +glyph-h+)
         (buf (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (py h)
      (dotimes (px w)
        (let ((cov-sum 0.0f0))
          (dotimes (sy 2)
            (dotimes (sx 2)
              (let* ((x (+ (float px 1.0f0) (if (= sx 0) 0.25f0 0.75f0)))
                     (y (+ (float py 1.0f0) (if (= sy 0) 0.25f0 0.75f0)))
                     (sdf (ecase kind
                            (:stop (box-sdf x y 18.0f0 12.0f0 6.5f0 6.5f0 1.4f0))
                            (:play (point-in-tri-dist x y 12.5f0 5.0f0 12.5f0 19.0f0 25.5f0 12.0f0))
                            (:rec  (- (sqrt (+ (* (- x 18.0f0) (- x 18.0f0))
                                               (* (- y 12.0f0) (- y 12.0f0)))) 6.8f0))
                            (:rew  (min (point-in-tri-dist x y 18.0f0 5.5f0 18.0f0 18.5f0 8.5f0 12.0f0)
                                        (point-in-tri-dist x y 27.5f0 5.5f0 27.5f0 18.5f0 18.0f0 12.0f0)))
                            (:rtz  (min (box-sdf x y 9.2f0 12.0f0 1.6f0 6.5f0 0.6f0)
                                        (point-in-tri-dist x y 19.2f0 5.5f0 19.2f0 18.5f0 11.2f0 12.0f0)
                                        (point-in-tri-dist x y 27.5f0 5.5f0 27.5f0 18.5f0 19.5f0 12.0f0))))))
                (incf cov-sum (- 1.0f0 (smoothstep -0.65f0 0.65f0 sdf))))))
          (let ((a (* 0.25f0 cov-sum)))
            (put-rgba buf (* 4 (+ (* py w) px)) rr gg bb a)))))
    buf))

(defun bake-led-pip (cr cg cb lit-p)
  "Render a 16x16 anti-aliased dome LED jewel with dark bezel and specular glint."
  (let* ((sz +pip-size+)
         (buf (make-array (* 4 sz sz) :element-type '(unsigned-byte 8) :initial-element 0))
         (c (* 0.5f0 (float sz 1.0f0))))
    (dotimes (py sz)
      (dotimes (px sz)
        (let* ((x (+ (float px 1.0f0) 0.5f0))
               (y (+ (float py 1.0f0) 0.5f0))
               (dx (- x c))
               (dy (- y c))
               (dist (sqrt (+ (* dx dx) (* dy dy))))
               (r 0.0f0) (g 0.0f0) (b 0.0f0) (a 0.0f0))
          ;; Subtle outer bloom when lit
          (when (and lit-p (< dist 7.8f0))
            (let ((glow (* 0.38f0 (- 1.0f0 (smoothstep 4.2f0 7.8f0 dist)))))
              (setf r cr g cg b cb a glow)))
          ;; Dark metallic LED bezel ring
          (when (< dist 6.2f0)
            (let ((bcov (- 1.0f0 (smoothstep 5.0f0 6.0f0 dist))))
              (multiple-value-setq (r g b a)
                (blend-over r g b a 0.07f0 0.09f0 0.12f0 bcov))))
          ;; Inner glowing glass dome
          (when (< dist 4.9f0)
            (let* ((dcov (- 1.0f0 (smoothstep 3.8f0 4.7f0 dist)))
                   (radial (clampf (- 1.0f0 (/ dist 4.6f0)) 0.0f0 1.0f0))
                   (k (if lit-p (+ 0.55f0 (* 0.65f0 radial)) (+ 0.22f0 (* 0.18f0 radial))))
                   ;; Top-left specular catchlight
                   (sdx (+ dx 1.4f0))
                   (sdy (+ dy 1.4f0))
                   (spec (* (if lit-p 0.85f0 0.25f0)
                            (- 1.0f0 (smoothstep 0.4f0 2.0f0 (sqrt (+ (* sdx sdx) (* sdy sdy)))))))
                   (lr (+ (* cr k) spec))
                   (lg (+ (* cg k) spec))
                   (lb (+ (* cb k) spec)))
              (multiple-value-setq (r g b a)
                (blend-over r g b a lr lg lb dcov))))
          (put-rgba buf (* 4 (+ (* py sz) px)) r g b a))))
    buf))

(defun bake-screw ()
  "Render a subtle 16x16 recessed gunmetal slotted chassis screw."
  (let* ((sz +screw-size+)
         (buf (make-array (* 4 sz sz) :element-type '(unsigned-byte 8) :initial-element 0))
         (c (* 0.5f0 (float sz 1.0f0))))
    (dotimes (py sz)
      (dotimes (px sz)
        (let* ((x (+ (float px 1.0f0) 0.5f0))
               (y (+ (float py 1.0f0) 0.5f0))
               (dx (- x c))
               (dy (- y c))
               (dist (sqrt (+ (* dx dx) (* dy dy))))
               (r 0.0f0) (g 0.0f0) (b 0.0f0) (a 0.0f0))
          ;; Recessed socket shadow
          (when (< dist 6.8f0)
            (let ((sc (- 1.0f0 (smoothstep 5.4f0 6.6f0 dist))))
              (setf r 0.04f0 g 0.05f0 b 0.07f0 a (* 0.85f0 sc))))
          ;; Screw head
          (when (< dist 5.5f0)
            (let* ((hc (- 1.0f0 (smoothstep 4.4f0 5.3f0 dist)))
                   (lit (+ 0.24f0 (* -0.09f0 (/ dy 5.0f0)) (* -0.06f0 (/ dx 5.0f0)))))
              (multiple-value-setq (r g b a)
                (blend-over r g b a lit (* 1.05f0 lit) (* 1.14f0 lit) hc))))
          ;; Diagonal screw slot (-35 deg)
          (when (< dist 4.2f0)
            (let* ((dslot (dist-to-seg dx dy -3.0f0 -2.1f0 3.0f0 2.1f0))
                   (sl (- 1.0f0 (smoothstep 0.55f0 1.25f0 dslot))))
              (when (> sl 0.01f0)
                (multiple-value-setq (r g b a)
                  (blend-over r g b a 0.04f0 0.05f0 0.07f0 sl)))))
          (put-rgba buf (* 4 (+ (* py sz) px)) r g b a))))
    buf))

(defun bake-star (rr gg bb)
  "Render a crisp 16x16 anti-aliased 5-point star glyph."
  (let* ((sz +pip-size+)
         (buf (make-array (* 4 sz sz) :element-type '(unsigned-byte 8) :initial-element 0))
         (c (* 0.5f0 (float sz 1.0f0)))
         (r-out 6.6f0)
         (r-in 2.8f0))
    (dotimes (py sz)
      (dotimes (px sz)
        (let ((cov-sum 0.0f0))
          (dotimes (sy 2)
            (dotimes (sx 2)
              (let* ((dx (- (+ (float px 1.0f0) (if (= sx 0) 0.25f0 0.75f0)) c))
                     (dy (- (+ (float py 1.0f0) (if (= sy 0) 0.25f0 0.75f0)) c))
                     (dist (sqrt (+ (* dx dx) (* dy dy))))
                     ;; 5-fold symmetry starting at 12 o'clock (-pi/2)
                     (ang (mod (+ (atan dy dx) 1.5707964f0 6.2831855f0) 1.2566371f0))
                     (half (abs (- ang 0.62831855f0)))
                     ;; Straight line between outer vertex (half=0.6283, r-out) and inner vertex (half=0, r-in)
                     (u (/ half 0.62831855f0))
                     (edge-r (lerpf r-in r-out u)))
                (incf cov-sum (- 1.0f0 (smoothstep (- edge-r 0.6f0) (+ edge-r 0.6f0) dist))))))
          (put-rgba buf (* 4 (+ (* py sz) px)) rr gg bb (* 0.25f0 cov-sum)))))
    buf))

;;; ---------------------------------------------------------------------------
;;; Atlas Initialization & Zero-Alloc Accessors
;;; ---------------------------------------------------------------------------

(defun ensure-sprite-atlas ()
  "Return the cached SPRITE-ATLAS, baking all procedural hardware sprites once."
  (or *sprite-atlas*
      (let ((trim (make-array +knob-steps+))
            (pan  (make-array +knob-steps+))
            (rn   (make-array +reel-steps+))
            (rr   (make-array +reel-steps+)))
        (dotimes (i +knob-steps+)
          (let ((v (/ (float i 1.0f0) (float (1- +knob-steps+) 1.0f0))))
            ;; Tascam 424 crimson-red TRIM cap + ivory pointer
            (setf (svref trim i) (bake-knob-frame v 0.84f0 0.22f0 0.23f0 0.97f0 0.98f0 0.99f0))
            ;; Alabaster-white PAN/BAL cap + charcoal pointer
            (setf (svref pan i)  (bake-knob-frame v 0.90f0 0.93f0 0.96f0 0.08f0 0.11f0 0.15f0))))
        (dotimes (i +reel-steps+)
          (let ((ang (* (/ (float i 1.0f0) (float +reel-steps+ 1.0f0)) 6.2831855f0)))
            (setf (svref rn i) (bake-reel-frame ang nil)
                  (svref rr i) (bake-reel-frame ang t))))
        (setf *sprite-atlas*
              (make-sprite-atlas
               :trim-knobs trim
               :pan-knobs pan
               :reels-norm rn
               :reels-rec rr
               :fader-ch (bake-fader-cap nil)
               :fader-master (bake-fader-cap t)
               :glyph-rtz-light  (bake-transport-glyph :rtz  0.88f0 0.92f0 0.96f0)
               :glyph-rtz-dark   (bake-transport-glyph :rtz  0.08f0 0.10f0 0.13f0)
               :glyph-rew-light  (bake-transport-glyph :rew  0.88f0 0.92f0 0.96f0)
               :glyph-rew-dark   (bake-transport-glyph :rew  0.08f0 0.10f0 0.13f0)
               :glyph-stop-light (bake-transport-glyph :stop 0.88f0 0.92f0 0.96f0)
               :glyph-stop-dark  (bake-transport-glyph :stop 0.08f0 0.10f0 0.13f0)
               :glyph-play-light (bake-transport-glyph :play 0.88f0 0.92f0 0.96f0)
               :glyph-play-dark  (bake-transport-glyph :play 0.06f0 0.10f0 0.08f0)
               :glyph-rec-light  (bake-transport-glyph :rec  0.99f0 0.97f0 0.97f0)
               :glyph-rec-dark   (bake-transport-glyph :rec  0.08f0 0.10f0 0.13f0)
               :glyph-rec-idle   (bake-transport-glyph :rec  0.92f0 0.29f0 0.29f0)
               :pip-off   (bake-led-pip 0.24f0 0.29f0 0.35f0 nil)
               :pip-red   (bake-led-pip 0.95f0 0.24f0 0.25f0 t)
               :pip-green (bake-led-pip 0.24f0 0.88f0 0.52f0 t)
               :pip-amber (bake-led-pip 0.96f0 0.67f0 0.26f0 t)
               :pip-cyan  (bake-led-pip 0.30f0 0.95f0 0.78f0 t)
               :screw     (bake-screw)
               :star-dark  (bake-star 0.08f0 0.10f0 0.13f0)
               :star-amber (bake-star 0.96f0 0.68f0 0.26f0))))))

(defun knob-sprite (atlas kind val)
  "Zero-alloc lookup of pre-baked knob sprite for KIND (:trim or :pan) and VAL in [0..1]."
  (declare (type sprite-atlas atlas) (type single-float val))
  (let* ((clamped (clampf val 0.0f0 1.0f0))
         (idx (min (1- +knob-steps+) (max 0 (round (* clamped (float (1- +knob-steps+) 1.0f0)))))))
    (svref (if (eq kind :trim) (sprite-atlas-trim-knobs atlas) (sprite-atlas-pan-knobs atlas)) idx)))

(defun reel-sprite (atlas angle rec-p)
  "Zero-alloc lookup of pre-baked NAB tape reel sprite for ANGLE (radians)."
  (declare (type sprite-atlas atlas) (type single-float angle))
  (let* ((norm (mod angle 6.2831855f0))
         (idx (mod (round (* (/ norm 6.2831855f0) (float +reel-steps+ 1.0f0))) +reel-steps+)))
    (svref (if rec-p (sprite-atlas-reels-rec atlas) (sprite-atlas-reels-norm atlas)) idx)))

(defun fader-cap-sprite (atlas master-p)
  (if master-p (sprite-atlas-fader-master atlas) (sprite-atlas-fader-ch atlas)))

(defun transport-glyph-sprite (atlas kind tone)
  "Return transport glyph sprite for KIND (:rtz :rew :stop :play :rec) and TONE (:light :dark :red)."
  (ecase kind
    (:rtz  (if (eq tone :dark) (sprite-atlas-glyph-rtz-dark atlas) (sprite-atlas-glyph-rtz-light atlas)))
    (:rew  (if (eq tone :dark) (sprite-atlas-glyph-rew-dark atlas) (sprite-atlas-glyph-rew-light atlas)))
    (:stop (if (eq tone :dark) (sprite-atlas-glyph-stop-dark atlas) (sprite-atlas-glyph-stop-light atlas)))
    (:play (if (eq tone :dark) (sprite-atlas-glyph-play-dark atlas) (sprite-atlas-glyph-play-light atlas)))
    (:rec  (case tone
             (:red  (sprite-atlas-glyph-rec-idle atlas))
             (:dark (sprite-atlas-glyph-rec-dark atlas))
             (t     (sprite-atlas-glyph-rec-light atlas))))))

(defun led-pip-sprite (atlas color)
  (case color
    (:red   (sprite-atlas-pip-red atlas))
    (:green (sprite-atlas-pip-green atlas))
    (:amber (sprite-atlas-pip-amber atlas))
    (:cyan  (sprite-atlas-pip-cyan atlas))
    (otherwise (sprite-atlas-pip-off atlas))))

(defun screw-sprite (atlas) (sprite-atlas-screw atlas))

(defun star-sprite (atlas dark-p)
  (if dark-p (sprite-atlas-star-dark atlas) (sprite-atlas-star-amber atlas)))
