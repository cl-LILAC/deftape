;;;; DEFTAPE Portastudio 3240 — Generix Desktop Window & Zero-Alloc UI Renderer.

(defpackage #:deftape.generix
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:eng #:deftape.engine)
                    (#:s #:deftape.session)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:wm #:generix.tier1))
  (:export #:open-deftape #:deftape-window #:moving-p))

(in-package #:deftape.generix)

;;; ---------------------------------------------------------------------------
;;; Color Palettes: Tascam 424 Dark Slate (Default) & Generix Motif Native
;;; ---------------------------------------------------------------------------

(defconstant +slate-bg+        #x191E25FF)
(defconstant +slate-panel+     #x222832FF)
(defconstant +slate-strip+     #x2A313CFF)
(defconstant +slate-strip-arm+ #x342830FF)
(defconstant +slate-well+      #x0F1318FF)
(defconstant +slate-hi+        #x4B5666FF)
(defconstant +slate-lo+        #x11151BFF)
(defconstant +slate-ink+       #xE6EEF7FF)
(defconstant +slate-dim+       #x8C9BAEFF)

(defconstant +vfd-cyan+        #x4EF2C8FF)
(defconstant +vfd-dim+         #x5E8C84FF)
(defconstant +accent-red+      #xEB4747FF)
(defconstant +accent-red-lo+   #x781818FF)
(defconstant +accent-amber+    #xF2A649FF)
(defconstant +accent-amber-lo+ #x7D4F12FF)
(defconstant +accent-green+    #x3DDC84FF)
(defconstant +accent-green-lo+ #x166B3BFF)
(defconstant +accent-cyan+     #x4CC9F0FF)
(defconstant +accent-cyan-lo+  #x185F78FF)
(defconstant +accent-blue+     #x58A6FFFF)
(defconstant +white+           #xF2F6FAFF)
(defconstant +black+           #x0C1015FF)

(defconstant +left-button+ 272)
(defconstant +right-button+ 273)

;;; ---------------------------------------------------------------------------
;;; Pre-allocated Hit-Box Pool (0 B per paint)
;;; ---------------------------------------------------------------------------

(defstruct hit-box
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (kind nil :type symbol)
  (arg1 0 :type fixnum)
  (arg2 0 :type fixnum))

(defconstant +max-hits+ 512)

(defclass portastudio-view (ui-node)
  ((reel :initarg :reel :accessor view-reel)
   (hits :initform (let ((v (make-array +max-hits+)))
                     (dotimes (i +max-hits+ v) (setf (svref v i) (make-hit-box))))
         :reader view-hits)
   (hit-count :initform 0 :accessor view-hit-count)
   (drag-kind :initform nil :accessor view-drag-kind)
   (drag-idx :initform -1 :accessor view-drag-idx)
   (drag-y0 :initform 0 :accessor view-drag-y0)
   (drag-h :initform 100 :accessor view-drag-h)
   (drag-val0 :initform 0.0f0 :accessor view-drag-val0)
   (draw-x :initform 0 :accessor view-draw-x)
   (draw-y :initform 0 :accessor view-draw-y)
   (cell-w :initform 7 :accessor view-cell-w))
  (:default-initargs :weight 1 :min-w 980 :min-h 580 :focusable-p t :id :deftape-deck))

(defclass deftape-app (ui-window-app)
  ((view :initarg :view :reader app-view))
  (:default-initargs :title "DEFTAPE · Portastudio 3240"))

(defun reset-hits (v)
  (setf (view-hit-count v) 0))

(defun push-hit (v x y w h kind &optional (arg1 0) (arg2 0))
  (let ((n (view-hit-count v)))
    (when (< n +max-hits+)
      (let ((hb (svref (view-hits v) n)))
        (setf (hit-box-x hb) x
              (hit-box-y hb) y
              (hit-box-w hb) w
              (hit-box-h hb) h
              (hit-box-kind hb) kind
              (hit-box-arg1 hb) arg1
              (hit-box-arg2 hb) arg2
              (view-hit-count v) (1+ n))))))

(defun find-hit (v lx ly)
  (let ((hits (view-hits v)))
    (loop for i from (1- (view-hit-count v)) downto 0
          for hb = (svref hits i)
          when (and (<= (hit-box-x hb) lx (+ (hit-box-x hb) (hit-box-w hb) -1))
                    (<= (hit-box-y hb) ly (+ (hit-box-y hb) (hit-box-h hb) -1)))
            return hb)))

;;; ---------------------------------------------------------------------------
;;; Zero-Alloc Canvas Painting Helpers
;;; ---------------------------------------------------------------------------

(defun draw-clipped-text (c text x y max-w rgba cell-w &key (font :mono-small))
  "Draw TEXT clipped to MAX-W characters without allocating a substring."
  (when (stringp text)
    (let* ((len (length text))
           (max-chars (max 0 (floor max-w (max 5 cell-w))))
           (end (min len max-chars)))
      (when (> end 0)
        (canvas-draw-text c text x y rgba :font font :start 0 :end end)))))

(defun paint-hw-btn (v c x y w h label active-color fg hi lo base kind &optional (a1 0) (a2 0))
  (let ((fill (or active-color base))
        (ink (if active-color
                 (if (or (eql active-color +accent-amber+)
                         (eql active-color +accent-green+)
                         (eql active-color +vfd-cyan+)
                         (eql active-color +accent-cyan+))
                     +black+
                     +white+)
                 fg)))
    (canvas-fill-bevel-rect c x y w h fill hi lo :bevel 1 :sunken-p (not (null active-color)))
    (let* ((cw (view-cell-w v))
           (tw (* (length label) cw))
           (tx (+ x (max 3 (floor (- w tw) 2))))
           (ty (+ y (max 2 (floor (- h 12) 2)))))
      (draw-clipped-text c label tx ty (- w 4) ink cw))
    (push-hit v x y w h kind a1 a2)))

(defun paint-knob (v c cx cy radius val cap-rgba hi lo ink label kind idx)
  "Draw a rotary potentiometer with pointer angle mapped from VAL in [0..1]."
  (declare (ignore hi))
  (canvas-fill-disc c cx cy radius +black+)
  (canvas-fill-disc c cx cy (max 2 (1- radius)) lo)
  (canvas-fill-disc c cx cy (max 2 (- radius 3)) cap-rgba)
  ;; Angle: -135 deg (-2.356 rad) to +135 deg (+2.356 rad) relative to 12 o'clock (-pi/2)
  (let* ((ang (+ -1.5707964f0 (* (- val 0.5f0) 4.712389f0)))
         (r-in (max 1 (- radius 4)))
         (x1 (+ cx (round (* (cos ang) r-in))))
         (y1 (+ cy (round (* (sin ang) r-in))))
         (ptr-col (if (eql cap-rgba +white+) +black+ +white+)))
    (canvas-draw-line c cx cy x1 y1 ptr-col :thickness 2))
  (let* ((cw (view-cell-w v))
         (lx (- cx (floor (* (length label) cw) 2)))
         (ly (+ cy radius 2)))
    (canvas-draw-text c label lx ly ink :font :mono-small))
  (push-hit v (- cx radius 3) (- cy radius 3) (+ (* 2 radius) 6) (+ (* 2 radius) 16) kind idx))

(defun paint-led-meter (c x y w h level peak-hold)
  "Draw a crisp 16-segment vertical LED peak/RMS meter (0 B allocation)."
  (canvas-fill-rect c x y w h +black+)
  (canvas-stroke-rect c x y w h 1 #x242D38FF)
  (let* ((segs 16)
         (inner-h (max 16 (- h 4)))
         (step (max 2 (floor inner-h segs)))
         (seg-h (max 1 (1- step)))
         (lit (round (* (min 1.0f0 (max 0.0f0 level)) segs)))
         (pseg (min (1- segs) (floor (* (min 1.0f0 (max 0.0f0 peak-hold)) segs)))))
    (dotimes (s segs)
      (let* ((sy (- (+ y h -2) (* (1+ s) step)))
             (on-p (or (< s lit) (and (> peak-hold 0.04f0) (= s pseg))))
             (col (cond
                    ((>= s 14) (if on-p +accent-red+   #x2B1416FF))
                    ((>= s 10) (if on-p +accent-amber+ #x2B2212FF))
                    (t         (if on-p +accent-green+ #x14261DFF)))))
        (when (and (>= sy (+ y 1)) (> (- w 2) 0))
          (canvas-fill-rect c (+ x 1) sy (- w 2) seg-h col))))))

(defun paint-fader (v c x y w h gain master-p hi lo kind idx)
  "Draw a vertical channel or master fader with unity tick and sculpted cap."
  (declare (ignore hi lo))
  (let* ((slot-x (+ x (floor w 2) -2))
         (unity-y (+ y 9 (round (* (- 1.0f0 0.75f0) (max 1 (- h 18))))))
         (cap-h 16)
         (travel (max 1 (- h cap-h 4)))
         (cap-y (+ y 2 (round (* (- 1.0f0 (min 1.0f0 (max 0.0f0 gain))) travel)))))
    ;; Unity 0 dB hairline
    (canvas-fill-rect c (+ x 1) unity-y (- w 2) 1 #x38786EFF)
    ;; Recessed fader slot
    (canvas-fill-rect c slot-x (+ y 4) 4 (max 4 (- h 8)) +black+)
    ;; Sculpted fader cap
    (let ((cap-fill (if master-p #xC93636FF #x9AA7B6FF))
          (cap-hi   (if master-p #xF57D7DFF #xDCE5EEFF))
          (cap-lo   (if master-p #x6B1414FF #x3C4550FF))
          (line-col (if master-p +white+ +black+)))
      (canvas-fill-bevel-rect c (+ x 2) cap-y (- w 4) cap-h cap-fill cap-hi cap-lo :bevel 1)
      (canvas-fill-rect c (+ x 3) (+ cap-y (floor cap-h 2) -1) (- w 6) 2 line-col))
    (push-hit v x y w h kind idx h)))

(defun paint-reels (c x y w h angle playing-p recording-p)
  "Draw dual spinning NAB tape reels inside the smoked cassette window."
  (canvas-fill-bevel-rect c x y w h +slate-well+ #x384556FF #x080A0EFF :bevel 1 :sunken-p t)
  (let* ((r (min (floor (* h 36) 100) (floor (* w 16) 100)))
         (cx1 (+ x (floor (* w 30) 100)))
         (cx2 (+ x (floor (* w 70) 100)))
         (cy  (+ y (floor (* h 55) 100)))
         (hub-r (max 4 (floor r 4))))
    ;; Tape path to headblock
    (canvas-draw-line c (- cx1 (floor r 2)) (+ cy (floor r 2)) (+ x (floor (* w 35) 100)) (+ y h -10) #x614B37FF :thickness 2)
    (canvas-draw-line c (+ x (floor (* w 35) 100)) (+ y h -10) (+ x (floor (* w 65) 100)) (+ y h -10) #x614B37FF :thickness 2)
    (canvas-draw-line c (+ x (floor (* w 65) 100)) (+ y h -10) (+ cx2 (floor r 2)) (+ cy (floor r 2)) #x614B37FF :thickness 2)
    ;; Headblock
    (canvas-fill-rect c (+ x (floor (* w 44) 100)) (+ y h -14) (floor (* w 12) 100) 9 #x35404EFF)
    (when recording-p
      (canvas-fill-disc c (+ x (floor w 2)) (+ y h -10) 3 +accent-red+))
    ;; Two reels
    (dolist (cx (list cx1 cx2))
      (canvas-fill-disc c cx cy r #x6B7A8CFF)
      (canvas-fill-disc c cx cy (max 2 (- r 2)) #x3A261BFF)
      ;; 3 rotating NAB spokes
      (dotimes (k 3)
        (let* ((a (+ angle (* k 2.0943951f0)))
               (sx (+ cx (round (* (cos a) (- r 3)))))
               (sy (+ cy (round (* (sin a) (- r 3))))))
          (canvas-draw-line c cx cy sx sy #xC8D6E6FF :thickness 2)))
      (canvas-fill-disc c cx cy hub-r (if recording-p +accent-red+ #xCFD8E3FF))
      (canvas-fill-disc c cx cy (max 2 (floor hub-r 2)) +black+))
    ;; Tally pill
    (let ((tally-col (cond (recording-p +accent-red+) (playing-p +accent-green+) (t #x313C4AFF)))
          (tally-fg  (if (or recording-p playing-p) +black+ +slate-dim+))
          (tally-txt (cond (recording-p "REC") (playing-p "PLAY") (t "STOP"))))
      (canvas-fill-rect c (+ x 6) (+ y 5) 44 15 tally-col)
      (canvas-draw-text c tally-txt (+ x 11) (+ y 6) tally-fg :font :mono-small))))

;;; ---------------------------------------------------------------------------
;;; Zone A: Permanent 36-Channel Top Tape Bridge
;;; ---------------------------------------------------------------------------

(defun paint-tape-bridge (v c x y w h reel)
  (canvas-fill-bevel-rect c x y w h +slate-well+ #x3B4656FF #x080B0FFF :bevel 1 :sunken-p t)
  (let* ((leg-w 104)
         (bx (+ x leg-w 4))
         (bw (max 200 (- w leg-w 10)))
         (tracks (s:session-tracks reel))
         (layer (s:session-layer reel))
         (compact (eq (s:session-density reel) :compact)))
    ;; Left legend
    (canvas-draw-text c "TAPE BRIDGE" (+ x 8) (+ y 8) +vfd-cyan+ :font :mono-small)
    (canvas-draw-text c "36 CH OVERVIEW" (+ x 8) (+ y 24) +slate-dim+ :font :mono-small)
    (canvas-draw-text c "CLICK TO JUMP" (+ x 8) (+ y 40) +slate-dim+ :font :mono-small)
    (canvas-fill-disc c (+ x 12) (+ y h -11) 3 +accent-red+)
    (canvas-draw-text c "ARM" (+ x 18) (+ y h -17) +accent-red+ :font :mono-small)
    (canvas-fill-rect c (+ x 54) (+ y h -13) 6 4 +vfd-cyan+)
    (canvas-draw-text c "VIEW" (+ x 64) (+ y h -17) +vfd-cyan+ :font :mono-small)
    (canvas-fill-rect c (+ x leg-w) (+ y 4) 1 (- h 8) #x283342FF)

    ;; 5 Bank Frames: Analog 1-8, 9-16, ADAT 1, ADAT 2, PW Apps (36 total)
    (let* ((gap 5)
           (avail (- bw (* gap 4)))
           (gx bx))
      (dolist (spec '((:b1 "ANALOG 1-8"  0  8 #x58A6FFFF)
                      (:b2 "ANALOG 9-16" 8  8 #x58A6FFFF)
                      (:b3 "ADAT 1"     16  8 #xF2A649FF)
                      (:b4 "ADAT 2"     24  8 #xF2A649FF)
                      (:pw "PW APPS"    32  4 #x3DDC84FF)))
        (let* ((bid (first spec))
               (blbl (second spec))
               (start (third spec))
               (cnt (fourth spec))
               (bcol (fifth spec))
               (gw (max 40 (floor (* avail cnt) 36)))
               (active-bank (or (eq layer bid)
                                (and compact (or (and (eq layer :b1) (eq bid :b2))
                                                 (and (eq layer :b3) (eq bid :b4)))))))
          (canvas-fill-rect c gx (+ y 4) gw (- h 8) (if active-bank #x17292DFF #x12171EFF))
          (canvas-stroke-rect c gx (+ y 4) gw (- h 8) 1 (if active-bank +vfd-cyan+ #x283342FF))
          (draw-clipped-text c blbl (+ gx 4) (+ y 6) (- gw 6) (if active-bank +vfd-cyan+ bcol) (view-cell-w v))

          (let ((cw (max 4 (floor (- gw 6) cnt)))
                (bar-top (+ y 22))
                (bar-h (max 16 (- h 38))))
            (dotimes (k cnt)
              (let* ((idx (+ start k))
                     (tr (svref tracks idx))
                     (head (if (and (> idx 0) (s:track-state-stereo-head-p (svref tracks (1- idx))))
                               (svref tracks (1- idx))
                               tr))
                     (cx (+ gx 3 (* k cw)))
                     (bar-w (max 3 (- cw 2)))
                     (vis (s:channel-visible-p reel idx))
                     (pk (s:track-state-peak tr))
                     (lit (round (* (min 1.0f0 pk) bar-h))))
                ;; Clip latch at top
                (canvas-fill-rect c cx (+ y 18) bar-w 3
                                  (if (s:track-state-clipped-p tr) +accent-red+ #x1D2530FF))
                ;; Peak bar
                (canvas-fill-rect c cx bar-top bar-w bar-h (if vis #x17242BFF #x0D1218FF))
                (when (> lit 0)
                  (let ((mcol (cond ((> pk 0.88f0) +accent-red+)
                                    ((> pk 0.65f0) +accent-amber+)
                                    (t +accent-green+))))
                    (canvas-fill-rect c cx (+ bar-top (- bar-h lit)) bar-w lit mcol)))
                ;; Stereo-link underline bracket
                (when (and (s:track-state-stereo-head-p tr) (< (1+ k) cnt))
                  (canvas-fill-rect c cx (+ bar-top bar-h 1) (+ cw bar-w) 1 +accent-cyan+))
                ;; Armed dot
                (when (s:track-state-armed-p head)
                  (canvas-fill-disc c (+ cx (floor bar-w 2)) (+ y h -11) 2 +accent-red+))
                ;; Active-on-faders cyan underline
                (when vis
                  (canvas-fill-rect c cx (+ y h -6) bar-w 2 +vfd-cyan+))
                (push-hit v cx (+ y 4) cw (- h 8) :bridge-ch idx))))
          (incf gx (+ gw gap)))))))

;;; ---------------------------------------------------------------------------
;;; Zone B Left: Smart Layer Bar + Portastudio Channel Strips
;;; ---------------------------------------------------------------------------

(defun paint-channel-strip (v c x y w h reel idx compact-p motif-p chrome-ramp)
  (let* ((tracks (s:session-tracks reel))
         (tr (svref tracks idx))
         (st-p (and (s:track-state-stereo-head-p tr) (< (1+ idx) eng:+max-tracks+)))
         (mate (when st-p (svref tracks (1+ idx))))
         (armed (s:track-state-armed-p tr))
         (flash-p (= idx (s:session-flash-track reel)))
         (bg (cond (motif-p (if armed #x918389FF (bevel-ramp-base chrome-ramp)))
                   (armed +slate-strip-arm+)
                   (t +slate-strip+)))
         (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
         (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
         (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
         (dim (if motif-p #x24303AFF +slate-dim+))
         (btn-base (if motif-p #x8C9CA9FF #x2C3440FF))
         (cw (view-cell-w v)))
    ;; Strip chassis
    (canvas-fill-bevel-rect c x y w h bg hi lo :bevel 1)
    ;; Top status stripe (red armed / cyan stereo / flash)
    (cond
      (flash-p (canvas-stroke-rect c x y w h 2 +vfd-cyan+))
      (armed   (canvas-fill-rect c (+ x 1) (+ y 1) (- w 2) 3 +accent-red+))
      (st-p    (canvas-fill-rect c (+ x 1) (+ y 1) (- w 2) 3 +accent-cyan+)))

    ;; Row 1: Channel number badge + ST/M stereo-link toggle
    (let ((ry (+ y 6)))
      (canvas-fill-rect c (+ x 4) ry (if st-p 38 22) 15 +slate-well+)
      (canvas-draw-text c (if st-p (s:track-state-stereo-num-text tr) (s:track-state-num-text tr))
                        (+ x 7) (+ ry 1) (if st-p +accent-cyan+ +accent-amber+) :font :mono-small)
      (when (and (evenp idx) (< (1+ idx) eng:+max-tracks+))
        (paint-hw-btn v c (+ x w -26) ry 22 15 (if st-p "ST" "M")
                      (when st-p +accent-cyan+) ink hi lo btn-base :stereo-link idx))

      ;; Row 2: Track name
      (incf ry 18)
      (draw-clipped-text c (s:track-state-name tr) (+ x 5) ry (- w 10) ink cw)

      ;; Row 3: Clickable PipeWire / 16Rig Source Pill
      (incf ry 16)
      (let* ((sk (s:track-state-source-kind tr))
             (sbg (cond ((= sk eng:+src-pw-app+) #x10261EFF)
                        ((= sk eng:+src-hw-adat+) #x261E11FF)
                        (t #x141A22FF)))
             (sfg (cond ((= sk eng:+src-pw-app+) +accent-green+)
                        ((= sk eng:+src-hw-adat+) +accent-amber+)
                        ((= sk eng:+src-none+) +slate-dim+)
                        (t #x96C4EEFF))))
        (canvas-fill-rect c (+ x 4) ry (- w 8) 16 sbg)
        (canvas-stroke-rect c (+ x 4) ry (- w 8) 16 1 #x334052FF)
        (draw-clipped-text c (s:track-state-source-label tr) (+ x 7) (+ ry 1) (- w 14) sfg cw)
        (push-hit v (+ x 4) ry (- w 8) 16 :cycle-src idx))

      ;; Row 4: Rotary Knobs (TRIM red cap + PAN/BAL white cap)
      (incf ry 22)
      (if compact-p
          (let ((cx (+ x (floor w 2))))
            (paint-knob v c cx (+ ry 10) 9 (s:track-state-trim tr) +accent-red+ hi lo dim "TRM" :knob-trim idx)
            (incf ry 34)
            (paint-knob v c cx (+ ry 10) 9 (* 0.5f0 (+ 1.0f0 (s:track-state-pan tr))) +white+ hi lo dim (if st-p "BAL" "PAN") :knob-pan idx)
            (incf ry 34))
          (let ((k1 (+ x (floor w 3)))
                (k2 (+ x (floor (* 2 w) 3))))
            (paint-knob v c k1 (+ ry 11) 10 (s:track-state-trim tr) +accent-red+ hi lo dim "TRIM" :knob-trim idx)
            (paint-knob v c k2 (+ ry 11) 10 (* 0.5f0 (+ 1.0f0 (s:track-state-pan tr))) +white+ hi lo dim (if st-p "BAL" "PAN") :knob-pan idx)
            (incf ry 38)))

      ;; Row 5: Illuminated Tactile Switches (ARM / MON / M / S)
      (let* ((bw (floor (- w 11) 2))
             (bh 19)
             (x1 (+ x 4))
             (x2 (+ x1 bw 3)))
        (paint-hw-btn v c x1 ry bw bh "ARM" (when armed +accent-red+) ink hi lo btn-base :arm idx)
        (paint-hw-btn v c x2 ry bw bh "MON" (when (s:track-state-mon-p tr) +accent-cyan+) ink hi lo btn-base :mon idx)
        (incf ry (+ bh 3))
        (paint-hw-btn v c x1 ry bw bh "M" (when (s:track-state-mute-p tr) +accent-amber+) ink hi lo btn-base :mute idx)
        (paint-hw-btn v c x2 ry bw bh "S" (when (s:track-state-solo-p tr) +accent-green+) ink hi lo btn-base :solo idx)
        (incf ry (+ bh 6)))

      ;; Row 6: Vertical Fader + Single/Dual LED Meters + dB Readout
      (let* ((db-h 16)
             (fader-h (max 64 (- (+ y h) ry db-h 4)))
             (mw (if st-p 7 9))
             (meter-total (if st-p (+ (* 2 mw) 2) mw))
             (fw 24)
             (group-w (+ fw 6 meter-total))
             (fx (+ x (max 4 (floor (- w group-w) 2))))
             (mx (+ fx fw 6)))
        (paint-fader v c fx ry fw fader-h (s:track-state-gain tr) nil hi lo :fader idx)
        (paint-led-meter c mx ry mw fader-h (s:track-state-peak tr) (s:track-state-peak-hold tr))
        (when mate
          (paint-led-meter c (+ mx mw 2) ry mw fader-h (s:track-state-peak mate) (s:track-state-peak-hold mate)))
        ;; dB readout
        (let* ((db (s:track-state-db-text tr))
               (tx (+ x (max 3 (floor (- w (* (length db) cw)) 2)))))
          (draw-clipped-text c db tx (+ ry fader-h 2) (- w 6) dim cw))))))

;;; ---------------------------------------------------------------------------
;;; Zone B Right: Transport, VFD Counter, Locators, Takes & Master Bay
;;; ---------------------------------------------------------------------------

(defun paint-transport-bay (v c x y w h reel motif-p chrome-ramp)
  (let* ((e (s:session-engine reel))
         (playing (and e (eng:engine-playing-p e)))
         (recording (and e (eng:engine-recording-p e)))
         (bg (if motif-p (bevel-ramp-base chrome-ramp) +slate-panel+))
         (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
         (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
         (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
         (dim (if motif-p #x24303AFF +slate-dim+))
         (btn-base (if motif-p #x8C9CA9FF #x2C3440FF))
         (cw (view-cell-w v))
         (ix (+ x 8))
         (iw (- w 16))
         (cy (+ y 7)))
    (canvas-fill-bevel-rect c x y w h bg hi lo :bevel 1)

    ;; Header
    (canvas-draw-text c "PORTASTUDIO 3240" ix cy (if motif-p ink +vfd-cyan+) :font :mono-small)
    (let ((atxt (s:session-armed-text reel)))
      (canvas-draw-text c atxt (+ x w -8 (* -1 (length atxt) cw)) cy dim :font :mono-small))
    (incf cy 18)

    ;; Spinning Tape Reels Window
    (paint-reels c ix cy iw 88 (s:session-reel-angle reel) playing recording)
    (incf cy 94)

    ;; VFD Tape Counter
    (canvas-fill-bevel-rect c ix cy iw 42 +slate-well+ #x3B4656FF #x080B0FFF :bevel 1 :sunken-p t)
    (canvas-draw-text c (s:session-vfd-text reel) (+ ix 10) (+ cy 8)
                      (if recording +accent-red+ +vfd-cyan+) :scale 2 :font :mono)
    (let ((tk (s:active-take reel)))
      (when tk
        (canvas-draw-text c (s:take-entry-label tk) (+ ix iw -64) (+ cy 8) +vfd-dim+ :font :mono-small)))
    (canvas-draw-text c "48kHz 32f" (+ ix iw -68) (+ cy 23) +vfd-dim+ :font :mono-small)
    (incf cy 48)

    ;; Locators (MEMO 1 / MEMO 2)
    (let* ((half (floor (- iw 6) 2))
           (go-w (- half 32)))
      (paint-hw-btn v c ix cy go-w 20 "MEMO 1" nil ink hi lo btn-base :goto-memo 1)
      (paint-hw-btn v c (+ ix go-w 2) cy 30 20 "SET" nil ink hi lo btn-base :set-memo 1)
      (paint-hw-btn v c (+ ix half 6) cy go-w 20 "MEMO 2" nil ink hi lo btn-base :goto-memo 2)
      (paint-hw-btn v c (+ ix half 6 go-w 2) cy 30 20 "SET" nil ink hi lo btn-base :set-memo 2))
    (incf cy 26)

    ;; Chunky Transport Keys (|<<, <<, STOP, PLAY, REC)
    (let* ((tw (floor (- iw 16) 5))
           (th 28)
           (tx ix))
      (paint-hw-btn v c tx cy tw th "|<<" nil ink hi lo btn-base :rtz)
      (incf tx (+ tw 4))
      (paint-hw-btn v c tx cy tw th "<<" nil ink hi lo btn-base :rew)
      (incf tx (+ tw 4))
      (paint-hw-btn v c tx cy tw th "STOP" (unless playing +accent-amber+) ink hi lo btn-base :stop)
      (incf tx (+ tw 4))
      (paint-hw-btn v c tx cy tw th "PLAY" (when playing +accent-green+) ink hi lo btn-base :play)
      (incf tx (+ tw 4))
      (paint-hw-btn v c tx cy (- (+ ix iw) tx) th "REC" (when recording +accent-red+) ink hi lo btn-base :rec))
    (incf cy 36)

    ;; Full-Take Reel Shelf
    (canvas-draw-text c "FULL-TAKE REELS" ix cy dim :font :mono-small)
    (paint-hw-btn v c (+ ix iw -88) (- cy 2) 42 18 "STAR"
                  (when (and (s:active-take reel) (s:take-entry-starred-p (s:active-take reel))) +accent-amber+)
                  ink hi lo btn-base :star-take)
    (paint-hw-btn v c (+ ix iw -42) (- cy 2) 42 18 "+NEW" nil +accent-green+ hi lo btn-base :new-take)
    (incf cy 20)
    (let ((tx ix)
          (row-y cy)
          (active-id (s:session-active-take-id reel)))
      (dolist (tk (s:session-takes reel))
        (let* ((lbl (s:take-entry-label tk))
               (chip-w (+ 14 (* (length lbl) cw) (if (s:take-entry-starred-p tk) 10 0))))
          (when (> (+ tx chip-w) (+ ix iw))
            (setf tx ix)
            (incf row-y 22))
          (when (< row-y (+ cy 46))
            (paint-hw-btn v c tx row-y chip-w 19 lbl
                          (when (= (s:take-entry-id tk) active-id) +accent-amber+)
                          ink hi lo btn-base :select-take (s:take-entry-id tk))
            (when (s:take-entry-starred-p tk)
              (canvas-draw-text c "*" (+ tx chip-w -10) (+ row-y 2)
                                (if (= (s:take-entry-id tk) active-id) +black+ +accent-amber+)
                                :font :mono-small))
            (incf tx (+ chip-w 4)))))
      (setf cy (+ row-y 26)))

    ;; Master Fader + Dual L/R Meters + Monitor/Rig Status
    (let ((rem-h (max 92 (- (+ y h) cy 8))))
      (canvas-fill-rect c ix cy iw 1 #x343F4FFF)
      (incf cy 6)
      (decf rem-h 6)
      ;; Left column: Master fader + L/R meters
      (let ((fader-h (max 56 (- rem-h 32))))
        (canvas-draw-text c "MASTER" (+ ix 2) cy dim :font :mono-small)
        (paint-fader v c ix (+ cy 15) 26 fader-h (s:session-master-gain reel) t hi lo :master-fader 0)
        (paint-led-meter c (+ ix 30) (+ cy 15) 9 fader-h (s:session-master-peak-l reel) (s:session-master-peak-l reel))
        (paint-led-meter c (+ ix 41) (+ cy 15) 9 fader-h (s:session-master-peak-r reel) (s:session-master-peak-r reel))
        (canvas-draw-text c (s:session-master-db-text reel) ix (+ cy 17 fader-h) dim :font :mono-small))

      ;; Right column: DIM/MONO + Output Sink + Engine Status
      (let* ((rx (+ ix 60))
             (rw (- iw 60))
             (bw (floor (- rw 4) 2)))
        (paint-hw-btn v c rx cy bw 20 "DIM -18" (when (s:session-master-dim-p reel) +accent-amber+) ink hi lo btn-base :master-dim)
        (paint-hw-btn v c (+ rx bw 4) cy (- rw bw 4) 20 "MONO" (when (s:session-master-mono-p reel) +accent-blue+) ink hi lo btn-base :master-mono)

        ;; Clickable Output Sink selector
        (canvas-fill-bevel-rect c rx (+ cy 26) rw 22 +slate-well+ #x3B4656FF #x080B0FFF :bevel 1 :sunken-p t)
        (draw-clipped-text c (s:session-sink-line reel) (+ rx 5) (+ cy 30) (- rw 10) +accent-green+ cw)
        (push-hit v rx (+ cy 26) rw 22 :cycle-sink)

        ;; Engine status + RESCAN / RESTART buttons
        (canvas-fill-bevel-rect c rx (+ cy 52) rw 36 +slate-well+ #x3B4656FF #x080B0FFF :bevel 1 :sunken-p t)
        (draw-clipped-text c (s:session-status-line reel) (+ rx 5) (+ cy 56) (- rw 10) +slate-ink+ cw)
        (draw-clipped-text c (s:session-rate-text reel) (+ rx 5) (+ cy 71) (- rw 10) +vfd-cyan+ cw)
        (paint-hw-btn v c rx (+ cy 92) bw 20 "RESCAN RIG" nil ink hi lo btn-base :rescan)
        (paint-hw-btn v c (+ rx bw 4) (+ cy 92) (- rw bw 4) 20 "RESTART ENG" nil ink hi lo btn-base :restart-eng)))))

;;; ---------------------------------------------------------------------------
;;; Retained UI Protocol Implementation
;;; ---------------------------------------------------------------------------

(defmethod ui-measure ((v portastudio-view) w h)
  (values (max (ui-min-w v) w) (max (ui-min-h v) h)))

(defmethod ui-render ((v portastudio-view) canvas theme root)
  (let* ((x (ui-draw-x v root))
         (y (ui-draw-y v root))
         (w (ui-w v))
         (h (ui-h v))
         (reel (view-reel v))
         (motif-p (eq (s:session-skin reel) :motif))
         (chrome-ramp (theme-chrome-ramp theme))
         (bg (if motif-p (bevel-ramp-base chrome-ramp) +slate-bg+))
         (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
         (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
         (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
         (btn-base (if motif-p #x8C9CA9FF #x2C3440FF))
         (cw (view-cell-w v)))
    (setf (view-draw-x v) x
          (view-draw-y v) y)
    (reset-hits v)
    (with-canvas-clip (canvas x y w h)
      (canvas-fill-rect canvas x y w h bg)

      ;; Zone A: Top 36-Ch Tape Bridge (72px)
      (let ((bridge-h 72))
        (paint-tape-bridge v canvas (+ x 6) (+ y 6) (- w 12) bridge-h reel)

        ;; Zone B: Main Deck
        (let* ((deck-y (+ y bridge-h 12))
               (deck-h (max 240 (- h bridge-h 36)))
               (bay-w (min 316 (max 260 (floor w 3))))
               (mix-x (+ x 6))
               (mix-w (max 360 (- w bay-w 18)))
               (bay-x (+ mix-x mix-w 6)))

          ;; Smart Layer & Utility Bar
          (let* ((lbar-h 28)
                 (lx (+ mix-x 4))
                 (ly (+ deck-y 4))
                 (layer (s:session-layer reel))
                 (compact (eq (s:session-density reel) :compact)))
            (canvas-fill-bevel-rect canvas mix-x deck-y mix-w lbar-h
                                    (if motif-p (bevel-ramp-sel chrome-ramp) +slate-panel+) hi lo :bevel 1)
            ;; Left layer buttons
            (dolist (spec (list (cons :active (s:session-active-layer-text reel))
                                (cons :b1 "A 1-8")
                                (cons :b2 "A 9-16")
                                (cons :b3 "ADAT 1")
                                (cons :b4 "ADAT 2")
                                (cons :pw "PW")))
              (let* ((lid (car spec))
                     (lbl (cdr spec))
                     (bw (+ 12 (* (length lbl) cw)))
                     (act (when (eq layer lid)
                            (if (eq lid :active) +vfd-cyan+ +accent-blue+))))
                (paint-hw-btn v canvas lx ly bw 20 lbl act ink hi lo btn-base :layer
                              (position lid '(:active :b1 :b2 :b3 :b4 :pw)))
                (incf lx (+ bw 3))))

            ;; Right utility toggles
            (let ((rx (+ mix-x mix-w -4)))
              (flet ((rbtn (lbl active-col kind)
                       (let ((bw (+ 10 (* (length lbl) cw))))
                         (decf rx bw)
                         (when (> rx (+ lx 4))
                           (paint-hw-btn v canvas rx ly bw 20 lbl active-col ink hi lo btn-base kind))
                         (decf rx 3))))
                (rbtn (if motif-p "MOTIF" "SLATE") (when motif-p +accent-cyan+) :toggle-skin)
                (rbtn (if compact "16-MIX" "8-WIDE") (when compact +accent-blue+) :toggle-density)
                (rbtn "DISARM" nil :disarm-all)
                (rbtn "ARM" nil :arm-view)
                (when (plusp (s:clip-count reel))
                  (rbtn "CLR CLIP" +accent-red+ :clear-clips)))))

          ;; Channel Strips Area
          (let* ((sy (+ deck-y 32))
                 (sh (max 180 (- deck-h 32)))
                 (vis (s:visible-strip-indices reel))
                 (vcnt (s:visible-strip-count reel))
                 (compact (eq (s:session-density reel) :compact))
                 (max-show (if compact 16 8))
                 (show (min vcnt max-show))
                 (gap 4)
                 (sw (if (plusp show)
                         (min (if compact 96 142)
                              (max 54 (floor (- mix-w (* gap (max 0 (1- show)))) show)))
                         110)))
            (dotimes (k show)
              (paint-channel-strip v canvas (+ mix-x (* k (+ sw gap))) sy sw sh
                                   reel (aref vis k) compact motif-p chrome-ramp)))

          ;; Right Transport & Take Reel Bay
          (paint-transport-bay v canvas bay-x deck-y bay-w deck-h reel motif-p chrome-ramp)))

      ;; Footer Status / Toast Bar (20px)
      (let ((fy (+ y h -20))
            (show-toast (and (plusp (length (s:session-toast-text reel)))
                             (<= (get-internal-real-time) (s:session-toast-until reel)))))
        (canvas-fill-rect canvas x fy w 20 #x11161DFF)
        (canvas-fill-rect canvas x fy w 1 #x2B3645FF)
        (draw-clipped-text canvas
                           (if show-toast
                               (s:session-toast-text reel)
                               "Space:Play/Stop  R:Rec  0:RTZ  1-6:Layers  D:8/16-Wide  M:Slate/Motif  Right-Click Knob/Fader:Reset")
                           (+ x 8) (+ fy 3) (- w 16)
                           (if show-toast +vfd-cyan+ +slate-dim+) cw)))))

;;; ---------------------------------------------------------------------------
;;; Pointer & Keyboard Interaction
;;; ---------------------------------------------------------------------------

(defun update-drag (v lx ly)
  (declare (ignore lx))
  (let ((reel (view-reel v))
        (kind (view-drag-kind v))
        (idx (view-drag-idx v)))
    (case kind
      (:fader
       (let ((pct (- 1.0f0 (/ (- ly (view-drag-y0 v)) (float (max 1 (view-drag-h v)) 1.0f0)))))
         (s:set-track-gain reel idx pct)))
      (:master-fader
       (let ((pct (- 1.0f0 (/ (- ly (view-drag-y0 v)) (float (max 1 (view-drag-h v)) 1.0f0)))))
         (s:set-master-gain reel pct)))
      (:knob-trim
       (let ((val (+ (view-drag-val0 v) (/ (- (view-drag-y0 v) ly) 100.0f0))))
         (s:set-track-trim reel idx val)))
      (:knob-pan
       (let ((val (+ (view-drag-val0 v) (/ (- (view-drag-y0 v) ly) 50.0f0))))
         (s:set-track-pan reel idx val))))))

(defmethod ui-handle-pointer ((v portastudio-view) phase x y button mods)
  (declare (ignore mods))
  (let* ((lx (+ (view-draw-x v) (- x (ui-x v))))
         (ly (+ (view-draw-y v) (- y (ui-y v))))
         (reel (view-reel v)))
    (handler-case
        (case phase
          (:press
           (let ((hb (find-hit v lx ly)))
             (when hb
               (let ((k (hit-box-kind hb))
                     (a1 (hit-box-arg1 hb)))
                 (cond
                   ;; Right-click on fader/knob resets to unity/center
                   ((and (= button +right-button+) (member k '(:fader :master-fader :knob-trim :knob-pan)))
                    (case k
                      (:fader (s:set-track-gain reel a1 0.75f0))
                      (:master-fader (s:set-master-gain reel 0.75f0))
                      (:knob-trim (s:set-track-trim reel a1 0.50f0))
                      (:knob-pan (s:set-track-pan reel a1 0.0f0)))
                    (ui-invalidate v)
                    (return-from ui-handle-pointer t))
                   ((= button +left-button+)
                    (case k
                      ((:fader :master-fader)
                       (setf (view-drag-kind v) k
                             (view-drag-idx v) a1
                             (view-drag-y0 v) (hit-box-y hb)
                             (view-drag-h v) (hit-box-h hb))
                       (update-drag v lx ly)
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
                      ((:knob-trim :knob-pan)
                       (let ((tr (svref (s:session-tracks reel) a1)))
                         (setf (view-drag-kind v) k
                               (view-drag-idx v) a1
                               (view-drag-y0 v) ly
                               (view-drag-val0 v) (if (eq k :knob-trim)
                                                      (s:track-state-trim tr)
                                                      (s:track-state-pan tr))))
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
                      (:bridge-ch (s:jump-to-channel reel a1))
                      (:layer
                       (let ((sym (nth a1 '(:active :b1 :b2 :b3 :b4 :pw))))
                         (when sym
                           (setf (s:session-layer reel) sym)
                           (s:refresh-cached-counts reel))))
                      (:toggle-density
                       (setf (s:session-density reel)
                             (if (eq (s:session-density reel) :wide) :compact :wide))
                       (s:refresh-cached-counts reel))
                      (:toggle-skin
                       (setf (s:session-skin reel)
                             (if (eq (s:session-skin reel) :slate) :motif :slate)))
                      (:stereo-link (s:toggle-stereo-link reel a1))
                      (:cycle-src (s:cycle-track-source reel a1))
                      (:arm (s:toggle-track-armed reel a1))
                      (:mon (s:toggle-track-monitor reel a1))
                      (:mute (s:toggle-track-mute reel a1))
                      (:solo (s:toggle-track-solo reel a1))
                      (:arm-view (s:arm-visible-tracks reel))
                      (:disarm-all (s:disarm-all-tracks reel))
                      (:clear-clips (s:clear-all-clips reel))
                      (:play (s:toggle-play reel))
                      (:stop (s:stop-transport reel))
                      (:rec (s:toggle-record reel))
                      (:rtz (s:return-to-zero reel))
                      (:rew (s:rewind-jump reel 5))
                      (:goto-memo (s:goto-memo reel a1))
                      (:set-memo (s:store-memo reel a1))
                      (:select-take (s:select-take reel a1))
                      (:new-take (s:create-new-take reel))
                      (:star-take (s:toggle-star-take reel))
                      (:master-dim (s:toggle-master-dim reel))
                      (:master-mono (s:toggle-master-mono reel))
                      (:cycle-sink (s:cycle-output-sink reel))
                      (:rescan (s:rescan-rig reel))
                      (:restart-eng (s:restart-engine reel)))
                    (ui-invalidate v)))))))
          ((:motion :move)
           (when (view-drag-kind v)
             (update-drag v lx ly)
             (ui-invalidate v)))
          ((:release :cancel)
           (when (view-drag-kind v)
             (setf (view-drag-kind v) nil)
             (s:save-reel reel))))
      (error (e)
        (ignore-errors (s::set-toast reel (format nil "UI err: ~a" e))))))
  t)

(defmethod win:app-handle-key ((app deftape-app) window engine kc ks mods state)
  (declare (ignorable window engine kc))
  (let ((v (app-view app)))
    (if (and (= state 1) (integerp ks) (not (logtest #x4c mods)))
        (let ((reel (view-reel v))
              (handled t))
          (handler-case
              (cond
                ((= ks 32) (s:toggle-play reel))
                ((or (= ks (char-code #\r)) (= ks (char-code #\R))) (s:toggle-record reel))
                ((= ks (char-code #\0)) (s:return-to-zero reel))
                ((<= (char-code #\1) ks (char-code #\6))
                 (setf (s:session-layer reel)
                       (nth (- ks (char-code #\1)) '(:active :b1 :b2 :b3 :b4 :pw)))
                 (s:refresh-cached-counts reel))
                ((or (= ks (char-code #\d)) (= ks (char-code #\D)))
                 (setf (s:session-density reel)
                       (if (eq (s:session-density reel) :wide) :compact :wide))
                 (s:refresh-cached-counts reel))
                ((or (= ks (char-code #\m)) (= ks (char-code #\M)))
                 (setf (s:session-skin reel)
                       (if (eq (s:session-skin reel) :slate) :motif :slate)))
                (t (setf handled nil)))
            (error (e)
              (s::set-toast reel (format nil "Key err: ~a" e))))
          (if handled
              (progn (ui-invalidate v) t)
              (call-next-method)))
        (call-next-method))))

;;; ---------------------------------------------------------------------------
;;; Generix Application, Command & Live Session Poller Registration
;;; ---------------------------------------------------------------------------

(define-application deftape (:title "DEFTAPE · Portastudio 3240" :default-activity :dev)
  "Tape-first Common Lisp multitrack Portastudio workstation."
  (let* ((reel (s:open-reel :pipewire t))
         (v (make-instance 'portastudio-view :reel reel))
         (app (make-instance 'deftape-app :view v)))
    (setf (view-cell-w v) (max 6 (measure-text "M" :font :mono-small)))
    (ui-attach (ui-app-root app) v)
    app))

(defmethod win:app-window-closing :before ((app deftape-app) w)
  (declare (ignore w))
  (s:close-reel (view-reel (app-view app))))

(defun deftape-window (session)
  "Return the open DEFTAPE native window in SESSION, if any."
  (dolist (w (session:session-native-windows session))
    (when (and (win:native-window-live-p w)
               (typep (win:native-window-app w) 'deftape-app))
      (return w))))

(defun live-view (session)
  (let ((w (deftape-window session))
        (engine (session:session-engine session)))
    (when (and w
               (wm:surface-entry-active-p (win:window-entry w))
               (eq (wm:surface-entry-activity (win:window-entry w))
                   (wm:engine-active-activity engine)))
      (app-view (win:native-window-app w)))))

(defun moving-p (session)
  "Return T when DEFTAPE requires high-rate repainting (playing/recording/metering)."
  (ignore-errors
    (let ((v (live-view session)))
      (and v (s:session-moving-p (view-reel v))))))

(defun poll (session)
  "Session poller: pull atomic telemetry from C engine and repaint only on change."
  (ignore-errors
    (let ((v (live-view session)))
      (when (and v (s:poll-telemetry (view-reel v)))
        (ui-invalidate v)))))

(define-command open-deftape ((object presentation-object)) ()
  "Open the DEFTAPE Portastudio 3240 workstation."
  (declare (ignore object))
  (let* ((session session:*active-session*)
         (engine (session:session-engine session))
         (old (deftape-window session))
         (w (session:open-session-tool 'deftape :existing old)))
    (when (and w (not (eq w old)))
      (let ((entry (win:window-entry w)))
        (multiple-value-bind (x y width height)
            (wm::output-work-area engine (wm:engine-find-output engine (wm:surface-entry-output-id entry)))
          (let ((ww (min 1340 (- width 24)))
                (wh (min 760 (- height 20))))
            (wm:engine-set-floating engine (wm:surface-entry-id entry) t
                                    :width ww :height wh
                                    :x (+ x (floor (- width ww) 2))
                                    :y (+ y (floor (- height wh) 2)))))))
    w))

(session:register-session-poller :deftape 'poll)
(session:register-session-high-rate-hook :deftape 'moving-p)
