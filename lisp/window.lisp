;;;; DEFTAPE Portastudio 3240 — Generix Desktop Window & Studio-Hardware Zero-Alloc UI Renderer.

(defpackage #:deftape.generix
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:eng #:deftape.engine)
                    (#:s #:deftape.session)
                    (#:fnt #:deftape.fonts)
                    (#:spr #:deftape.sprites)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:wm #:generix.tier1))
  (:export #:open-deftape #:deftape-window #:moving-p))

(in-package #:deftape.generix)

;;; ---------------------------------------------------------------------------
;;; Color Palettes: Tascam 424 MkIII Anodized Slate (Default) & Generix Motif
;;; ---------------------------------------------------------------------------

(defconstant +slate-bg+        #x13171DFF)
(defconstant +slate-panel+     #x1E242DFF)
(defconstant +slate-strip+     #x262D38FF)
(defconstant +slate-strip-arm+ #x32252CFF)
(defconstant +slate-well+      #x0B0F14FF)
(defconstant +slate-vfd-well+  #x060C10FF)
(defconstant +slate-hi+        #x4A5668FF)
(defconstant +slate-lo+        #x0E1218FF)
(defconstant +slate-ink+       #xEAF1F9FF)
(defconstant +slate-dim+       #x8C9CB0FF)
(defconstant +slate-muted+     #x5E6E82FF)

(defconstant +vfd-cyan+        #x4EF2C8FF)
(defconstant +vfd-dim+         #x5A8D84FF)
(defconstant +accent-red+      #xE84448FF)
(defconstant +accent-red-hi+   #xFF7C80FF)
(defconstant +accent-red-lo+   #x7B191CFF)
(defconstant +accent-amber+    #xF0A340FF)
(defconstant +accent-amber-hi+ #xFFD086FF)
(defconstant +accent-amber-lo+ #x7D4D10FF)
(defconstant +accent-green+    #x38D982FF)
(defconstant +accent-green-hi+ #x86F4B8FF)
(defconstant +accent-green-lo+ #x146438FF)
(defconstant +accent-cyan+     #x4AC8F0FF)
(defconstant +accent-cyan-hi+  #x9AE6FFFF)
(defconstant +accent-cyan-lo+  #x165A74FF)
(defconstant +accent-blue+     #x56A4FFFF)
(defconstant +accent-blue-hi+  #x99C9FFFF)
(defconstant +accent-blue-lo+  #x1F497AFF)
(defconstant +white+           #xF2F6FAFF)
(defconstant +black+           #x0A0E13FF)

(defconstant +left-button+ 272)
(defconstant +right-button+ 273)

;; Pre-allocated FreeType font specs & layer tables (0 B per paint)
(defparameter +vfd-font+ '(:mono-bold . 24))
(defparameter +title-font+ '(:ui-bold . 14))
(defparameter +layer-ids+ #(:active :b1 :b2 :b3 :b4 :pw))
(defparameter +layer-labels+ #("" "A 1-8" "A 9-16" "ADAT 1" "ADAT 2" "PW"))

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
   (atlas :initarg :atlas :initform nil :accessor view-atlas)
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
;;; Zero-Alloc Studio Hardware Painting Helpers
;;; ---------------------------------------------------------------------------

(defun ui-txt (c text x y rgba &key (role :ui) (px 11) motif-p)
  "Draw TEXT using the TASCAM Portastudio font suite in SLATE mode, or Generix CADR in MOTIF mode."
  (if (and motif-p (not (eq role :vfd)))
      (canvas-draw-text c text x y rgba
                        :font (case role ((:brand :ui-bold) :ui-bold) (otherwise :ui-small)))
      (fnt:tascam-draw-text c text x y rgba :role role :px px)))

(defun ui-txt-w (c text &key (role :ui) (px 11) motif-p)
  (if (and motif-p (not (eq role :vfd)))
      (canvas-measure-text c text :font (case role ((:brand :ui-bold) :ui-bold) (otherwise :ui-small)))
      (fnt:tascam-measure-text c text :role role :px px)))

(defun draw-clipped-text (c text x y max-w rgba &key (role :ui) (px 11) motif-p)
  "Draw TEXT clipped cleanly to MAX-W pixels without allocating a substring."
  (if (and motif-p (not (eq role :vfd)))
      (let ((font (case role ((:brand :ui-bold) :ui-bold) (otherwise :ui-small))))
        (when (and (stringp text) (plusp max-w))
          (let ((len (length text)))
            (when (plusp len)
              (let ((end len))
                (loop while (and (> end 0)
                                 (> (canvas-measure-text c text :font font :start 0 :end end) max-w))
                      do (decf end))
                (when (> end 0)
                  (canvas-draw-text c text x y rgba :font font :start 0 :end end)))))))
      (fnt:tascam-draw-clipped-text c text x y max-w rgba :role role :px px)))

(defun active-bevel-pair (active-color hi lo)
  (cond
    ((eql active-color +accent-red+)   (values +accent-red-hi+ +accent-red-lo+))
    ((eql active-color +accent-amber+) (values +accent-amber-hi+ +accent-amber-lo+))
    ((eql active-color +accent-green+) (values +accent-green-hi+ +accent-green-lo+))
    ((eql active-color +accent-cyan+)  (values +accent-cyan-hi+ +accent-cyan-lo+))
    ((eql active-color +vfd-cyan+)     (values #xA6FBE4FF #x1A735CFF))
    ((eql active-color +accent-blue+)  (values +accent-blue-hi+ +accent-blue-lo+))
    (t (values hi lo))))

(defun light-accent-p (rgba)
  (or (eql rgba +accent-amber+)
      (eql rgba +accent-green+)
      (eql rgba +vfd-cyan+)
      (eql rgba +accent-cyan+)))

(defun paint-hw-btn (v c x y w h label active-color fg hi lo base kind
                     &optional (a1 0) (a2 0) &key (role :ui-bold) (px 11) led-color motif-p)
  "Draw a machined-bevel studio pushbutton with accurate centered label and optional LED pip."
  (let* ((fill (or active-color base))
         (ink (if active-color
                  (if (light-accent-p active-color) +black+ +white+)
                  fg)))
    (multiple-value-bind (bhi blo)
        (if active-color (active-bevel-pair active-color hi lo) (values hi lo))
      (canvas-fill-machined-bevel c x y w h fill bhi blo
                                  :bevel 1 :sunken-p (not (null active-color))
                                  :hairline-p t :sheen-p t))
    ;; Optional anti-aliased LED jewel on the left inside the keycap
    (let ((text-x0 x)
          (text-w w))
      (when (and led-color (>= w 48))
        (let ((atlas (view-atlas v))
              (pip-sz 8))
          (canvas-blit-rgba c (spr:led-pip-sprite atlas led-color)
                            spr:+pip-size+ spr:+pip-size+
                            (+ x 5) (+ y (floor (- h pip-sz) 2)) pip-sz pip-sz :linear-p t)
          (incf text-x0 11)
          (decf text-w 11)))
      (let* ((tw (ui-txt-w c label :role role :px px :motif-p motif-p))
             (tx (+ text-x0 (max 3 (floor (- text-w tw) 2))))
             (ty (+ y (max 2 (floor (- h (+ px 2)) 2)))))
        (draw-clipped-text c label tx ty (- text-w 4) ink :role role :px px :motif-p motif-p)))
    (push-hit v x y w h kind a1 a2)))

(defun paint-transport-key (v c x y w h glyph-kind active-color hi lo base kind)
  "Draw a chunky machined hardware transport key with an anti-aliased SDF icon."
  (let* ((atlas (view-atlas v))
         (fill (or active-color base))
         (tone (cond
                 (active-color (if (light-accent-p active-color) :dark :light))
                 ((eq glyph-kind :rec) :red)
                 (t :light))))
    (multiple-value-bind (bhi blo)
        (if active-color (active-bevel-pair active-color hi lo) (values hi lo))
      (canvas-fill-machined-bevel c x y w h fill bhi blo
                                  :bevel 2 :sunken-p (not (null active-color))
                                  :hairline-p t :sheen-p t))
    ;; Subtle recessed top indicator bar on active transport key
    (when active-color
      (canvas-fill-rect c (+ x 6) (+ y 3) (max 4 (- w 12)) 2
                        (if (light-accent-p active-color) #x101814AA #xFFFFFFAA)))
    (let* ((gw 20)
           (gh 14)
           (gx (+ x (floor (- w gw) 2)))
           (gy (+ y (floor (- h gh) 2) (if active-color 1 0))))
      (canvas-blit-rgba c (spr:transport-glyph-sprite atlas glyph-kind tone)
                        spr:+glyph-w+ spr:+glyph-h+ gx gy gw gh :linear-p t))
    (push-hit v x y w h kind 0 0)))

(defun paint-knob (v c cx cy size val knob-kind ink label hit-kind idx &optional motif-p)
  "Blit a 2x supersampled anti-aliased rotary knob sprite with crisp silkscreen label."
  (let* ((atlas (view-atlas v))
         (half (floor size 2))
         (kx (- cx half))
         (ky (- cy half)))
    (canvas-blit-rgba c (spr:knob-sprite atlas knob-kind val)
                      spr:+knob-tex-size+ spr:+knob-tex-size+
                      kx ky size size :linear-p t)
    (let* ((tw (ui-txt-w c label :role :ui-bold :px 10 :motif-p motif-p))
           (lx (- cx (floor tw 2)))
           (ly (+ ky size 1)))
      (ui-txt c label lx ly ink :role :ui-bold :px 10 :motif-p motif-p))
    (push-hit v (- kx 2) (- ky 2) (+ size 4) (+ size 15) hit-kind idx)))

(defun paint-led-meter (c x y w h level peak-hold)
  "Draw a studio-grade 18-segment recessed LED peak/RMS bargraph meter (0 B allocation)."
  (canvas-fill-rect c x y w h +black+)
  (canvas-stroke-rect c x y w h 1 #x232D3AFF)
  (let* ((segs 18)
         (inner-h (max 18 (- h 4)))
         (step (max 2 (floor inner-h segs)))
         (seg-h (max 1 (1- step)))
         (lit (round (* (min 1.0f0 (max 0.0f0 level)) segs)))
         (pseg (min (1- segs) (floor (* (min 1.0f0 (max 0.0f0 peak-hold)) segs))))
         (bar-w (max 1 (- w 4))))
    (dotimes (s segs)
      (let* ((sy (- (+ y h -2) (* (1+ s) step)))
             (on-p (or (< s lit) (and (> peak-hold 0.04f0) (= s pseg))))
             (col (cond
                    ((>= s 15) (if on-p +accent-red+   #x2B1418FF))
                    ((>= s 11) (if on-p +accent-amber+ #x2B2111FF))
                    (t         (if on-p +accent-green+ #x13241CFF)))))
        (when (>= sy (+ y 2))
          (canvas-fill-rect c (+ x 2) sy bar-w seg-h col)
          ;; Subtle bright phosphor core on lit LEDs
          (when (and on-p (>= bar-w 4) (>= seg-h 2))
            (canvas-fill-rect c (+ x 3) sy (- bar-w 2) 1
                              (cond ((>= s 15) #xFF9BA0FF)
                                    ((>= s 11) #xFFE09EFF)
                                    (t         #x9AF8C6FF)))))))))

(defun paint-fader (v c x y w h gain master-p motif-p kind idx)
  "Draw a studio console fader with silkscreen dB graduation ladder, recessed machined
track, and sculpted concave brushed-metal (or crimson Master) fader cap sprite."
  (let* ((atlas (view-atlas v))
         (cap-w (min 28 (max 22 w)))
         (cap-h 22)
         (datum-off (round (* 0.41f0 cap-h)))
         (slot-x (+ x (floor w 2) -2))
         (travel (max 1 (- h cap-h 4)))
         (cap-y (+ y 2 (round (* (- 1.0f0 (min 1.0f0 (max 0.0f0 gain))) travel))))
         (cap-x (+ x (floor (- w cap-w) 2)))
         (tick-col (if motif-p #x4D5B69FF #x526174FF))
         (unity-col (if motif-p #x1B6D62FF +vfd-cyan+)))
    ;; Silkscreen dB graduation ticks aligned to exact cap datum hairline
    (dolist (frac '(0.0f0 0.125f0 0.25f0 0.375f0 0.50f0 0.625f0 0.75f0 0.875f0 1.0f0))
      (let* ((ty (+ y 2 datum-off (round (* frac travel))))
             (unity-p (< (abs (- frac 0.25f0)) 0.01f0))
             (major-p (or unity-p (< (abs (- frac 0.0f0)) 0.01f0)
                          (< (abs (- frac 0.50f0)) 0.01f0)
                          (< (abs (- frac 1.0f0)) 0.01f0)))
             (tw (if unity-p 7 (if major-p 5 3)))
             (col (if unity-p unity-col tick-col)))
        (canvas-fill-rect c (- slot-x tw 2) ty tw (if unity-p 2 1) col)
        (canvas-fill-rect c (+ slot-x 6) ty tw (if unity-p 2 1) col)))
    ;; Machined recessed fader slot (dark channel + subtle right catch-light)
    (canvas-fill-rect c (1- slot-x) (+ y 4) 6 (max 4 (- h 8)) #x06090DFF)
    (canvas-fill-rect c slot-x (+ y 5) 4 (max 2 (- h 10)) #x0B1016FF)
    (canvas-fill-rect c (+ slot-x 4) (+ y 5) 1 (max 2 (- h 10)) #x333F4EFF)
    ;; Sculpted concave fader cap sprite with soft cast shadow
    (canvas-blit-rgba c (spr:fader-cap-sprite atlas master-p)
                      spr:+fader-cap-w+ spr:+fader-cap-h+
                      cap-x cap-y cap-w cap-h :linear-p t)
    (push-hit v x y w h kind idx h)))

(defun paint-reels (v c x y w h angle playing-p recording-p)
  "Draw the smoked-glass Portastudio cassette deck bay with supersampled spinning
brushed-aluminum NAB reels, steel tape guides, and 3-head assembly."
  (let* ((atlas (view-atlas v))
         (reel-sz (min (- h 16) (floor (* w 30) 100) 76))
         (rx1 (+ x (floor (* w 28) 100) (- (floor reel-sz 2))))
         (rx2 (+ x (floor (* w 72) 100) (- (floor reel-sz 2))))
         (ry  (+ y (floor (- h reel-sz) 2) -1))
         (cy-bot (+ y h -12)))
    ;; Recessed smoked acrylic bay
    (canvas-fill-machined-bevel c x y w h +slate-well+ #x3B4758FF #x06080BFF
                                :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
    ;; Subtle upper smoked-glass reflection sheen
    (canvas-fill-rect c (+ x 3) (+ y 3) (- w 6) 10 #x17202BFF)
    (canvas-fill-rect c (+ x 3) (+ y 13) (- w 6) 1 #x233040FF)
    ;; Subtle deck well backing plate
    (canvas-fill-rect c (+ x 14) (+ y h -22) (- w 28) 18 #x11171FFF)
    (canvas-draw-groove c (+ x 14) (+ y h -22) (- w 28) :hi-rgba #x2A3544FF :lo-rgba #x070A0EFF)

    ;; Magnetic tape path from left reel -> rollers -> headblock -> right reel
    (let ((gx1 (+ x (floor (* w 33) 100)))
          (gx2 (+ x (floor (* w 67) 100)))
          (tape-col #x7A5A3EFF))
      (canvas-draw-line c (+ rx1 (floor reel-sz 3)) (+ ry (- reel-sz 12)) gx1 cy-bot tape-col :thickness 2)
      (canvas-draw-line c gx1 cy-bot gx2 cy-bot tape-col :thickness 2)
      (canvas-draw-line c gx2 cy-bot (+ rx2 (floor (* reel-sz 2) 3)) (+ ry (- reel-sz 12)) tape-col :thickness 2)
      ;; Stainless tape guide rollers (anti-aliased pip sprites)
      (canvas-blit-rgba c (spr:screw-sprite atlas) spr:+screw-size+ spr:+screw-size+
                        (- gx1 5) (- cy-bot 5) 10 10 :linear-p t)
      (canvas-blit-rgba c (spr:screw-sprite atlas) spr:+screw-size+ spr:+screw-size+
                        (- gx2 5) (- cy-bot 5) 10 10 :linear-p t))

    ;; Machined 3-head assembly (Erase / Rec / Play)
    (let* ((hw 44)
           (hx (+ x (floor (- w hw) 2)))
           (hy (+ y h -18)))
      (canvas-fill-machined-bevel c hx hy hw 13 #x313C4BFF #x637388FF #x12171EFF
                                  :bevel 1 :hairline-p t :sheen-p t)
      ;; Head gap slits
      (canvas-fill-rect c (+ hx 9) (+ hy 4) 2 5 #x11161DFF)
      (canvas-fill-rect c (+ hx 21) (+ hy 4) 2 5 #x11161DFF)
      (canvas-fill-rect c (+ hx 33) (+ hy 4) 2 5 #x11161DFF)
      ;; Record/Play head tally jewel
      (when (or recording-p playing-p)
        (canvas-blit-rgba c (spr:led-pip-sprite atlas (if recording-p :red :green))
                          spr:+pip-size+ spr:+pip-size+
                          (+ hx 17) (- hy 7) 10 10 :linear-p t)))

    ;; Twin 2x supersampled brushed-aluminum NAB tape reels
    (let ((sprite (spr:reel-sprite atlas angle recording-p)))
      (canvas-blit-rgba c sprite spr:+reel-tex-size+ spr:+reel-tex-size+
                        rx1 ry reel-sz reel-sz :linear-p t)
      (canvas-blit-rgba c sprite spr:+reel-tex-size+ spr:+reel-tex-size+
                        rx2 ry reel-sz reel-sz :linear-p t))

    ;; Sleek tally badge with glowing LED jewel in top-left corner
    (let* ((pill-w 54)
           (pill-h 17)
           (px (+ x 7))
           (py (+ y 6))
           (pip-col (cond (recording-p :red) (playing-p :green) (t :off)))
           (txt-col (cond (recording-p +accent-red-hi+) (playing-p +accent-green-hi+) (t +slate-dim+)))
           (txt (cond (recording-p "REC") (playing-p "PLAY") (t "STOP"))))
      (canvas-fill-rect c px py pill-w pill-h #x0F151DFF)
      (canvas-stroke-rect c px py pill-w pill-h 1 (cond (recording-p #x6A2024FF)
                                                        (playing-p #x1D5C3BFF)
                                                        (t #x2A3544FF)))
      (canvas-blit-rgba c (spr:led-pip-sprite atlas pip-col) spr:+pip-size+ spr:+pip-size+
                        (+ px 4) (+ py 4) 9 9 :linear-p t)
      (ui-txt c txt (+ px 16) (+ py 3) txt-col :role :ui-bold :px 10))))

;;; ---------------------------------------------------------------------------
;;; Zone A: Permanent 36-Channel Top Tape Bridge
;;; ---------------------------------------------------------------------------

(defun paint-tape-bridge (v c x y w h reel)
  (let* ((atlas (view-atlas v))
         (leg-w 114)
         (bx (+ x leg-w 6))
         (bw (max 200 (- w leg-w 12)))
         (tracks (s:session-tracks reel))
         (layer (s:session-layer reel))
         (compact (eq (s:session-density reel) :compact)))
    (canvas-fill-machined-bevel c x y w h +slate-well+ #x3B4758FF #x070A0EFF
                                :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
    ;; Left legend block
    (canvas-fill-rect c (+ x 2) (+ y 2) (- leg-w 2) (- h 4) #x111720FF)
    (canvas-draw-groove c (+ x leg-w) (+ y 4) (- h 8) :orientation :vertical
                        :hi-rgba #x2D3949FF :lo-rgba #x070A0EFF)
    (ui-txt c "TAPE BRIDGE" (+ x 8) (+ y 7) +vfd-cyan+ :role :brand :px 9)
    (ui-txt c "36 CH OVERVIEW" (+ x 8) (+ y 23) +slate-dim+ :role :ui-bold :px 10)
    (ui-txt c "Click bank to jump" (+ x 8) (+ y 37) +slate-muted+ :role :ui :px 10)
    ;; Anti-aliased ARM LED legend + VIEW indicator
    (canvas-blit-rgba c (spr:led-pip-sprite atlas :red) spr:+pip-size+ spr:+pip-size+
                      (+ x 8) (+ y h -17) 9 9 :linear-p t)
    (ui-txt c "ARM" (+ x 19) (+ y h -18) +accent-red-hi+ :role :ui-bold :px 10)
    (canvas-fill-rect c (+ x 54) (+ y h -14) 8 3 +vfd-cyan+)
    (ui-txt c "VIEW" (+ x 65) (+ y h -18) +vfd-cyan+ :role :ui-bold :px 10)

    ;; 5 Bank Frames: Analog 1-8, 9-16, ADAT 1, ADAT 2, PW Apps (36 total)
    (let* ((gap 6)
           (avail (- bw (* gap 4)))
           (gx bx))
      (dolist (spec '((:b1 "ANALOG 1-8"  0  8 #x6CB4FFFF)
                      (:b2 "ANALOG 9-16" 8  8 #x6CB4FFFF)
                      (:b3 "ADAT 1"     16  8 #xF2AE52FF)
                      (:b4 "ADAT 2"     24  8 #xF2AE52FF)
                      (:pw "PW APPS"    32  4 #x4AE290FF)))
        (let* ((bid (first spec))
               (blbl (second spec))
               (start (third spec))
               (cnt (fourth spec))
               (bcol (fifth spec))
               (gw (max 44 (floor (* avail cnt) 36)))
               (active-bank (or (eq layer bid)
                                (and compact (or (and (eq layer :b1) (eq bid :b2))
                                                 (and (eq layer :b3) (eq bid :b4)))))))
          ;; Bank chassis & subtle header bar
          (canvas-fill-rect c gx (+ y 4) gw (- h 8) (if active-bank #x13242AFF #x10151DFF))
          (canvas-fill-rect c (+ gx 1) (+ y 5) (- gw 2) 14 (if active-bank #x1B333AFF #x171E28FF))
          (canvas-stroke-rect c gx (+ y 4) gw (- h 8) 1 (if active-bank +vfd-cyan+ #x283444FF))
          (draw-clipped-text c blbl (+ gx 5) (+ y 6) (- gw 8)
                             (if active-bank +vfd-cyan+ bcol) :role :ui-bold :px 10)

          (let ((cw (max 4 (floor (- gw 8) cnt)))
                (bar-top (+ y 24))
                (bar-h (max 16 (- h 40))))
            (dotimes (k cnt)
              (let* ((idx (+ start k))
                     (tr (svref tracks idx))
                     (head (if (and (> idx 0) (s:track-state-stereo-head-p (svref tracks (1- idx))))
                               (svref tracks (1- idx))
                               tr))
                     (cx (+ gx 4 (* k cw)))
                     (bar-w (max 3 (- cw 2)))
                     (vis (s:channel-visible-p reel idx))
                     (pk (s:track-state-peak tr))
                     (lit (round (* (min 1.0f0 pk) bar-h))))
                ;; Clip latch LED at top
                (canvas-fill-rect c cx (+ y 20) bar-w 3
                                  (if (s:track-state-clipped-p tr) +accent-red+ #x212B38FF))
                ;; Peak meter well
                (canvas-fill-rect c cx bar-top bar-w bar-h (if vis #x17262EFF #x0C1118FF))
                (canvas-stroke-rect c cx bar-top bar-w bar-h 1 #x1C2633FF)
                (when (> lit 0)
                  (let ((mcol (cond ((> pk 0.88f0) +accent-red+)
                                    ((> pk 0.65f0) +accent-amber+)
                                    (t +accent-green+))))
                    (canvas-fill-rect c (+ cx 1) (+ bar-top (- bar-h lit))
                                      (max 1 (- bar-w 2)) lit mcol)))
                ;; Stereo-link underline bracket
                (when (and (s:track-state-stereo-head-p tr) (< (1+ k) cnt))
                  (canvas-fill-rect c cx (+ bar-top bar-h 1) (+ cw bar-w) 1 +accent-cyan+))
                ;; Armed anti-aliased LED jewel
                (when (s:track-state-armed-p head)
                  (canvas-blit-rgba c (spr:led-pip-sprite atlas :red) spr:+pip-size+ spr:+pip-size+
                                    (+ cx (floor (- bar-w 7) 2)) (+ y h -15) 7 7 :linear-p t))
                ;; Active-on-faders cyan bar
                (when vis
                  (canvas-fill-rect c cx (+ y h -7) bar-w 2 +vfd-cyan+))
                (push-hit v cx (+ y 4) cw (- h 8) :bridge-ch idx))))
          (incf gx (+ gw gap)))))))

;;; ---------------------------------------------------------------------------
;;; Zone B Left: Smart Layer Bar + Portastudio Channel Strips
;;; ---------------------------------------------------------------------------

(defun paint-channel-strip (v c x y w h reel idx compact-p motif-p chrome-ramp)
  (let* ((atlas (view-atlas v))
         (tracks (s:session-tracks reel))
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
         (btn-base (if motif-p #x8C9CA9FF #x2C3543FF)))
    ;; Machined strip chassis
    (canvas-fill-machined-bevel c x y w h bg hi lo
                                :bevel 1 :hairline-p t :sheen-p t
                                :accent-top-rgba (cond (armed +accent-red+)
                                                       (st-p +accent-cyan+)
                                                       (t nil)))
    (when flash-p
      (canvas-stroke-rect c x y w h 2 +vfd-cyan+))

    ;; Row 1: Channel number badge + ST/M stereo-link toggle
    (let ((ry (+ y 7)))
      (let* ((num-txt (if st-p (s:track-state-stereo-num-text tr) (s:track-state-num-text tr)))
             (num-w (if st-p 42 26)))
        (canvas-fill-rect c (+ x 5) ry num-w 16 +slate-well+)
        (canvas-stroke-rect c (+ x 5) ry num-w 16 1 (if st-p #x235264FF #x303C4CFF))
        (ui-txt c num-txt (+ x 9) (+ ry 2)
                (if st-p +accent-cyan+ +accent-amber+) :role :ui-bold :px 11 :motif-p motif-p))
      (when (and (evenp idx) (< (1+ idx) eng:+max-tracks+))
        (paint-hw-btn v c (+ x w -28) ry 23 16 (if st-p "ST" "M")
                      (when st-p +accent-cyan+) ink hi lo btn-base :stereo-link idx 0
                      :role :ui-bold :px 10 :motif-p motif-p))

      ;; Row 2: Track name in clean geometric studio silkscreen
      (incf ry 20)
      (draw-clipped-text c (s:track-state-name tr) (+ x 6) ry (- w 12) ink :role :ui-bold :px 13 :motif-p motif-p)

      ;; Row 3: Clickable PipeWire / 16Rig Source Jack Pill with colored status pip
      (incf ry 18)
      (let* ((sk (s:track-state-source-kind tr))
             (sbg (cond ((= sk eng:+src-pw-app+) #x0E231BFF)
                        ((= sk eng:+src-hw-adat+) #x251C10FF)
                        ((= sk eng:+src-hw-analog+) #x13202EFF)
                        (t #x10151DFF)))
             (sfg (cond ((= sk eng:+src-pw-app+) +accent-green-hi+)
                        ((= sk eng:+src-hw-adat+) +accent-amber-hi+)
                        ((= sk eng:+src-none+) +slate-muted+)
                        (t #x9AC8F4FF)))
             (pip-col (cond ((= sk eng:+src-pw-app+) :green)
                            ((= sk eng:+src-hw-adat+) :amber)
                            ((= sk eng:+src-hw-analog+) :cyan)
                            (t :off))))
        (canvas-fill-rect c (+ x 5) ry (- w 10) 18 sbg)
        (canvas-stroke-rect c (+ x 5) ry (- w 10) 18 1 #x303D4FFF)
        (canvas-blit-rgba c (spr:led-pip-sprite atlas pip-col) spr:+pip-size+ spr:+pip-size+
                          (+ x 8) (+ ry 5) 8 8 :linear-p t)
        (draw-clipped-text c (s:track-state-source-label tr) (+ x 18) (+ ry 3) (- w 26) sfg
                           :role :ui :px 10 :motif-p motif-p)
        (push-hit v (+ x 5) ry (- w 10) 18 :cycle-src idx))

      ;; Subtle etched divider groove above rotary pots
      (incf ry 22)
      (canvas-draw-groove c (+ x 5) ry (- w 10) :hi-rgba #x3D495AFF :lo-rgba #x131820FF)
      (incf ry 5)

      ;; Row 4: Supersampled Anti-Aliased Rotary Knobs (TRIM crimson + PAN/BAL ivory)
      (if compact-p
          (let ((cx (+ x (floor w 2)))
                (ksz 28))
            (paint-knob v c cx (+ ry 14) ksz (s:track-state-trim tr) :trim dim "TRM" :knob-trim idx motif-p)
            (incf ry 42)
            (paint-knob v c cx (+ ry 14) ksz (* 0.5f0 (+ 1.0f0 (s:track-state-pan tr))) :pan dim
                        (if st-p "BAL" "PAN") :knob-pan idx motif-p)
            (incf ry 42))
          (let* ((ksz (min 36 (max 28 (floor (- w 14) 2))))
                 (k1 (+ x (floor w 4) 3))
                 (k2 (+ x (floor (* 3 w) 4) -3)))
            (paint-knob v c k1 (+ ry (floor ksz 2)) ksz (s:track-state-trim tr) :trim dim "TRIM" :knob-trim idx motif-p)
            (paint-knob v c k2 (+ ry (floor ksz 2)) ksz (* 0.5f0 (+ 1.0f0 (s:track-state-pan tr))) :pan dim
                        (if st-p "BAL" "PAN") :knob-pan idx motif-p)
            (incf ry (+ ksz 18))))

      ;; Row 5: Machined Tactile Switches (ARM / MON / M / S)
      (let* ((bw (floor (- w 13) 2))
             (bh 21)
             (x1 (+ x 5))
             (x2 (+ x1 bw 3)))
        (paint-hw-btn v c x1 ry bw bh "ARM" (when armed +accent-red+) ink hi lo btn-base :arm idx 0
                      :role :ui-bold :px 10 :led-color (if armed :red :off) :motif-p motif-p)
        (paint-hw-btn v c x2 ry bw bh "MON" (when (s:track-state-mon-p tr) +accent-cyan+) ink hi lo btn-base :mon idx 0
                      :role :ui-bold :px 10 :led-color (if (s:track-state-mon-p tr) :cyan :off) :motif-p motif-p)
        (incf ry (+ bh 4))
        (paint-hw-btn v c x1 ry bw bh "M" (when (s:track-state-mute-p tr) +accent-amber+) ink hi lo btn-base :mute idx 0
                      :role :ui-bold :px 10 :motif-p motif-p)
        (paint-hw-btn v c x2 ry bw bh "S" (when (s:track-state-solo-p tr) +accent-green+) ink hi lo btn-base :solo idx 0
                      :role :ui-bold :px 10 :motif-p motif-p)
        (incf ry (+ bh 7)))

      ;; Etched divider above fader bay
      (canvas-draw-groove c (+ x 5) ry (- w 10) :hi-rgba #x3D495AFF :lo-rgba #x131820FF)
      (incf ry 6)

      ;; Row 6: Sculpted Concave Fader + Studio LED Bargraph Meter + Recessed dB Readout
      (let* ((db-h 20)
             (fader-h (max 64 (- (+ y h) ry db-h 5)))
             (mw (if st-p 8 11))
             (meter-total (if st-p (+ (* 2 mw) 2) mw))
             (fw 28)
             (group-w (+ fw 8 meter-total))
             (fx (+ x (max 6 (floor (- w group-w) 2))))
             (mx (+ fx fw 8)))
        (paint-fader v c fx ry fw fader-h (s:track-state-gain tr) nil motif-p :fader idx)
        (paint-led-meter c mx ry mw fader-h (s:track-state-peak tr) (s:track-state-peak-hold tr))
        (when mate
          (paint-led-meter c (+ mx mw 2) ry mw fader-h (s:track-state-peak mate) (s:track-state-peak-hold mate)))
        ;; Recessed dB readout pill
        (let* ((db (s:track-state-db-text tr))
               (dby (+ ry fader-h 4))
               (tw (canvas-measure-text c db :font :mono-small))
               (tx (+ x (max 4 (floor (- w tw) 2)))))
          (canvas-fill-rect c (+ x 6) dby (- w 12) 15 #x131820FF)
          (canvas-stroke-rect c (+ x 6) dby (- w 12) 15 1 #x2A3545FF)
          (canvas-draw-text c db tx (+ dby 2) dim :font :mono-small))))))

;;; ---------------------------------------------------------------------------
;;; Zone B Right: Transport, VFD Counter, Locators, Takes & Master Bay
;;; ---------------------------------------------------------------------------

(defun paint-transport-bay (v c x y w h reel motif-p chrome-ramp)
  (let* ((atlas (view-atlas v))
         (e (s:session-engine reel))
         (playing (and e (eng:engine-playing-p e)))
         (recording (and e (eng:engine-recording-p e)))
         (bg (if motif-p (bevel-ramp-base chrome-ramp) +slate-panel+))
         (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
         (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
         (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
         (dim (if motif-p #x24303AFF +slate-dim+))
         (btn-base (if motif-p #x8C9CA9FF #x2B3442FF))
         (ix (+ x 10))
         (iw (- w 20))
         (cy (+ y 9)))
    ;; Machined transport chassis with corner faceplate screws
    (canvas-fill-machined-bevel c x y w h bg hi lo :bevel 1 :hairline-p t :sheen-p t)
    (let ((scr (spr:screw-sprite atlas)))
      (canvas-blit-rgba c scr spr:+screw-size+ spr:+screw-size+ (+ x 4) (+ y 4) 8 8 :linear-p t)
      (canvas-blit-rgba c scr spr:+screw-size+ spr:+screw-size+ (+ x w -12) (+ y 4) 8 8 :linear-p t)
      (canvas-blit-rgba c scr spr:+screw-size+ spr:+screw-size+ (+ x 4) (+ y h -12) 8 8 :linear-p t)
      (canvas-blit-rgba c scr spr:+screw-size+ spr:+screw-size+ (+ x w -12) (+ y h -12) 8 8 :linear-p t))

    ;; Header Silkscreen (TASCAM Michroma Eurostile Badge) + Armed Tally Pip
    (ui-txt c "PORTASTUDIO 3240" (+ ix 6) (- cy 1) (if motif-p ink +vfd-cyan+) :role :brand :px 11 :motif-p motif-p)
    (let* ((atxt (s:session-armed-text reel))
           (aw (ui-txt-w c atxt :role :ui-bold :px 10 :motif-p motif-p))
           (ax (+ ix iw -4 (- aw)))
           (any-armed (plusp (s::session-last-armed-count reel))))
      (canvas-blit-rgba c (spr:led-pip-sprite atlas (if any-armed :red :off))
                        spr:+pip-size+ spr:+pip-size+ (- ax 12) (+ cy 2) 9 9 :linear-p t)
      (ui-txt c atxt ax (+ cy 1) (if any-armed +accent-red-hi+ dim) :role :ui-bold :px 10 :motif-p motif-p))
    (incf cy 21)

    ;; Smoked-Glass Spinning Tape Reels Window
    (paint-reels v c ix cy iw 92 (s:session-reel-angle reel) playing recording)
    (incf cy 98)

    ;; Vacuum Fluorescent Display (VFD) Tape Counter (Authentic 7-segment DSEG7 + ghost segments!)
    (canvas-fill-machined-bevel c ix cy iw 48 +slate-vfd-well+ #x3B4758FF #x04070AFF
                                :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
    ;; Subtle glass specular highlight across upper edge of VFD
    (canvas-fill-rect c (+ ix 3) (+ cy 3) (- iw 6) 8 #x0D1920FF)
    ;; Faint unlit phosphor ghost segments behind glowing active VFD digits
    (ui-txt c "88:88:88.8" (+ ix 11) (+ cy 12)
            (if recording #x2A1015FF #x0E2429FF) :role :vfd :px 21)
    (ui-txt c (s:session-vfd-text reel) (+ ix 11) (+ cy 12)
            (if recording +accent-red-hi+ +vfd-cyan+) :role :vfd :px 21)
    (let ((tk (s:active-take reel)))
      (when tk
        (let* ((lbl (s:take-entry-label tk))
               (lw (ui-txt-w c lbl :role :ui-bold :px 10))
               (px (+ ix iw -9 (- lw) -10)))
          (canvas-fill-rect c px (+ cy 7) (+ lw 10) 15 #x132229FF)
          (canvas-stroke-rect c px (+ cy 7) (+ lw 10) 15 1 #x23444EFF)
          (ui-txt c lbl (+ px 5) (+ cy 9) +accent-amber-hi+ :role :ui-bold :px 10))))
    (let* ((fmt "48kHz · 32f")
           (fw (ui-txt-w c fmt :role :ui :px 10)))
      (ui-txt c fmt (+ ix iw -9 (- fw)) (+ cy 29) +vfd-dim+ :role :ui :px 10))
    (incf cy 54)

    ;; Locators (MEMO 1 / MEMO 2)
    (let* ((half (floor (- iw 6) 2))
           (go-w (- half 34)))
      (paint-hw-btn v c ix cy go-w 21 "MEMO 1" nil ink hi lo btn-base :goto-memo 1 0
                    :role :ui-bold :px 10 :motif-p motif-p)
      (paint-hw-btn v c (+ ix go-w 2) cy 32 21 "SET" nil dim hi lo btn-base :set-memo 1 0
                    :role :ui-bold :px 10 :motif-p motif-p)
      (paint-hw-btn v c (+ ix half 6) cy go-w 21 "MEMO 2" nil ink hi lo btn-base :goto-memo 2 0
                    :role :ui-bold :px 10 :motif-p motif-p)
      (paint-hw-btn v c (+ ix half 6 go-w 2) cy 32 21 "SET" nil dim hi lo btn-base :set-memo 2 0
                    :role :ui-bold :px 10 :motif-p motif-p))
    (incf cy 27)

    ;; Chunky Tactile Transport Deck with Anti-Aliased Vector Icons
    (let* ((tw (floor (- iw 16) 5))
           (th 32)
           (tx ix))
      (paint-transport-key v c tx cy tw th :rtz nil hi lo btn-base :rtz)
      (incf tx (+ tw 4))
      (paint-transport-key v c tx cy tw th :rew nil hi lo btn-base :rew)
      (incf tx (+ tw 4))
      (paint-transport-key v c tx cy tw th :stop (unless playing +accent-amber+) hi lo btn-base :stop)
      (incf tx (+ tw 4))
      (paint-transport-key v c tx cy tw th :play (when playing +accent-green+) hi lo btn-base :play)
      (incf tx (+ tw 4))
      (paint-transport-key v c tx cy (- (+ ix iw) tx) th :rec (when recording +accent-red+) hi lo btn-base :rec))
    (incf cy 40)

    ;; Etched Divider
    (canvas-draw-groove c ix cy iw :hi-rgba #x3D495AFF :lo-rgba #x0F141BFF)
    (incf cy 7)

    ;; Full-Take Reel Shelf
    (ui-txt c "FULL-TAKE REELS" ix (+ cy 2) dim :role :brand :px 9 :motif-p motif-p)
    (paint-hw-btn v c (+ ix iw -90) (- cy 1) 43 19 "STAR"
                  (when (and (s:active-take reel) (s:take-entry-starred-p (s:active-take reel))) +accent-amber+)
                  ink hi lo btn-base :star-take 0 0 :role :ui-bold :px 10 :motif-p motif-p)
    (paint-hw-btn v c (+ ix iw -43) (- cy 1) 43 19 "+NEW" nil +accent-green-hi+ hi lo btn-base :new-take 0 0
                  :role :ui-bold :px 10 :motif-p motif-p)
    (incf cy 23)
    (let ((tx ix)
          (row-y cy)
          (active-id (s:session-active-take-id reel)))
      (dolist (tk (s:session-takes reel))
        (let* ((lbl (s:take-entry-label tk))
               (act (= (s:take-entry-id tk) active-id))
               (star-p (s:take-entry-starred-p tk))
               (tw (ui-txt-w c lbl :role :ui-bold :px 10 :motif-p motif-p))
               (chip-w (+ 16 tw (if star-p 12 0))))
          (when (> (+ tx chip-w) (+ ix iw))
            (setf tx ix)
            (incf row-y 23))
          (when (< row-y (+ cy 48))
            (paint-hw-btn v c tx row-y chip-w 20 lbl
                          (when act +accent-amber+)
                          ink hi lo btn-base :select-take (s:take-entry-id tk) 0
                          :role :ui-bold :px 10 :motif-p motif-p)
            (when star-p
              (canvas-blit-rgba c (spr:star-sprite atlas act) spr:+pip-size+ spr:+pip-size+
                                (+ tx chip-w -14) (+ row-y 5) 10 10 :linear-p t))
            (incf tx (+ chip-w 4)))))
      (setf cy (+ row-y 26)))

    ;; Master Fader + Dual L/R Studio Meters + Monitor/Rig Status
    (let ((rem-h (max 98 (- (+ y h) cy 10))))
      (canvas-draw-groove c ix cy iw :hi-rgba #x3D495AFF :lo-rgba #x0F141BFF)
      (incf cy 7)
      (decf rem-h 7)
      ;; Left column: Crimson Master fader + Dual L/R meters
      (let ((fader-h (max 56 (- rem-h 36))))
        (ui-txt c "MASTER" (+ ix 1) cy dim :role :brand :px 9 :motif-p motif-p)
        (paint-fader v c ix (+ cy 16) 28 fader-h (s:session-master-gain reel) t motif-p :master-fader 0)
        (paint-led-meter c (+ ix 33) (+ cy 16) 10 fader-h (s:session-master-peak-l reel) (s:session-master-peak-l reel))
        (paint-led-meter c (+ ix 45) (+ cy 16) 10 fader-h (s:session-master-peak-r reel) (s:session-master-peak-r reel))
        (canvas-fill-rect c ix (+ cy 19 fader-h) 55 15 #x11161EFF)
        (canvas-stroke-rect c ix (+ cy 19 fader-h) 55 15 1 #x283444FF)
        (let* ((mdb (s:session-master-db-text reel))
               (mw (canvas-measure-text c mdb :font :mono-small)))
          (canvas-draw-text c mdb (+ ix (max 2 (floor (- 55 mw) 2))) (+ cy 21 fader-h) dim :font :mono-small)))

      ;; Right column: DIM/MONO + Output Sink + Engine Status + Utility Keys
      (let* ((rx (+ ix 64))
             (rw (- iw 64))
             (bw (floor (- rw 4) 2)))
        (paint-hw-btn v c rx cy bw 21 "DIM -18" (when (s:session-master-dim-p reel) +accent-amber+)
                      ink hi lo btn-base :master-dim 0 0 :role :ui-bold :px 10 :motif-p motif-p)
        (paint-hw-btn v c (+ rx bw 4) cy (- rw bw 4) 21 "MONO" (when (s:session-master-mono-p reel) +accent-blue+)
                      ink hi lo btn-base :master-mono 0 0 :role :ui-bold :px 10 :motif-p motif-p)

        ;; Clickable Output Sink selector with green status jewel
        (canvas-fill-machined-bevel c rx (+ cy 26) rw 22 +slate-well+ #x3B4758FF #x070A0EFF
                                    :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
        (canvas-blit-rgba c (spr:led-pip-sprite atlas :green) spr:+pip-size+ spr:+pip-size+
                          (+ rx 5) (+ cy 33) 8 8 :linear-p t)
        (draw-clipped-text c (s:session-sink-line reel) (+ rx 16) (+ cy 31) (- rw 24) +accent-green-hi+
                           :role :ui :px 10 :motif-p motif-p)
        (push-hit v rx (+ cy 26) rw 22 :cycle-sink)

        ;; Sunken Engine Telemetry LCD
        (canvas-fill-machined-bevel c rx (+ cy 53) rw 38 +slate-vfd-well+ #x3B4758FF #x070A0EFF
                                    :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
        (draw-clipped-text c (s:session-status-line reel) (+ rx 7) (+ cy 58) (- rw 14) +slate-ink+
                           :role :ui :px 10 :motif-p motif-p)
        (draw-clipped-text c (s:session-rate-text reel) (+ rx 7) (+ cy 74) (- rw 14) +vfd-cyan+
                           :role :ui-bold :px 10 :motif-p motif-p)

        ;; Utility buttons
        (paint-hw-btn v c rx (+ cy 96) bw 21 "RESCAN RIG" nil ink hi lo btn-base :rescan 0 0
                      :role :ui-bold :px 10 :motif-p motif-p)
        (paint-hw-btn v c (+ rx bw 4) (+ cy 96) (- rw bw 4) 21 "RESTART ENG" nil ink hi lo btn-base :restart-eng 0 0
                      :role :ui-bold :px 10 :motif-p motif-p)))))

;;; ---------------------------------------------------------------------------
;;; Retained UI Protocol Implementation
;;; ---------------------------------------------------------------------------

(defmethod ui-measure ((v portastudio-view) w h)
  (values (max (ui-min-w v) w) (max (ui-min-h v) h)))

(defmethod ui-render ((v portastudio-view) canvas theme root)
  (unless (view-atlas v)
    (setf (view-atlas v) (spr:ensure-sprite-atlas)))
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
         (btn-base (if motif-p #x8C9CA9FF #x2B3442FF)))
    (setf (view-draw-x v) x
          (view-draw-y v) y)
    (reset-hits v)
    (handler-case
        (with-canvas-clip (canvas x y w h)
      (canvas-fill-rect canvas x y w h bg)

      ;; Zone A: Top 36-Ch Tape Bridge (74px)
      (let ((bridge-h 74))
        (paint-tape-bridge v canvas (+ x 6) (+ y 6) (- w 12) bridge-h reel)

        ;; Zone B: Main Deck
        (let* ((deck-y (+ y bridge-h 12))
               (deck-h (max 240 (- h bridge-h 38)))
               (bay-w (min 328 (max 276 (floor w 3))))
               (mix-x (+ x 6))
               (mix-w (max 360 (- w bay-w 18)))
               (bay-x (+ mix-x mix-w 6)))

          ;; Smart Layer & Utility Bar (machined rail)
          (let* ((lbar-h 30)
                 (lx (+ mix-x 5))
                 (ly (+ deck-y 5))
                 (layer (s:session-layer reel))
                 (compact (eq (s:session-density reel) :compact)))
            (canvas-fill-machined-bevel canvas mix-x deck-y mix-w lbar-h
                                        (if motif-p (bevel-ramp-sel chrome-ramp) +slate-panel+) hi lo
                                        :bevel 1 :hairline-p t :sheen-p t)
            ;; Left layer buttons (zero-alloc table lookup)
            (dotimes (i 6)
              (let* ((lid (svref +layer-ids+ i))
                     (lbl (if (zerop i) (s:session-active-layer-text reel) (svref +layer-labels+ i)))
                     (is-act (eq layer lid))
                     (role (if is-act :ui-bold :ui))
                     (bw (+ 16 (ui-txt-w canvas lbl :role role :px 11 :motif-p motif-p)))
                     (act (when is-act
                            (if (eq lid :active) +vfd-cyan+ +accent-blue+))))
                (paint-hw-btn v canvas lx ly bw 20 lbl act ink hi lo btn-base :layer i 0
                              :role role :px 11 :motif-p motif-p)
                (incf lx (+ bw 4))))

            ;; Right utility toggles
            (let ((rx (+ mix-x mix-w -5)))
              (flet ((rbtn (lbl active-col kind)
                       (let ((bw (+ 14 (ui-txt-w canvas lbl :role :ui-bold :px 10 :motif-p motif-p))))
                         (decf rx bw)
                         (when (> rx (+ lx 4))
                           (paint-hw-btn v canvas rx ly bw 20 lbl active-col ink hi lo btn-base kind 0 0
                                         :role :ui-bold :px 10 :motif-p motif-p))
                         (decf rx 4))))
                (rbtn (if motif-p "MOTIF" "SLATE") (when motif-p +accent-cyan+) :toggle-skin)
                (rbtn (if compact "16-MIX" "8-WIDE") (when compact +accent-blue+) :toggle-density)
                (rbtn "DISARM" nil :disarm-all)
                (rbtn "ARM" nil :arm-view)
                (when (plusp (s:clip-count reel))
                  (rbtn "CLR CLIP" +accent-red+ :clear-clips)))))

          ;; Channel Strips Area
          (let* ((sy (+ deck-y 35))
                 (sh (max 180 (- deck-h 35)))
                 (vis (s:visible-strip-indices reel))
                 (vcnt (s:visible-strip-count reel))
                 (compact (eq (s:session-density reel) :compact))
                 (max-show (if compact 16 8))
                 (show (min vcnt max-show))
                 (gap 5)
                 (sw (if (plusp show)
                         (min (if compact 96 144)
                              (max 54 (floor (- mix-w (* gap (max 0 (1- show)))) show)))
                         110)))
            (dotimes (k show)
              (paint-channel-strip v canvas (+ mix-x (* k (+ sw gap))) sy sw sh
                                   reel (aref vis k) compact motif-p chrome-ramp)))

          ;; Right Transport & Take Reel Bay
          (paint-transport-bay v canvas bay-x deck-y bay-w deck-h reel motif-p chrome-ramp)))

      ;; Footer Status / Toast Bar (22px)
      (let ((fy (+ y h -22))
            (show-toast (and (plusp (length (s:session-toast-text reel)))
                             (<= (get-internal-real-time) (s:session-toast-until reel)))))
        (canvas-fill-rect canvas x fy w 22 #x0E131AFF)
        (canvas-draw-groove canvas x fy w :hi-rgba #x2B3646FF :lo-rgba #x070A0EFF)
        (draw-clipped-text canvas
                           (if show-toast
                               (s:session-toast-text reel)
                               "Space: Play/Stop   ·   R: Rec   ·   0: RTZ   ·   1-6: Layers   ·   D: 8/16-Wide   ·   M: Slate/Motif   ·   Right-Click Knob/Fader: Reset")
                           (+ x 10) (+ fy 5) (- w 20)
                           (if show-toast +vfd-cyan+ +slate-dim+) :role :ui :px 10 :motif-p motif-p)))
      (error (e)
        (ignore-errors (s::set-toast reel (format nil "Render err: ~a" e)))))))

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
         (v (make-instance 'portastudio-view :reel reel :atlas (spr:ensure-sprite-atlas)))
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
