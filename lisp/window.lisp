;;;; DEFTAPE Portastudio 3240 — Generix Desktop Window, PS1/PS2 3D Tape Bay & Zero-Alloc UI Renderer.

(defpackage #:deftape.generix
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:eng #:deftape.engine)
                    (#:s #:deftape.session)
                    (#:mc #:deftape.midi)
                    (#:fnt #:deftape.fonts)
                    (#:spr #:deftape.sprites)
                    (#:d3 #:deftape.deck3d)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:wm #:generix.tier1))
  (:export #:open-deftape
           #:deftape-window
           #:moving-p
           #:deftape-package-version
           #:deftape-package-self-check))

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
(defparameter +layer-ids+ #(:active :b1 :b2 :b3 :b4 :pw))
(defparameter +layer-labels+ #("" "A 1-8" "A 9-16" "ADAT 1" "ADAT 2" "PW"))

;;; ---------------------------------------------------------------------------
;;; Pre-allocated Hit-Box Pool (0 B per paint)
;;; ---------------------------------------------------------------------------

(defclass hit-box ()
  ((x    :initarg :x    :initform 0   :accessor hit-box-x)
   (y    :initarg :y    :initform 0   :accessor hit-box-y)
   (w    :initarg :w    :initform 0   :accessor hit-box-w)
   (h    :initarg :h    :initform 0   :accessor hit-box-h)
   (kind :initarg :kind :initform nil :accessor hit-box-kind)
   (arg1 :initarg :arg1 :initform 0   :accessor hit-box-arg1)
   (arg2 :initarg :arg2 :initform 0   :accessor hit-box-arg2))
  (:documentation "Pre-allocated pointer hit-test rectangle (CLOS for live hot-reload safety)."))

(defun make-hit-box (&rest args)
  "Construct a HIT-BOX instance."
  (apply #'make-instance 'hit-box args))

(defconstant +max-hits+ 512)

(defclass portastudio-view (ui-node)
  ((reel :initarg :reel :accessor view-reel)
   (atlas :initarg :atlas :initform nil :accessor view-atlas)
   (deck3d :initarg :deck3d :initform nil :accessor view-deck3d)
   (hits :initform (let ((v (make-array +max-hits+)))
                     (dotimes (i +max-hits+ v) (setf (svref v i) (make-hit-box))))
         :reader view-hits)
   (hit-count :initform 0 :accessor view-hit-count)
   ;; Dragging state (faders, knobs, waveform scrub)
   (drag-kind :initform nil :accessor view-drag-kind)
   (drag-idx :initform -1 :accessor view-drag-idx)
   (drag-x0 :initform 0 :accessor view-drag-x0)
   (drag-y0 :initform 0 :accessor view-drag-y0)
   (drag-w :initform 100 :accessor view-drag-w)
   (drag-h :initform 100 :accessor view-drag-h)
   (drag-val0 :initform 0.0f0 :accessor view-drag-val0)
   ;; Inline track rename state
   (rename-idx :initform -1 :accessor view-rename-idx)
   (rename-buf :initform "" :accessor view-rename-buf)
   ;; Floating PipeWire Source Patch Popover state
   (patch-idx :initform -1 :accessor view-patch-idx)
   (patch-x :initform 0 :accessor view-patch-x)
   (patch-y :initform 0 :accessor view-patch-y)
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
;;; Zero-Alloc Studio Hardware Typography & Painting Helpers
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

(defun paint-send-bar (v c x y w h val label fill-col ink kind idx &optional motif-p)
  "Draw a compact horizontal studio Octatrack Aux Send bar (drag to adjust, right-click to zero)."
  (let* ((clamped (max 0.0f0 (min 1.0f0 val)))
         (active-p (> clamped 0.005f0))
         (inner-w (max 0 (- w 4)))
         (fill-w (round (* clamped inner-w))))
    (canvas-fill-rect c x y w h #x0B1017FF)
    (canvas-stroke-rect c x y w h 1 (if active-p fill-col #x293545FF))
    (when (> fill-w 0)
      (canvas-fill-rect c (+ x 2) (+ y 2) fill-w (max 1 (- h 4)) fill-col))
    (let* ((px (if (< h 14) 8 9))
           (tw (ui-txt-w c label :role :ui-bold :px px :motif-p motif-p))
           (tx (+ x (max 3 (floor (- w tw) 2))))
           (ty (+ y (max 1 (floor (- h (+ px 2)) 2))))
           (tcol (if (and active-p (> clamped 0.45f0)) +black+ (if active-p +white+ ink))))
      (draw-clipped-text c label tx ty (- w 4) tcol :role :ui-bold :px px :motif-p motif-p))
    (push-hit v x y w h kind idx w)))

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
    (canvas-fill-rect c (1- slot-x) (+ y 4) 6 (max 4 (- h 8)) #x06090DFF)
    (canvas-fill-rect c slot-x (+ y 5) 4 (max 2 (- h 10)) #x0B1016FF)
    (canvas-fill-rect c (+ slot-x 4) (+ y 5) 1 (max 2 (- h 10)) #x333F4EFF)
    (canvas-blit-rgba c (spr:fader-cap-sprite atlas master-p)
                      spr:+fader-cap-w+ spr:+fader-cap-h+
                      cap-x cap-y cap-w cap-h :linear-p t)
    (push-hit v x y w h kind idx h)))

(defun paint-reels (v c x y w h reel playing-p recording-p)
  "Draw the PS1/PS2 3D cassette & NAB reel-to-reel transport bay inside the smoked deck window."
  (let* ((atlas (view-atlas v))
         (d (or (view-deck3d v) (setf (view-deck3d v) (d3:make-deck3d 264 82))))
         (e (s:session-engine reel))
         (pos (if e (eng:engine-position-frames e) 0))
         (tlen (max (s:session-take-length-frames reel)
                    (s:session-take-peaks-frames reel)
                    (* 60 eng:+sample-rate+)))
         (ratio (min 1.0f0 (max 0.05f0 (/ (float pos 1.0f0) (float (max 1 tlen) 1.0f0)))))
         (rgba (d3:render-tape-bay d
                                   (s:session-reel-angle reel)
                                   (s:session-head-engage reel)
                                   ratio
                                   playing-p
                                   recording-p)))
    ;; Recessed machined bezel around the 3D bay
    (canvas-fill-machined-bevel c x y w h +slate-well+ #x3B4758FF #x06080BFF
                                :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
    ;; Crisp PS1/PS2 3D viewport blit (hard-edged :linear-p nil preserves authentic dither grain)
    (canvas-blit-rgba c rgba (d3:deck3d-w d) (d3:deck3d-h d)
                      (+ x 2) (+ y 2) (- w 4) (- h 4) :linear-p nil)
    ;; Sleek compact status tally badge with glowing LED jewel in top-left corner
    (let* ((pill-w 46)
           (pill-h 15)
           (px (+ x 5))
           (py (+ y 4))
           (pip-col (cond (recording-p :red) (playing-p :green) (t :off)))
           (txt-col (cond (recording-p +accent-red-hi+) (playing-p +accent-green-hi+) (t +slate-dim+)))
           (txt (cond (recording-p "REC") (playing-p "PLAY") (t "STOP"))))
      (canvas-fill-rect c px py pill-w pill-h #x0A0F16DD)
      (canvas-stroke-rect c px py pill-w pill-h 1 (cond (recording-p #x7A2429FF)
                                                        (playing-p #x1F6B43FF)
                                                        (t #x2A3544FF)))
      (canvas-blit-rgba c (spr:led-pip-sprite atlas pip-col) spr:+pip-size+ spr:+pip-size+
                        (+ px 3) (+ py 3) 9 9 :linear-p t)
      (ui-txt c txt (+ px 14) (+ py 2) txt-col :role :ui-bold :px 9))))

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
    (canvas-fill-rect c (+ x 2) (+ y 2) (- leg-w 2) (- h 4) #x111720FF)
    (canvas-draw-groove c (+ x leg-w) (+ y 4) (- h 8) :orientation :vertical
                        :hi-rgba #x2D3949FF :lo-rgba #x070A0EFF)
    (ui-txt c "TAPE BRIDGE" (+ x 8) (+ y 7) +vfd-cyan+ :role :brand :px 9)
    (ui-txt c "36 CH OVERVIEW" (+ x 8) (+ y 23) +slate-dim+ :role :ui-bold :px 10)
    (ui-txt c "Click bank to jump" (+ x 8) (+ y 37) +slate-muted+ :role :ui :px 10)
    (canvas-blit-rgba c (spr:led-pip-sprite atlas :red) spr:+pip-size+ spr:+pip-size+
                      (+ x 8) (+ y h -17) 9 9 :linear-p t)
    (ui-txt c "ARM" (+ x 19) (+ y h -18) +accent-red-hi+ :role :ui-bold :px 10)
    (canvas-fill-rect c (+ x 54) (+ y h -14) 8 3 +vfd-cyan+)
    (ui-txt c "VIEW" (+ x 65) (+ y h -18) +vfd-cyan+ :role :ui-bold :px 10)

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
                (canvas-fill-rect c cx (+ y 20) bar-w 3
                                  (if (s:track-state-clipped-p tr) +accent-red+ #x212B38FF))
                (canvas-fill-rect c cx bar-top bar-w bar-h (if vis #x17262EFF #x0C1118FF))
                (canvas-stroke-rect c cx bar-top bar-w bar-h 1 #x1C2633FF)
                (when (> lit 0)
                  (let ((mcol (cond ((> pk 0.88f0) +accent-red+)
                                    ((> pk 0.65f0) +accent-amber+)
                                    (t +accent-green+))))
                    (canvas-fill-rect c (+ cx 1) (+ bar-top (- bar-h lit))
                                      (max 1 (- bar-w 2)) lit mcol)))
                (when (and (s:track-state-stereo-head-p tr) (< (1+ k) cnt))
                  (canvas-fill-rect c cx (+ bar-top bar-h 1) (+ cw bar-w) 1 +accent-cyan+))
                (when (s:track-state-armed-p head)
                  (canvas-blit-rgba c (spr:led-pip-sprite atlas :red) spr:+pip-size+ spr:+pip-size+
                                    (+ cx (floor (- bar-w 7) 2)) (+ y h -15) 7 7 :linear-p t))
                (when vis
                  (canvas-fill-rect c cx (+ y h -7) bar-w 2 +vfd-cyan+))
                (push-hit v cx (+ y 4) cw (- h 8) :bridge-ch idx))))
          (incf gx (+ gw gap)))))))

;;; ---------------------------------------------------------------------------
;;; Collapsible Take Waveform / Tape Roll Drawer (Click/Drag to Scrub!)
;;; ---------------------------------------------------------------------------

(defun paint-waveform-drawer (v c x y w h reel motif-p chrome-ramp)
  (let* ((waves (s:ensure-take-peaks reel))
         (e (s:session-engine reel))
         (sr (if e (max 1 (eng:engine-sample-rate e)) eng:+sample-rate+))
         (pos (if e (eng:engine-position-frames e) 0))
         (total-frames (max (s:session-take-peaks-frames reel)
                            (s:session-take-length-frames reel)
                            pos
                            (* 10 sr)))
         (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
         (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
         (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
         (btn-base (if motif-p #x8C9CA9FF #x2B3442FF))
         (hdr-h 22)
         (wx (+ x 8))
         (wy (+ y hdr-h 3))
         (ww (max 80 (- w 16)))
         (wh (max 40 (- h hdr-h 8)))
         (tk (s:active-take reel)))
    (canvas-fill-machined-bevel c x y w h +slate-vfd-well+ hi lo
                                :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
    ;; Drawer header bar
    (canvas-fill-rect c (+ x 2) (+ y 2) (- w 4) hdr-h #x141C25FF)
    (canvas-draw-groove c (+ x 2) (+ y hdr-h 2) (- w 4) :hi-rgba #x2D3949FF :lo-rgba #x070A0EFF)
    (ui-txt c "TAPE ROLL" (+ x 9) (+ y 6) +vfd-cyan+ :role :brand :px 9 :motif-p motif-p)
    (when tk
      (ui-txt c (s:take-entry-label tk) (+ x 92) (+ y 6) +accent-amber-hi+ :role :ui-bold :px 11 :motif-p motif-p))
    (ui-txt c "Click or drag waveform to scrub playhead" (+ x 165) (+ y 6) +slate-muted+ :role :ui :px 10 :motif-p motif-p)
    (paint-hw-btn v c (+ x w -58) (+ y 3) 52 17 "CLOSE" nil ink hi lo btn-base :toggle-wave 0 0
                  :role :ui-bold :px 9 :motif-p motif-p)

    ;; Waveform well background + subtle time grid lines
    (canvas-fill-rect c wx wy ww wh #x080D12FF)
    (canvas-stroke-rect c wx wy ww wh 1 #x233040FF)
    (dotimes (g 8)
      (let ((gx (+ wx (floor (* ww (1+ g)) 9))))
        (canvas-fill-rect c gx (+ wy 1) 1 (- wh 2) #x131D27FF)))

    (if waves
        (let* ((show-n (min 6 (length waves)))
               (lane-h (max 10 (floor (- wh 4) show-n)))
               (tracks (s:session-tracks reel)))
          (dotimes (li show-n)
            (let* ((tw (nth li waves))
                   (tidx (s:track-wave-track-idx tw))
                   (tr (svref tracks tidx))
                   (ly (+ wy 2 (* li lane-h)))
                   (mid (+ ly (floor lane-h 2)))
                   (amp-max (max 3 (- (floor lane-h 2) 2)))
                   (mins (s:track-wave-mins tw))
                   (maxs (s:track-wave-maxs tw))
                   (nb (length mins))
                   (wcol (cond ((>= tidx 32) +accent-green+)
                               ((>= tidx 16) +accent-amber+)
                               (t +vfd-cyan+))))
              ;; Lane divider & center zero line
              (when (> li 0)
                (canvas-fill-rect c (+ wx 1) ly (- ww 2) 1 #x16212CFF))
              (canvas-fill-rect c (+ wx 1) mid (- ww 2) 1 #x16242DFF)
              ;; Bipolar peak envelope bars
              (dotimes (b nb)
                (let* ((bx (+ wx 1 (floor (* b (- ww 2)) nb)))
                       (bw (max 1 (- (floor (* (1+ b) (- ww 2)) nb)
                                     (floor (* b (- ww 2)) nb))))
                       (hi-px (round (* (aref maxs b) amp-max)))
                       (lo-px (round (* (- (aref mins b)) amp-max)))
                       (top-y (- mid hi-px))
                       (bar-h (max 1 (+ hi-px lo-px))))
                  (when (> (+ hi-px lo-px) 0)
                    (canvas-fill-rect c bx top-y bw bar-h wcol))))
              ;; Track name tag on left of lane
              (canvas-fill-rect c (+ wx 3) (+ ly 2) 72 12 #x080D12CC)
              (draw-clipped-text c (s:track-state-name tr) (+ wx 6) (+ ly 2) 66 +slate-ink+ :role :ui-bold :px 9))))
        ;; Empty take placeholder
        (let* ((msg "No recorded stems in this take yet — arm channels and press REC (or scrub timeline)")
               (mw (ui-txt-w c msg :role :ui :px 11)))
          (canvas-fill-rect c (+ wx 1) (+ wy (floor wh 2)) (- ww 2) 1 #x182530FF)
          (ui-txt c msg (+ wx (max 8 (floor (- ww mw) 2))) (+ wy (floor (- wh 12) 2)) +slate-muted+ :role :ui :px 11)))

    ;; MEMO 1 & MEMO 2 locator flags
    (dolist (spec (list (cons 1 (s:session-memo-1 reel))
                        (cons 2 (s:session-memo-2 reel))))
      (let ((mpos (cdr spec)))
        (when (plusp mpos)
          (let ((mx (+ wx (min (- ww 2) (max 1 (floor (* mpos ww) (max 1 total-frames)))))))
            (canvas-fill-rect c mx (+ wy 1) 1 (- wh 2) +accent-amber+)
            (canvas-fill-rect c mx (+ wy 1) 18 11 +accent-amber+)
            (ui-txt c (if (= (car spec) 1) "M1" "M2") (+ mx 3) (+ wy 1) +black+ :role :ui-bold :px 9)))))

    ;; Playhead needle
    (let* ((px (+ wx (min (- ww 2) (max 1 (floor (* pos ww) (max 1 total-frames))))))
           (pcol (if (and e (eng:engine-recording-p e)) +accent-red-hi+ +vfd-cyan+)))
      (canvas-fill-rect c px (+ wy 1) 2 (- wh 2) pcol)
      (canvas-fill-rect c (- px 3) (+ wy 1) 8 5 pcol))

    ;; Register scrub hit-box over the entire waveform area (arg1 = total-frames? No, store wx/ww on drag)
    (push-hit v wx wy ww wh :wave-scrub 0 0)))

;;; ---------------------------------------------------------------------------
;;; Zone B Left: Portastudio Channel Strip (with Inline Rename & Patch Pill)
;;; ---------------------------------------------------------------------------

(defun paint-channel-strip (v c x y w h reel idx compact-p motif-p chrome-ramp)
  (let* ((atlas (view-atlas v))
         (tracks (s:session-tracks reel))
         (tr (svref tracks idx))
         (st-p (and (s:track-state-stereo-head-p tr) (< (1+ idx) eng:+max-tracks+)))
         (mate (when st-p (svref tracks (1+ idx))))
         (armed (s:track-state-armed-p tr))
         (flash-p (= idx (s:session-flash-track reel)))
         (renaming-p (= idx (view-rename-idx v)))
         (bg (cond (motif-p (if armed #x918389FF (bevel-ramp-base chrome-ramp)))
                   (armed +slate-strip-arm+)
                   (t +slate-strip+)))
         (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
         (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
         (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
         (dim (if motif-p #x24303AFF +slate-dim+))
         (btn-base (if motif-p #x8C9CA9FF #x2C3543FF)))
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

      ;; Row 2: Click-to-Rename Track Name Plate
      (incf ry 19)
      (if renaming-p
          (let* ((buf (view-rename-buf v))
                 (tw (ui-txt-w c buf :role :ui-bold :px 12 :motif-p motif-p)))
            (canvas-fill-rect c (+ x 4) (- ry 1) (- w 8) 18 #x081318FF)
            (canvas-stroke-rect c (+ x 4) (- ry 1) (- w 8) 18 1 +vfd-cyan+)
            (draw-clipped-text c buf (+ x 7) (+ ry 1) (- w 16) +vfd-cyan+ :role :ui-bold :px 12 :motif-p motif-p)
            (canvas-fill-rect c (min (+ x w -8) (+ x 8 tw)) (+ ry 2) 2 12 +vfd-cyan+))
          (progn
            (draw-clipped-text c (s:track-state-name tr) (+ x 6) (+ ry 1) (- w 12) ink :role :ui-bold :px 13 :motif-p motif-p)
            (push-hit v (+ x 4) (- ry 1) (- w 8) 18 :rename-track idx)))

      ;; Row 3: Clickable PipeWire / 16Rig Source Jack Pill (opens Patch Popover!)
      (incf ry 19)
      (let* ((sk (s:track-state-source-kind tr))
             (menu-open (= idx (view-patch-idx v)))
             (sbg (cond (menu-open #x143038FF)
                        ((= sk eng:+src-pw-app+) #x0E231BFF)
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
        (canvas-stroke-rect c (+ x 5) ry (- w 10) 18 1 (if menu-open +vfd-cyan+ #x303D4FFF))
        (canvas-blit-rgba c (spr:led-pip-sprite atlas pip-col) spr:+pip-size+ spr:+pip-size+
                          (+ x 8) (+ ry 5) 8 8 :linear-p t)
        (draw-clipped-text c (s:track-state-source-label tr) (+ x 18) (+ ry 3) (- w 26) sfg
                           :role :ui :px 10 :motif-p motif-p)
        (push-hit v (+ x 5) ry (- w 10) 18 :open-patch idx))

      ;; Subtle etched divider groove above rotary pots
      (incf ry 22)
      (canvas-draw-groove c (+ x 5) ry (- w 10) :hi-rgba #x3D495AFF :lo-rgba #x131820FF)
      (incf ry 5)

      ;; Row 4: Supersampled Anti-Aliased Rotary Knobs (TRIM crimson + PAN/BAL ivory)
      (if compact-p
          (let ((cx (+ x (floor w 2)))
                (ksz 26))
            (paint-knob v c cx (+ ry 13) ksz (s:track-state-trim tr) :trim dim "TRM" :knob-trim idx motif-p)
            (incf ry 39)
            (paint-knob v c cx (+ ry 13) ksz (* 0.5f0 (+ 1.0f0 (s:track-state-pan tr))) :pan dim
                        (if st-p "BAL" "PAN") :knob-pan idx motif-p)
            (incf ry 39))
          (let* ((ksz (min 36 (max 28 (floor (- w 14) 2))))
                 (k1 (+ x (floor w 4) 3))
                 (k2 (+ x (floor (* 3 w) 4) -3)))
            (paint-knob v c k1 (+ ry (floor ksz 2)) ksz (s:track-state-trim tr) :trim dim "TRIM" :knob-trim idx motif-p)
            (paint-knob v c k2 (+ ry (floor ksz 2)) ksz (* 0.5f0 (+ 1.0f0 (s:track-state-pan tr))) :pan dim
                        (if st-p "BAL" "PAN") :knob-pan idx motif-p)
            (incf ry (+ ksz 18))))

      ;; Row 4b: Octatrack Aux Send Bars (A/B -> AF16Rig Outs 3-4, C/D -> Outs 5-6)
      (if compact-p
          (let ((bw (- w 10)))
            (paint-send-bar v c (+ x 5) ry bw 12 (s:track-state-aux1-send tr) "A/B" +accent-cyan+ dim :send-aux1 idx motif-p)
            (incf ry 14)
            (paint-send-bar v c (+ x 5) ry bw 12 (s:track-state-aux2-send tr) "C/D" +accent-amber+ dim :send-aux2 idx motif-p)
            (incf ry 15))
          (let* ((bw (floor (- w 13) 2))
                 (x1 (+ x 5))
                 (x2 (+ x1 bw 3)))
            (paint-send-bar v c x1 ry bw 16 (s:track-state-aux1-send tr) "A/B" +accent-cyan+ dim :send-aux1 idx motif-p)
            (paint-send-bar v c x2 ry bw 16 (s:track-state-aux2-send tr) "C/D" +accent-amber+ dim :send-aux2 idx motif-p)
            (incf ry 20)))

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
             (fader-h (max 56 (- (+ y h) ry db-h 5)))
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
        (let* ((db (s:track-state-db-text tr))
               (dby (+ ry fader-h 4))
               (tw (canvas-measure-text c db :font :mono-small))
               (tx (+ x (max 4 (floor (- w tw) 2)))))
          (canvas-fill-rect c (+ x 6) dby (- w 12) 15 #x131820FF)
          (canvas-stroke-rect c (+ x 6) dby (- w 12) 15 1 #x2A3545FF)
          (canvas-draw-text c db tx (+ dby 2) dim :font :mono-small))))))

;;; ---------------------------------------------------------------------------
;;; Zone B Right: Transport, PS1/PS2 3D Tape Bay, VFD, Takes & Master Bay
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

    ;; PS1/PS2 3D Cassette & Reel-to-Reel Transport Bay (adapts height when Waveform Drawer is open)
    (let ((reel-h (if (< h 570) 76 94)))
      (paint-reels v c ix cy iw reel-h reel playing recording)
      (incf cy (+ reel-h 6)))

    ;; Vacuum Fluorescent Display (VFD) Tape Counter (click toggles Waveform Drawer!)
    (canvas-fill-machined-bevel c ix cy iw 48 +slate-vfd-well+ #x3B4758FF #x04070AFF
                                :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
    (canvas-fill-rect c (+ ix 3) (+ cy 3) (- iw 6) 8 #x0D1920FF)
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
    (let* ((fmt "48kHz / 32f")
           (fw (ui-txt-w c fmt :role :ui :px 10)))
      (ui-txt c fmt (+ ix iw -9 (- fw)) (+ cy 29) +vfd-dim+ :role :ui :px 10))
    (push-hit v ix cy iw 48 :toggle-wave 0 0)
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

    ;; Full-Take Reel Shelf (+ WAVE drawer toggle button!)
    (ui-txt c "FULL-TAKE REELS" ix (+ cy 2) dim :role :brand :px 9 :motif-p motif-p)
    (paint-hw-btn v c (+ ix iw -136) (- cy 1) 44 19 "WAVE"
                  (when (s:session-waveform-open-p reel) +vfd-cyan+)
                  ink hi lo btn-base :toggle-wave 0 0 :role :ui-bold :px 10 :motif-p motif-p)
    (paint-hw-btn v c (+ ix iw -89) (- cy 1) 42 19 "STAR"
                  (when (and (s:active-take reel) (s:take-entry-starred-p (s:active-take reel))) +accent-amber+)
                  ink hi lo btn-base :star-take 0 0 :role :ui-bold :px 10 :motif-p motif-p)
    (paint-hw-btn v c (+ ix iw -44) (- cy 1) 44 19 "+NEW" nil +accent-green-hi+ hi lo btn-base :new-take 0 0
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
    (let ((rem-h (max 96 (- (+ y h) cy 10))))
      (canvas-draw-groove c ix cy iw :hi-rgba #x3D495AFF :lo-rgba #x0F141BFF)
      (incf cy 7)
      (decf rem-h 7)
      (let ((fader-h (max 54 (- rem-h 36))))
        (ui-txt c "MASTER" (+ ix 1) cy dim :role :brand :px 9 :motif-p motif-p)
        (paint-fader v c ix (+ cy 16) 28 fader-h (s:session-master-gain reel) t motif-p :master-fader 0)
        (paint-led-meter c (+ ix 33) (+ cy 16) 10 fader-h (s:session-master-peak-l reel) (s:session-master-peak-l reel))
        (paint-led-meter c (+ ix 45) (+ cy 16) 10 fader-h (s:session-master-peak-r reel) (s:session-master-peak-r reel))
        (canvas-fill-rect c ix (+ cy 19 fader-h) 55 15 #x11161EFF)
        (canvas-stroke-rect c ix (+ cy 19 fader-h) 55 15 1 #x283444FF)
        (let* ((mdb (s:session-master-db-text reel))
               (mw (canvas-measure-text c mdb :font :mono-small)))
          (canvas-draw-text c mdb (+ ix (max 2 (floor (- 55 mw) 2))) (+ cy 21 fader-h) dim :font :mono-small)))

      (let* ((rx (+ ix 64))
             (rw (- iw 64))
             (bw (floor (- rw 4) 2))
             (ctrl (s:session-midi-ctrl reel))
             (roto-ok (and ctrl (mc:midi-controller-roto-connected-p ctrl)))
             (roto-dev (and ctrl (mc:midi-controller-connected-p ctrl)))
             (roto-pip (cond (roto-ok :green) (roto-dev :amber) (t :off)))
             (a1-on (>= (s:session-aux1-out-pair reel) 0))
             (a2-on (>= (s:session-aux2-out-pair reel) 0)))
        (paint-hw-btn v c rx cy bw 20 "DIM -18" (when (s:session-master-dim-p reel) +accent-amber+)
                      ink hi lo btn-base :master-dim 0 0 :role :ui-bold :px 10 :motif-p motif-p)
        (paint-hw-btn v c (+ rx bw 4) cy (- rw bw 4) 20 "MONO" (when (s:session-master-mono-p reel) +accent-blue+)
                      ink hi lo btn-base :master-mono 0 0 :role :ui-bold :px 10 :motif-p motif-p)

        ;; Main Output Sink Selector
        (canvas-fill-machined-bevel c rx (+ cy 23) rw 20 +slate-well+ #x3B4758FF #x070A0EFF
                                    :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
        (canvas-blit-rgba c (spr:led-pip-sprite atlas :green) spr:+pip-size+ spr:+pip-size+
                          (+ rx 5) (+ cy 29) 8 8 :linear-p t)
        (draw-clipped-text c (s:session-sink-line reel) (+ rx 16) (+ cy 27) (- rw 22) +accent-green-hi+
                           :role :ui :px 10 :motif-p motif-p)
        (push-hit v rx (+ cy 23) rw 20 :cycle-sink)

        ;; Octatrack Aux Send Bus Routing Pills (Left-click: output pair, Right-click: PRE/POST)
        (paint-hw-btn v c rx (+ cy 46) bw 20 (s:session-aux1-route-text reel)
                      nil (if a1-on +accent-cyan-hi+ dim) hi lo #x121C24FF :cycle-aux-out 0 0
                      :role :ui-bold :px 9 :led-color (if a1-on :cyan :off) :motif-p motif-p)
        (paint-hw-btn v c (+ rx bw 4) (+ cy 46) (- rw bw 4) 20 (s:session-aux2-route-text reel)
                      nil (if a2-on +accent-amber-hi+ dim) hi lo #x1E1A12FF :cycle-aux-out 1 0
                      :role :ui-bold :px 9 :led-color (if a2-on :amber :off) :motif-p motif-p)

        ;; Engine Status + Sample Rate / Xrun VFD
        (canvas-fill-machined-bevel c rx (+ cy 69) rw 31 +slate-vfd-well+ #x3B4758FF #x070A0EFF
                                    :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
        (draw-clipped-text c (s:session-status-line reel) (+ rx 7) (+ cy 72) (- rw 14) +slate-ink+
                           :role :ui :px 9 :motif-p motif-p)
        (draw-clipped-text c (s:session-rate-text reel) (+ rx 7) (+ cy 86) (- rw 14) +vfd-cyan+
                           :role :ui-bold :px 9 :motif-p motif-p)

        ;; Roto-Control / MIDI Hardware Status Pill (click to reconnect / resync)
        (paint-hw-btn v c rx (+ cy 103) rw 20 (s:session-roto-status-text reel)
                      nil (cond (roto-ok +accent-green-hi+) (roto-dev +accent-amber-hi+) (t dim))
                      hi lo #x121922FF :reconnect-roto 0 0
                      :role :ui-bold :px 9 :led-color roto-pip :motif-p motif-p)

        ;; Rig Rescan & Daemon Restart
        (paint-hw-btn v c rx (+ cy 126) bw 20 "RESCAN RIG" nil ink hi lo btn-base :rescan 0 0
                      :role :ui-bold :px 9 :motif-p motif-p)
        (paint-hw-btn v c (+ rx bw 4) (+ cy 126) (- rw bw 4) 20 "RESTART ENG" nil ink hi lo btn-base :restart-eng 0 0
                      :role :ui-bold :px 9 :motif-p motif-p)))))

;;; ---------------------------------------------------------------------------
;;; Floating PipeWire Source Patch Popover (Drawn Last, Highest Hit Priority)
;;; ---------------------------------------------------------------------------

(defun paint-patch-popover (v c win-x win-y win-w win-h reel motif-p chrome-ramp)
  (let ((idx (view-patch-idx v)))
    (when (<= 0 idx (1- eng:+max-tracks+))
      (let* ((atlas (view-atlas v))
             (tr (svref (s:session-tracks reel) idx))
             (srcs (s:session-pw-sources reel))
             (max-rows (min 12 (length srcs)))
             (pw 268)
             (row-h 21)
             (ph (+ 68 (* (1+ max-rows) row-h)))
             (px (max (+ win-x 8) (min (+ win-x win-w (- pw) -8) (view-patch-x v))))
             (py (max (+ win-y 8) (min (+ win-y win-h (- ph) -8) (view-patch-y v))))
             (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
             (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
             (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
             (btn-base (if motif-p #x8C9CA9FF #x2B3442FF))
             (ry (+ py 6)))
        ;; Soft drop shadow behind popover
        (canvas-fill-drop-shadow c px py pw ph :offset-x 4 :offset-y 5 :spread 5 :alpha 145)
        (canvas-fill-machined-bevel c px py pw ph #x1B222CFF hi lo :bevel 1 :hairline-p t :sheen-p nil)
        (canvas-stroke-rect c px py pw ph 1 +vfd-cyan+)
        ;; Consume background clicks inside popover
        (push-hit v px py pw ph :popover-noop 0 0)

        ;; Header
        (draw-clipped-text c (format nil "PATCH CH ~2,'0d · ~a" (1+ idx) (s:track-state-name tr))
                           (+ px 8) (+ ry 2) (- pw 72) +vfd-cyan+ :role :ui-bold :px 11)
        (paint-hw-btn v c (+ px pw -58) ry 50 18 "RESCAN" nil ink hi lo btn-base :rescan 0 0
                      :role :ui-bold :px 9 :motif-p motif-p)
        (incf ry 24)
        (canvas-draw-groove c (+ px 6) ry (- pw 12) :hi-rgba #x3D495AFF :lo-rgba #x0A0E14FF)
        (incf ry 5)

        ;; Row 0: Unpatch / Disconnect
        (let ((unpatched-p (= (s:track-state-source-kind tr) eng:+src-none+)))
          (canvas-fill-rect c (+ px 6) ry (- pw 12) (- row-h 2) (if unpatched-p #x1B2E34FF #x121820FF))
          (canvas-stroke-rect c (+ px 6) ry (- pw 12) (- row-h 2) 1 (if unpatched-p +vfd-cyan+ #x263242FF))
          (canvas-blit-rgba c (spr:led-pip-sprite atlas :off) spr:+pip-size+ spr:+pip-size+
                            (+ px 10) (+ ry 5) 8 8 :linear-p t)
          (ui-txt c "Unpatched (Disconnect)" (+ px 22) (+ ry 4) +slate-dim+ :role :ui-bold :px 10)
          (push-hit v (+ px 6) ry (- pw 12) (- row-h 2) :patch-unpatch idx)
          (incf ry row-h))

        ;; Live discovered sources
        (if (plusp max-rows)
            (dotimes (si max-rows)
              (let* ((src (nth si srcs))
                     (sk (s:pw-source-kind src))
                     (active-p (string= (s:track-state-source-label tr) (s:pw-source-label src)))
                     (pip-col (cond ((= sk eng:+src-pw-app+) :green)
                                    ((= sk eng:+src-hw-adat+) :amber)
                                    (t :cyan)))
                     (fg (cond ((= sk eng:+src-pw-app+) +accent-green-hi+)
                               ((= sk eng:+src-hw-adat+) +accent-amber-hi+)
                               (t #x9AC8F4FF))))
                (canvas-fill-rect c (+ px 6) ry (- pw 12) (- row-h 2) (if active-p #x1A333CFF #x111720FF))
                (canvas-stroke-rect c (+ px 6) ry (- pw 12) (- row-h 2) 1 (if active-p +vfd-cyan+ #x243040FF))
                (canvas-blit-rgba c (spr:led-pip-sprite atlas pip-col) spr:+pip-size+ spr:+pip-size+
                                  (+ px 10) (+ ry 5) 8 8 :linear-p t)
                (draw-clipped-text c (s:pw-source-label src) (+ px 22) (+ ry 4) (- pw 34) fg :role :ui :px 10)
                (push-hit v (+ px 6) ry (- pw 12) (- row-h 2) :patch-pick idx si)
                (incf ry row-h)))
            (progn
              (ui-txt c "No active PipeWire sources found yet." (+ px 10) (+ ry 3) +slate-muted+ :role :ui :px 10)
              (incf ry 16)))

        ;; Helpful PipeWire routing tip footer
        (canvas-draw-groove c (+ px 6) (+ ry 2) (- pw 12) :hi-rgba #x3D495AFF :lo-rgba #x0A0E14FF)
        (draw-clipped-text c "Apps: start audio + RESCAN, or route" (+ px 8) (+ ry 7) (- pw 16) +slate-dim+ :role :ui :px 9)
        (draw-clipped-text c "into 'DEFTAPE: PW App 1-4' in qpwgraph." (+ px 8) (+ ry 19) (- pw 16) +vfd-dim+ :role :ui :px 9)))))

;;; ---------------------------------------------------------------------------
;;; Retained UI Protocol Implementation
;;; ---------------------------------------------------------------------------

(defmethod ui-measure ((v portastudio-view) w h)
  (values (max (ui-min-w v) w) (max (ui-min-h v) h)))

(defmethod ui-render ((v portastudio-view) canvas theme root)
  (unless (view-atlas v)
    (setf (view-atlas v) (spr:ensure-sprite-atlas)))
  (unless (view-deck3d v)
    (setf (view-deck3d v) (d3:make-deck3d 264 82)))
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
          (let* ((bridge-h 74)
                 (wave-open (s:session-waveform-open-p reel))
                 (wave-h (if wave-open 108 0)))
            (paint-tape-bridge v canvas (+ x 6) (+ y 6) (- w 12) bridge-h reel)

            ;; Optional Collapsible Take Waveform / Tape Roll Drawer
            (when wave-open
              (paint-waveform-drawer v canvas (+ x 6) (+ y bridge-h 12) (- w 12) (- wave-h 6)
                                     reel motif-p chrome-ramp))

            ;; Zone B: Main Deck
            (let* ((deck-y (+ y bridge-h 12 wave-h))
                   (deck-h (max 240 (- h bridge-h wave-h 38)))
                   (bay-w (min 332 (max 280 (floor w 3))))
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
                               (cond
                                 ((>= (view-rename-idx v) 0)
                                  "Renaming track: type new name, Enter to save, Esc to cancel")
                                 (show-toast
                                  (s:session-toast-text reel))
                                 (t
                                  "Space: Play/Stop | R: Rec | 0: RTZ | W: Wave | A/B & C/D: Octa Sends | R-Click Aux: Pre/Post"))
                               (+ x 10) (+ fy 5) (- w 20)
                               (if (or show-toast (>= (view-rename-idx v) 0)) +vfd-cyan+ +slate-dim+)
                               :role :ui :px 10 :motif-p motif-p))

          ;; Floating PipeWire Patch Popover (drawn on top of everything)
          (paint-patch-popover v canvas x y w h reel motif-p chrome-ramp))
      (error (e)
        (ignore-errors (s::set-toast reel (format nil "Render err: ~a" e)))))))

;;; ---------------------------------------------------------------------------
;;; Pointer & Keyboard Interaction
;;; ---------------------------------------------------------------------------

(defun commit-rename (v)
  (when (>= (view-rename-idx v) 0)
    (s:rename-track (view-reel v) (view-rename-idx v) (view-rename-buf v))
    (setf (view-rename-idx v) -1
          (view-rename-buf v) "")))

(defun scrub-waveform-at (v lx)
  (let* ((reel (view-reel v))
         (e (s:session-engine reel))
         (sr (if e (max 1 (eng:engine-sample-rate e)) eng:+sample-rate+))
         (total (max (s:session-take-peaks-frames reel)
                     (s:session-take-length-frames reel)
                     (* 10 sr)))
         (pct (max 0.0f0 (min 1.0f0 (/ (float (- lx (view-drag-x0 v)) 1.0f0)
                                       (float (max 1 (view-drag-w v)) 1.0f0)))))
         (frame (round (* pct (float total 1.0f0)))))
    (s:seek-to-frame reel frame)))

(defun update-drag (v lx ly)
  (let ((reel (view-reel v))
        (kind (view-drag-kind v))
        (idx (view-drag-idx v)))
    (case kind
      (:wave-scrub
       (scrub-waveform-at v lx))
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
         (s:set-track-pan reel idx val)))
      (:send-aux1
       (let ((pct (/ (float (- lx (view-drag-x0 v)) 1.0f0)
                     (float (max 1 (view-drag-w v)) 1.0f0))))
         (s:set-track-aux-send reel idx 0 pct)))
      (:send-aux2
       (let ((pct (/ (float (- lx (view-drag-x0 v)) 1.0f0)
                     (float (max 1 (view-drag-w v)) 1.0f0))))
         (s:set-track-aux-send reel idx 1 pct))))))

(defmethod ui-handle-pointer ((v portastudio-view) phase x y button mods)
  (declare (ignore mods))
  (let* ((lx (+ (view-draw-x v) (- x (ui-x v))))
         (ly (+ (view-draw-y v) (- y (ui-y v))))
         (reel (view-reel v)))
    (handler-case
        (case phase
          (:press
           (let ((hb (find-hit v lx ly)))
             ;; Dismiss popover if clicking outside popover items
             (when (and (>= (view-patch-idx v) 0)
                        (or (null hb)
                            (not (member (hit-box-kind hb) '(:popover-noop :patch-pick :patch-unpatch :rescan :open-patch)))))
               (setf (view-patch-idx v) -1)
               (ui-invalidate v))
             ;; Commit inline rename if clicking away from the rename target
             (when (and (>= (view-rename-idx v) 0)
                        (or (null hb) (not (eq (hit-box-kind hb) :rename-track))))
               (commit-rename v)
               (ui-invalidate v))
             (when hb
               (let ((k (hit-box-kind hb))
                     (a1 (hit-box-arg1 hb))
                     (a2 (hit-box-arg2 hb)))
                 (cond
                   ;; Right-click on fader/knob/send resets; right-click on Aux route toggles PRE/POST
                   ((and (= button +right-button+)
                         (member k '(:fader :master-fader :knob-trim :knob-pan :send-aux1 :send-aux2 :cycle-aux-out)))
                    (case k
                      (:fader (s:set-track-gain reel a1 0.75f0))
                      (:master-fader (s:set-master-gain reel 0.75f0))
                      (:knob-trim (s:set-track-trim reel a1 0.50f0))
                      (:knob-pan (s:set-track-pan reel a1 0.0f0))
                      (:send-aux1 (s:set-track-aux-send reel a1 0 0.0f0))
                      (:send-aux2 (s:set-track-aux-send reel a1 1 0.0f0))
                      (:cycle-aux-out (s:toggle-aux-pre reel a1)))
                    (ui-invalidate v)
                    (return-from ui-handle-pointer t))
                   ((= button +left-button+)
                    (when (member k '(:fader :knob-trim :knob-pan :send-aux1 :send-aux2 :arm :mon :mute :solo :rename-track :open-patch :stereo-link))
                      (setf (s:session-selected-track reel) a1))
                    (case k
                      (:popover-noop nil)
                      (:wave-scrub
                       (setf (view-drag-kind v) :wave-scrub
                             (view-drag-x0 v) (hit-box-x hb)
                             (view-drag-w v) (hit-box-w hb))
                       (scrub-waveform-at v lx)
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
                      ((:send-aux1 :send-aux2)
                       (setf (view-drag-kind v) k
                             (view-drag-idx v) a1
                             (view-drag-x0 v) (hit-box-x hb)
                             (view-drag-w v) (hit-box-w hb))
                       (update-drag v lx ly)
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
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
                      (:rename-track
                       (let ((tr (svref (s:session-tracks reel) a1)))
                         (setf (view-rename-idx v) a1
                               (view-rename-buf v) (copy-seq (s:track-state-name tr)))))
                      (:open-patch
                       (if (= (view-patch-idx v) a1)
                           (setf (view-patch-idx v) -1)
                           (setf (view-patch-idx v) a1
                                 (view-patch-x v) (hit-box-x hb)
                                 (view-patch-y v) (+ (hit-box-y hb) (hit-box-h hb) 3))))
                      (:patch-unpatch
                       (s:unpatch-track reel a1)
                       (setf (view-patch-idx v) -1))
                      (:patch-pick
                       (let ((src (nth a2 (s:session-pw-sources reel))))
                         (when src (s:patch-track-to-source reel a1 src)))
                       (setf (view-patch-idx v) -1))
                      (:toggle-wave
                       (setf (s:session-waveform-open-p reel)
                             (not (s:session-waveform-open-p reel)))
                       (when (s:session-waveform-open-p reel)
                         (s:invalidate-take-peaks reel)))
                      (:bridge-ch (s:jump-to-channel reel a1))
                      (:layer
                       (let ((sym (svref +layer-ids+ a1)))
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
                      (:cycle-aux-out (s:cycle-aux-out-pair reel a1))
                      (:reconnect-roto
                       (let ((ctrl (mc:reconnect-midi-controller reel)))
                         (s::set-toast reel (if (mc:midi-controller-connected-p ctrl)
                                                (format nil "MIDI connected: ~a (~a)"
                                                        (mc:midi-controller-device-path ctrl)
                                                        (mc:midi-controller-status-text ctrl))
                                                "No Roto-Control / RawMIDI controller found"))))
                      (:rescan (s:rescan-rig reel))
                      (:restart-eng (s:restart-engine reel)))
                    (ui-invalidate v)))))))
          ((:motion :move)
           (when (view-drag-kind v)
             (update-drag v lx ly)
             (ui-invalidate v)))
          ((:release :cancel)
           (when (view-drag-kind v)
             (let ((was-wave (eq (view-drag-kind v) :wave-scrub)))
               (setf (view-drag-kind v) nil)
               (unless was-wave
                 (s:save-reel reel))))))
      (error (e)
        (ignore-errors (s::set-toast reel (format nil "UI err: ~a" e))))))
  t)

(defmethod win:app-handle-key ((app deftape-app) window engine kc ks mods state)
  (declare (ignorable window engine kc))
  (let ((v (app-view app)))
    (if (and (= state 1) (integerp ks))
        (let ((reel (view-reel v)))
          ;; Inline track rename keyboard capture
          (when (>= (view-rename-idx v) 0)
            (handler-case
                (cond
                  ((= ks #xff0d) ; Return
                   (commit-rename v))
                  ((= ks #xff1b) ; Escape
                   (setf (view-rename-idx v) -1
                         (view-rename-buf v) ""))
                  ((= ks #xff08) ; Backspace
                   (let ((buf (view-rename-buf v)))
                     (when (plusp (length buf))
                       (setf (view-rename-buf v) (subseq buf 0 (1- (length buf)))))))
                  ((and (<= 32 ks 126) (not (logtest #x4c mods)))
                   (let ((buf (view-rename-buf v)))
                     (when (< (length buf) 24)
                       (setf (view-rename-buf v)
                             (concatenate 'string buf (string (code-char ks))))))))
              (error (e)
                (ignore-errors (s::set-toast reel (format nil "Rename err: ~a" e)))))
            (ui-invalidate v)
            (return-from win:app-handle-key t))

          ;; Escape dismisses floating Patch Popover
          (when (and (= ks #xff1b) (>= (view-patch-idx v) 0))
            (setf (view-patch-idx v) -1)
            (ui-invalidate v)
            (return-from win:app-handle-key t))

          (if (not (logtest #x4c mods))
              (let ((handled t))
                (handler-case
                    (cond
                      ((= ks 32) (s:toggle-play reel))
                      ((or (= ks (char-code #\r)) (= ks (char-code #\R))) (s:toggle-record reel))
                      ((= ks (char-code #\0)) (s:return-to-zero reel))
                      ((= ks #xff51) (s:rewind-jump reel 5))  ; Left arrow
                      ((= ks #xff53) (s:forward-jump reel 5)) ; Right arrow
                      ((or (= ks (char-code #\w)) (= ks (char-code #\W)))
                       (setf (s:session-waveform-open-p reel)
                             (not (s:session-waveform-open-p reel)))
                       (when (s:session-waveform-open-p reel)
                         (s:invalidate-take-peaks reel)))
                      ((<= (char-code #\1) ks (char-code #\6))
                       (setf (s:session-layer reel)
                             (svref +layer-ids+ (- ks (char-code #\1))))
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
                    (ignore-errors (s::set-toast reel (format nil "Key err: ~a" e)))))
                (if handled
                    (progn (ui-invalidate v) t)
                    (call-next-method)))
              (call-next-method)))
        (call-next-method))))

;;; ---------------------------------------------------------------------------
;;; Generix Application, Command & Live Session Poller Registration
;;; ---------------------------------------------------------------------------

(define-application deftape (:title "DEFTAPE · Portastudio 3240" :default-activity :dev)
  "Tape-first Common Lisp multitrack Portastudio workstation."
  (let* ((reel (s:open-reel :pipewire t))
         (ctrl (mc:open-midi-controller :auto-discover t))
         (v (make-instance 'portastudio-view
                           :reel reel
                           :atlas (spr:ensure-sprite-atlas)
                           :deck3d (d3:make-deck3d 264 82)))
         (app (make-instance 'deftape-app :view v)))
    (setf (s:session-midi-ctrl reel) ctrl
          (s:session-roto-status-text reel) (mc:midi-controller-status-text ctrl)
          (view-cell-w v) (max 6 (measure-text "M" :font :mono-small)))
    (ui-attach (ui-app-root app) v)
    app))

(defmethod win:app-window-closing :before ((app deftape-app) w)
  (declare (ignore w))
  (let ((reel (view-reel (app-view app))))
    (mc:close-midi-controller (s:session-midi-ctrl reel))
    (setf (s:session-midi-ctrl reel) nil)
    (s:close-reel reel)))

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
  "Return T when DEFTAPE requires high-rate repainting (playing/recording/head-motion/metering/MIDI TX burst)."
  (ignore-errors
    (let ((v (live-view session)))
      (when v
        (let ((reel (view-reel v)))
          (or (s:session-moving-p reel)
              (mc:midi-controller-tx-pending-p (s:session-midi-ctrl reel))))))))

(defun poll (session)
  "Session poller: pull atomic telemetry from C engine and MIDI/Roto-Control, repaint only on change."
  (ignore-errors
    (let ((v (live-view session)))
      (when v
        (let ((reel (view-reel v)))
          ;; Auto-attach MIDI/Roto-Control on first poll after live Tier 2 hot-reload
          (when (null (s:session-midi-ctrl reel))
            (mc:reconnect-midi-controller reel)
            (ui-invalidate v))
          (let ((c1 (s:poll-telemetry reel))
                (c2 (mc:poll-midi-controller (s:session-midi-ctrl reel) reel)))
            (when (or c1 c2)
              (ui-invalidate v))))))))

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

;;; ---------------------------------------------------------------------------
;;; Tier 2 Herbarium Live Package Metadata & Isolated Worker Self-Check
;;; ---------------------------------------------------------------------------

(defun deftape-package-version ()
  "Return the active DEFTAPE Tier 2 package SemVer string."
  "0.2.1")

(defun deftape-package-self-check ()
  "Headlessly verify DEFTAPE UI instantiation, PS1/PS2 3D deck rendering, sprite atlas,
source discovery, and VFD formatting inside an isolated Tier 2 worker."
  (let* ((reel (s:make-headless-reel "self-check"))
         (atlas (spr:ensure-sprite-atlas))
         (deck (d3:make-deck3d 264 82))
         (v (make-instance 'portastudio-view :reel reel :atlas atlas :deck3d deck))
         (app (make-instance 'deftape-app :view v))
         (root (ui-app-root app))
         (theme (active-theme))
         (canvas (make-rgba-canvas 1280 720))
         (src-root (eng:find-source-root)))
    (unwind-protect
         (progn
           (ui-attach root v)
           (ui-layout root 0 0 1280 720)
           (ui-render v canvas theme root)
           (let ((ok (and (typep app 'deftape-app)
                          (> (view-hit-count v) 40)
                          (not (null src-root))
                          (string= (s:session-vfd-text reel) "00:00:00.0"))))
             (unless ok
               (error "DEFTAPE self-check invariant failed (hits=~d src-root=~s)"
                      (view-hit-count v) src-root))
             (list :ok t
                   :app :deftape
                   :version (deftape-package-version)
                   :hit-count (view-hit-count v)
                   :fonts-ready (and (fnt:fonts-ready-p) t)
                   :source-root (namestring src-root))))
      (ignore-errors (destroy-rgba-canvas canvas)))))
