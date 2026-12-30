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
(defparameter +bus-colors+
  #(#x4AC8F0FF  ; Bus 1: Cyan   (OCTA A/B)
    #xF0A340FF  ; Bus 2: Amber  (OCTA C/D)
    #xB878FFFF  ; Bus 3: Violet (REVERB)
    #x38D982FF  ; Bus 4: Green
    #x56A4FFFF  ; Bus 5: Blue
    #xF06898FF  ; Bus 6: Rose
    #xF2D452FF  ; Bus 7: Gold
    #x4EF2C8FF)) ; Bus 8: Mint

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

(defconstant +hit-pool-size+ 1024)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (boundp '+max-hits+)
    (defconstant +max-hits+ 1024)))

(defclass portastudio-view (ui-node)
  ((reel :initarg :reel :accessor view-reel)
   (atlas :initarg :atlas :initform nil :accessor view-atlas)
   (deck3d :initarg :deck3d :initform nil :accessor view-deck3d)
   (hits :initform (let ((v (make-array +hit-pool-size+)))
                     (dotimes (i +hit-pool-size+ v) (setf (svref v i) (make-hit-box))))
         :accessor view-hits)
   (hit-count :initform 0 :accessor view-hit-count)
   ;; Dragging state (faders, knobs, sends, bus gain, waveform scrub)
   (drag-kind :initform nil :accessor view-drag-kind)
   (drag-idx :initform -1 :accessor view-drag-idx)
   (drag-bus :initform 0 :accessor view-drag-bus)
   (drag-x0 :initform 0 :accessor view-drag-x0)
   (drag-y0 :initform 0 :accessor view-drag-y0)
   (drag-w :initform 100 :accessor view-drag-w)
   (drag-h :initform 100 :accessor view-drag-h)
   (drag-val0 :initform 0.0f0 :accessor view-drag-val0)
   ;; Inline track / bus rename state
   (rename-idx :initform -1 :accessor view-rename-idx)
   (rename-bus :initform -1 :accessor view-rename-bus)
   (rename-buf :initform "" :accessor view-rename-buf)
   ;; Floating PipeWire Source Patch Popover state
   (patch-idx :initform -1 :accessor view-patch-idx)
   (patch-x :initform 0 :accessor view-patch-x)
   (patch-y :initform 0 :accessor view-patch-y)
   ;; Floating Per-Channel Sends Popover state
   (sends-idx :initform -1 :accessor view-sends-idx)
   (sends-x :initform 0 :accessor view-sends-x)
   (sends-y :initform 0 :accessor view-sends-y)
   ;; Full 8-Bus Send/Return Patchbay Matrix Overlay state
   (router-open-p :initform nil :accessor view-router-open-p)
   (router-layer :initform :active :accessor view-router-layer)
   (router-rows :initform (make-array eng:+max-tracks+ :element-type 'fixnum :initial-element 0)
                :reader view-router-rows)
   (draw-x :initform 0 :accessor view-draw-x)
   (draw-y :initform 0 :accessor view-draw-y)
   (cell-w :initform 7 :accessor view-cell-w))
  (:default-initargs :weight 1 :min-w 980 :min-h 580 :focusable-p t :id :deftape-deck))

(defclass deftape-app (ui-window-app)
  ((view :initarg :view :reader app-view))
  (:default-initargs :title "DEFTAPE · Portastudio 3240"))

(defun reset-hits (v)
  (let ((hits (view-hits v)))
    (when (< (length hits) +hit-pool-size+)
      (let ((nv (make-array +hit-pool-size+)))
        (dotimes (i +hit-pool-size+)
          (setf (svref nv i) (if (< i (length hits)) (svref hits i) (make-hit-box))))
        (setf (view-hits v) nv))))
  (setf (view-hit-count v) 0))

(defun push-hit (v x y w h kind &optional (arg1 0) (arg2 0))
  (let ((n (view-hit-count v))
        (hits (view-hits v)))
    (when (< n (length hits))
      (let ((hb (svref hits n)))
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

      ;; Row 4b: Per-Channel Sends Config Pill + 8-Bus Mini Color Level Bars
      ;; Left-click opens Channel Sends Popover; Right-click opens full 8-Bus Patchbay Matrix.
      (let* ((sx (+ x 5))
             (sw (- w 10))
             (sh (if compact-p 16 18))
             (sends-open (= idx (view-sends-idx v)))
             (any-hot nil))
        (dotimes (b eng:+aux-bus-count+)
          (when (> (s:track-aux-send tr b) 0.005f0)
            (setf any-hot t)))
        (canvas-fill-rect c sx ry sw sh (if sends-open #x143038FF #x10161EFF))
        (canvas-stroke-rect c sx ry sw sh 1 (cond (sends-open +vfd-cyan+)
                                                  (any-hot #x3C5668FF)
                                                  (t #x283444FF)))
        (if compact-p
            ;; Compact strip: 8 equal mini color bars across full width
            (let* ((bar-area (- sw 6))
                   (step (max 3 (floor bar-area eng:+aux-bus-count+)))
                   (bw (max 2 (- step 1)))
                   (max-h (- sh 4)))
              (dotimes (b eng:+aux-bus-count+)
                (let* ((sv (s:track-aux-send tr b))
                       (bx (+ sx 3 (* b step)))
                       (bh (round (* (min 1.0f0 sv) max-h)))
                       (bcol (svref +bus-colors+ b)))
                  (canvas-fill-rect c bx (+ ry 2) bw max-h #x18202AFF)
                  (when (> bh 0)
                    (canvas-fill-rect c bx (+ ry 2 (- max-h bh)) bw bh bcol)))))
            ;; Wide strip: "SND" label on left + 8 crisp color-coded mini bars on right
            (let* ((lbl-w 28)
                   (bars-x (+ sx lbl-w 4))
                   (bars-w (max 24 (- sw lbl-w 7)))
                   (step (max 3 (floor bars-w eng:+aux-bus-count+)))
                   (bw (max 2 (- step 2)))
                   (max-h (- sh 4)))
              (ui-txt c "SND" (+ sx 4) (+ ry 4)
                      (cond (sends-open +vfd-cyan+) (any-hot +slate-ink+) (t dim))
                      :role :ui-bold :px 9 :motif-p motif-p)
              (dotimes (b eng:+aux-bus-count+)
                (let* ((sv (s:track-aux-send tr b))
                       (bx (+ bars-x (* b step)))
                       (bh (round (* (min 1.0f0 sv) max-h)))
                       (bcol (svref +bus-colors+ b)))
                  (canvas-fill-rect c bx (+ ry 2) bw max-h #x18202AFF)
                  (when (> bh 0)
                    (canvas-fill-rect c bx (+ ry 2 (- max-h bh)) bw bh bcol))))))
        (push-hit v sx ry sw sh :open-sends idx 0)
        (incf ry (+ sh 4)))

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
             (roto-pip (cond (roto-ok :green) (roto-dev :amber) (t :off))))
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

        ;; Quick Hardware Send Bus Summary Row (Buses 1-3: Octa A/B, Octa C/D, Reverb)
        ;; Left-click opens full 8-Bus Patchbay Matrix; Right-click toggles PRE/POST on that bus.
        (let* ((b0 (s:session-aux-bus reel 0))
               (b1 (s:session-aux-bus reel 1))
               (b2 (s:session-aux-bus reel 2))
               (w3 (floor (- rw 6) 3))
               (x0 rx)
               (x1 (+ rx w3 3))
               (x2 (+ x1 w3 3))
               (w2 (- (+ rx rw) x2)))
          (paint-hw-btn v c x0 (+ cy 46) w3 20 (s:aux-bus-pill-text b0)
                        nil (if (>= (s:aux-bus-out-pair b0) 0) +accent-cyan-hi+ dim)
                        hi lo #x121C24FF :open-router-bus 0 0
                        :role :ui-bold :px 9 :motif-p motif-p)
          (paint-hw-btn v c x1 (+ cy 46) w3 20 (s:aux-bus-pill-text b1)
                        nil (if (>= (s:aux-bus-out-pair b1) 0) +accent-amber-hi+ dim)
                        hi lo #x1E1A12FF :open-router-bus 1 0
                        :role :ui-bold :px 9 :motif-p motif-p)
          (paint-hw-btn v c x2 (+ cy 46) w2 20 (s:aux-bus-pill-text b2)
                        nil (if (>= (s:aux-bus-out-pair b2) 0) #xD8B0FFFF dim)
                        hi lo #x1C1428FF :open-router-bus 2 0
                        :role :ui-bold :px 9 :motif-p motif-p))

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
;;; Floating Per-Channel Sends Popover (All 8 Hardware Send Buses for Track X)
;;; ---------------------------------------------------------------------------

(defun paint-channel-sends-popover (v c win-x win-y win-w win-h reel motif-p chrome-ramp)
  (let ((idx (view-sends-idx v)))
    (when (and (not (view-router-open-p v))
               (<= 0 idx (1- eng:+max-tracks+)))
      (let* ((tr (svref (s:session-tracks reel) idx))
             (st-p (s:track-state-stereo-head-p tr))
             (pw 286)
             (row-h 25)
             (ph (+ 58 (* eng:+aux-bus-count+ row-h)))
             (px (max (+ win-x 8) (min (+ win-x win-w (- pw) -8) (view-sends-x v))))
             (py (max (+ win-y 8) (min (+ win-y win-h (- ph) -8) (view-sends-y v))))
             (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
             (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
             (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
             (btn-base (if motif-p #x8C9CA9FF #x2B3442FF))
             (ry (+ py 6)))
        (canvas-fill-drop-shadow c px py pw ph :offset-x 4 :offset-y 5 :spread 5 :alpha 155)
        (canvas-fill-machined-bevel c px py pw ph #x1A212BFF hi lo :bevel 1 :hairline-p t :sheen-p nil)
        (canvas-stroke-rect c px py pw ph 1 +vfd-cyan+)
        (push-hit v px py pw ph :sends-noop 0 0)

        ;; Header: Channel label + MATRIX button + CLR button
        (draw-clipped-text c (if st-p (s:track-state-stereo-num-text tr) (s:track-state-num-text tr))
                           (+ px 8) (+ ry 2) 46 +accent-amber+ :role :ui-bold :px 10 :motif-p motif-p)
        (draw-clipped-text c (s:track-state-name tr)
                           (+ px 56) (+ ry 2) (- pw 158) +vfd-cyan+ :role :ui-bold :px 11 :motif-p motif-p)
        (paint-hw-btn v c (+ px pw -96) ry 54 18 "MATRIX" nil +vfd-cyan+ hi lo btn-base :open-router-from-sends 0 0
                      :role :ui-bold :px 9 :motif-p motif-p)
        (paint-hw-btn v c (+ px pw -39) ry 33 18 "CLR" nil +accent-red-hi+ hi lo btn-base :clear-track-sends idx 0
                      :role :ui-bold :px 9 :motif-p motif-p)
        (incf ry 23)
        (canvas-draw-groove c (+ px 6) ry (- pw 12) :hi-rgba #x3D495AFF :lo-rgba #x0A0E14FF)
        (incf ry 5)

        ;; 8 Send Bus Rows
        (dotimes (b eng:+aux-bus-count+)
          (let* ((ab (s:session-aux-bus reel b))
                 (bcol (svref +bus-colors+ b))
                 (active-out (>= (s:aux-bus-out-pair ab) 0))
                 (guarded (s:track-return-guard-p reel idx b))
                 (sv (s:track-aux-send tr b))
                 (sl-x (+ px 154))
                 (sl-w (- pw 162))
                 (sl-h 19))
            ;; Bus color swatch + Bus Name + Target Out tag
            (canvas-fill-rect c (+ px 8) (+ ry 3) 4 15 (if active-out bcol #x354150FF))
            (draw-clipped-text c (s:aux-bus-name ab) (+ px 16) (+ ry 2) 76
                               (if active-out ink +slate-muted+) :role :ui-bold :px 10 :motif-p motif-p)
            (draw-clipped-text c (s:aux-bus-target-text ab) (+ px 94) (+ ry 3) 56
                               (if active-out +slate-dim+ #x4E5B6BFF) :role :ui :px 9 :motif-p motif-p)
            (if guarded
                (progn
                  (canvas-fill-rect c sl-x (+ ry 1) sl-w sl-h #x2C1419FF)
                  (canvas-stroke-rect c sl-x (+ ry 1) sl-w sl-h 1 +accent-red+)
                  (ui-txt c "RET GUARD" (+ sl-x 22) (+ ry 4) +accent-red-hi+ :role :ui-bold :px 9 :motif-p motif-p))
                (let* ((clamped (max 0.0f0 (min 1.0f0 sv)))
                       (hot (> clamped 0.005f0))
                       (fill-w (round (* clamped (max 0 (- sl-w 4)))))
                       (pct-txt (s:track-aux-send-text tr b)))
                  (canvas-fill-rect c sl-x (+ ry 1) sl-w sl-h #x0B1017FF)
                  (canvas-stroke-rect c sl-x (+ ry 1) sl-w sl-h 1 (if hot bcol #x2A3646FF))
                  (when (> fill-w 0)
                    (canvas-fill-rect c (+ sl-x 2) (+ ry 3) fill-w (- sl-h 4)
                                      (if active-out bcol #x475567FF)))
                  (let* ((tw (ui-txt-w c pct-txt :role :ui-bold :px 9 :motif-p motif-p))
                         (tx (+ sl-x (max 3 (floor (- sl-w tw) 2)))))
                    (when hot
                      (canvas-fill-rect c (- tx 3) (+ ry 3) (+ tw 6) 13 #x080D12CC))
                    (ui-txt c pct-txt tx (+ ry 4) (if hot +white+ +slate-dim+) :role :ui-bold :px 9 :motif-p motif-p))
                  (push-hit v sl-x (+ ry 1) sl-w sl-h :send-slider idx b)))
            (incf ry row-h)))

        ;; Footer hint
        (canvas-draw-groove c (+ px 6) (+ ry 1) (- pw 12) :hi-rgba #x3D495AFF :lo-rgba #x0A0E14FF)
        (draw-clipped-text c "Drag: level | R: 0% | MATRIX: outs"
                           (+ px 8) (+ ry 6) (- pw 16) +slate-dim+ :role :ui :px 9 :motif-p motif-p)))))

;;; ---------------------------------------------------------------------------
;;; Full 8-Bus Send/Return Patchbay Matrix Overlay (ROUTES / Hotkey P)
;;; ---------------------------------------------------------------------------

(defun %compute-router-rows (v reel)
  "Fill (VIEW-ROUTER-ROWS V) with visible non-slave track indices for VIEW-ROUTER-LAYER; return count."
  (let ((rows (view-router-rows v))
        (tracks (s:session-tracks reel))
        (layer (view-router-layer v))
        (cnt 0))
    (flet ((add-row (i)
             (when (< cnt eng:+max-tracks+)
               (setf (aref rows cnt) i)
               (incf cnt))))
      (if (eq layer :active)
          (progn
            (dotimes (i eng:+max-tracks+)
              (let ((tr (svref tracks i))
                    (is-r (and (> i 0) (s:track-state-stereo-head-p (svref tracks (1- i))))))
                (unless is-r
                  (let ((any-send nil))
                    (dotimes (b eng:+aux-bus-count+)
                      (when (> (s:track-aux-send tr b) 0.005f0)
                        (setf any-send t)))
                    (when (or (s:track-state-patched-p tr)
                              (s:track-state-armed-p tr)
                              (s:track-state-mon-p tr)
                              any-send)
                      (add-row i))))))
            (when (zerop cnt)
              (dotimes (i 8) (add-row i))))
          (multiple-value-bind (start end)
              (case layer
                (:b1 (values 0 8))
                (:b2 (values 8 16))
                (:b3 (values 16 24))
                (:b4 (values 24 32))
                (:pw (values 32 36))
                (otherwise (values 0 8)))
            (loop for i from start below end
                  for is-r = (and (> i 0) (s:track-state-stereo-head-p (svref tracks (1- i))))
                  unless is-r do (add-row i)))))
    cnt))

(defun paint-router-overlay (v c win-x win-y win-w win-h reel motif-p chrome-ramp)
  (when (view-router-open-p v)
    (let* ((ox (+ win-x 20))
           (oy (+ win-y 18))
           (ow (max 880 (- win-w 40)))
           (oh (max 500 (- win-h 36)))
           (hi (if motif-p (bevel-ramp-hi chrome-ramp) +slate-hi+))
           (lo (if motif-p (bevel-ramp-lo chrome-ramp) +slate-lo+))
           (ink (if motif-p (bevel-ramp-fg chrome-ramp) +slate-ink+))
           (dim (if motif-p #x24303AFF +slate-dim+))
           (btn-base (if motif-p #x8C9CA9FF #x2B3442FF))
           (tracks (s:session-tracks reel))
           (label-w 164)
           (gap 4)
           (grid-x (+ ox 10))
           (grid-w (- ow 20))
           (col-w (max 76 (floor (- grid-w label-w (* gap eng:+aux-bus-count+)) eng:+aux-bus-count+)))
           (ry (+ oy 8)))
      ;; Dimmed backdrop intercepts clicks outside the overlay
      (canvas-fill-rect c win-x win-y win-w win-h #x05080DC8)
      (push-hit v win-x win-y win-w win-h :close-router 0 0)

      ;; Main machined Patchbay panel
      (canvas-fill-drop-shadow c ox oy ow oh :offset-x 0 :offset-y 6 :spread 8 :alpha 180)
      (canvas-fill-machined-bevel c ox oy ow oh #x161C25FF hi lo :bevel 2 :hairline-p t :sheen-p nil)
      (canvas-stroke-rect c ox oy ow oh 1 +vfd-cyan+)
      (push-hit v ox oy ow oh :router-noop 0 0)

      ;; Title bar + Bank Filter Tabs + Close button
      (ui-txt c "SEND / RETURN PATCHBAY" (+ ox 12) (+ ry 3) +vfd-cyan+ :role :brand :px 10 :motif-p motif-p)
      (let ((tx (+ ox 236))
            (rlayer (view-router-layer v)))
        (dotimes (i 6)
          (let* ((lid (svref +layer-ids+ i))
                 (lbl (if (zerop i) "ACTIVE" (svref +layer-labels+ i)))
                 (act (eq rlayer lid))
                 (bw (+ 14 (ui-txt-w c lbl :role :ui-bold :px 10 :motif-p motif-p))))
            (paint-hw-btn v c tx ry bw 20 lbl (when act (if (eq lid :active) +vfd-cyan+ +accent-blue+))
                          ink hi lo btn-base :router-layer i 0 :role :ui-bold :px 10 :motif-p motif-p)
            (incf tx (+ bw 4)))))
      (paint-hw-btn v c (+ ox ow -84) ry 74 20 "CLOSE" nil +accent-amber-hi+ hi lo btn-base :close-router 0 0
                    :role :ui-bold :px 10 :motif-p motif-p)
      (incf ry 27)
      (canvas-draw-groove c (+ ox 8) ry (- ow 16) :hi-rgba #x3D495AFF :lo-rgba #x080C12FF)
      (incf ry 6)

      ;; Top Row: 8 Output Bus Header Cards aligned directly above the 8 Matrix Columns
      (let ((card-h 102))
        ;; Top-left corner info card
        (canvas-fill-rect c grid-x ry label-w card-h #x10161EFF)
        (canvas-stroke-rect c grid-x ry label-w card-h 1 #x283444FF)
        (ui-txt c "INPUT -> BUS" (+ grid-x 8) (+ ry 8) +accent-amber+ :role :brand :px 9 :motif-p motif-p)
        (draw-clipped-text c "Name: Rename Bus" (+ grid-x 8) (+ ry 28) (- label-w 14) dim :role :ui :px 9 :motif-p motif-p)
        (draw-clipped-text c "Out: Cycle AF16Rig" (+ grid-x 8) (+ ry 43) (- label-w 14) dim :role :ui :px 9 :motif-p motif-p)
        (draw-clipped-text c "ST/M: Stereo/Mono" (+ grid-x 8) (+ ry 58) (- label-w 14) dim :role :ui :px 9 :motif-p motif-p)
        (draw-clipped-text c "RET: Loop Guard" (+ grid-x 8) (+ ry 73) (- label-w 14) dim :role :ui :px 9 :motif-p motif-p)
        (draw-clipped-text c "Drag: Send | R: 0%" (+ grid-x 8) (+ ry 87) (- label-w 14) +vfd-dim+ :role :ui :px 9 :motif-p motif-p)

        ;; 8 Bus Cards
        (dotimes (b eng:+aux-bus-count+)
          (let* ((ab (s:session-aux-bus reel b))
                 (cx (+ grid-x label-w gap (* b (+ col-w gap))))
                 (bcol (svref +bus-colors+ b))
                 (active-out (>= (s:aux-bus-out-pair ab) 0))
                 (renaming-p (= b (view-rename-bus v))))
            (canvas-fill-machined-bevel c cx ry col-w card-h
                                        (if active-out #x1D2430FF #x131820FF) hi lo
                                        :bevel 1 :hairline-p t :sheen-p nil
                                        :accent-top-rgba (if active-out bcol #x344050FF))
            ;; Row 1: Inline-renameable Bus Name
            (let ((ny (+ ry 6)))
              (if renaming-p
                  (let* ((buf (view-rename-buf v))
                         (tw (ui-txt-w c buf :role :ui-bold :px 10 :motif-p motif-p)))
                    (canvas-fill-rect c (+ cx 4) ny (- col-w 8) 17 #x081318FF)
                    (canvas-stroke-rect c (+ cx 4) ny (- col-w 8) 17 1 +vfd-cyan+)
                    (draw-clipped-text c buf (+ cx 7) (+ ny 2) (- col-w 14) +vfd-cyan+ :role :ui-bold :px 10 :motif-p motif-p)
                    (canvas-fill-rect c (min (+ cx col-w -8) (+ cx 8 tw)) (+ ny 3) 2 11 +vfd-cyan+))
                  (progn
                    (draw-clipped-text c (s:aux-bus-name ab) (+ cx 6) (+ ny 2) (- col-w 12)
                                       (if active-out bcol dim) :role :ui-bold :px 11 :motif-p motif-p)
                    (push-hit v (+ cx 4) ny (- col-w 8) 17 :rename-bus b 0))))

            ;; Row 2: AF16Rig Target Output Picker (L-click next, R-click prev)
            (paint-hw-btn v c (+ cx 4) (+ ry 25) (- col-w 8) 19 (s:aux-bus-target-text ab)
                          nil (if active-out +white+ +slate-muted+) hi lo
                          (if active-out #x14222DFF #x10151DFF) :cycle-aux-out b 0
                          :role :ui-bold :px 9 :motif-p motif-p)

            ;; Row 3: ST/M | PRE/PST | RET:xx
            (let* ((mry (+ ry 47))
                   (st-w 24)
                   (pre-w 28)
                   (ret-x (+ cx 4 st-w 2 pre-w 2))
                   (ret-w (max 28 (- (+ cx col-w -4) ret-x)))
                   (has-ret (>= (s:aux-bus-return-track ab) 0)))
              (paint-hw-btn v c (+ cx 4) mry st-w 18 (if (s:aux-bus-mono-p ab) "M" "ST")
                            (when (s:aux-bus-mono-p ab) +accent-amber+) ink hi lo btn-base :toggle-aux-mono b 0
                            :role :ui-bold :px 9 :motif-p motif-p)
              (paint-hw-btn v c (+ cx 4 st-w 2) mry pre-w 18 (if (s:aux-bus-pre-p ab) "PRE" "PST")
                            (when (s:aux-bus-pre-p ab) +accent-cyan+) ink hi lo btn-base :toggle-aux-pre b 0
                            :role :ui-bold :px 8 :motif-p motif-p)
              (paint-hw-btn v c ret-x mry ret-w 18 (s:aux-bus-return-text ab)
                            (when has-ret +accent-red+) ink hi lo btn-base :cycle-aux-return b 0
                            :role :ui-bold :px 8 :motif-p motif-p))

            ;; Row 4: Bus Master Gain bar (0..150%) + Live L/R output peak meter
            (let* ((gy (+ ry 69))
                   (gx (+ cx 4))
                   (gw (- col-w 8))
                   (gh 16)
                   (pct (max 0.0f0 (min 1.0f0 (/ (the single-float (s:aux-bus-gain ab)) 1.5f0))))
                   (fw (round (* pct (max 0 (- gw 4)))))
                   (gtxt (s:aux-bus-gain-text ab))
                   (tw (ui-txt-w c gtxt :role :ui-bold :px 9 :motif-p motif-p)))
              (canvas-fill-rect c gx gy gw gh #x0B1017FF)
              (canvas-stroke-rect c gx gy gw gh 1 #x2A3646FF)
              (when (> fw 0)
                (canvas-fill-rect c (+ gx 2) (+ gy 2) fw (- gh 4) (if active-out bcol #x475567FF)))
              (let ((gtx (+ gx (max 3 (floor (- gw tw) 2)))))
                (canvas-fill-rect c (- gtx 3) (+ gy 2) (+ tw 6) (- gh 4) #x080D12CC)
                (ui-txt c gtxt gtx (+ gy 2) +white+ :role :ui-bold :px 9 :motif-p motif-p))
              (push-hit v gx gy gw gh :bus-gain b 0)
              ;; Thin live L/R output peak strip underneath gain bar
              (let* ((my (+ gy gh 3))
                     (pl (min 1.0f0 (max 0.0f0 (the single-float (s:aux-bus-peak-l ab)))))
                     (pr (min 1.0f0 (max 0.0f0 (the single-float (s:aux-bus-peak-r ab)))))
                     (wl (round (* pl gw)))
                     (wr (round (* pr gw))))
                (canvas-fill-rect c gx my gw 3 #x0B1017FF)
                (canvas-fill-rect c gx (+ my 4) gw 3 #x0B1017FF)
                (when (> wl 0) (canvas-fill-rect c gx my wl 3 (if (> pl 0.85f0) +accent-red+ +accent-green+)))
                (when (> wr 0) (canvas-fill-rect c gx (+ my 4) wr 3 (if (> pr 0.85f0) +accent-red+ +accent-green+)))))))
        (incf ry (+ card-h 6)))

      ;; Bottom Grid: Input Track Rows x 8 Bus Columns
      (let* ((rcnt (%compute-router-rows v reel))
             (rows (view-router-rows v))
             (avail-h (max 120 (- (+ oy oh -24) ry)))
             (max-rows (min rcnt (max 1 (floor avail-h 24))))
             (row-h (min 34 (max 24 (floor avail-h (max 1 max-rows))))))
        (dotimes (ri max-rows)
          (let* ((tidx (aref rows ri))
                 (tr (svref tracks tidx))
                 (st-p (s:track-state-stereo-head-p tr))
                 (y0 (+ ry (* ri row-h)))
                 (ch (- row-h 3)))
            ;; Row label cell: Ch badge + Track Name + Source Tag
            (canvas-fill-rect c grid-x y0 label-w ch (if (evenp ri) #x1B222DFF #x171D27FF))
            (canvas-stroke-rect c grid-x y0 label-w ch 1 #x283444FF)
            (canvas-fill-rect c (+ grid-x 3) (+ y0 3) (if st-p 44 24) (- ch 6) +slate-well+)
            (ui-txt c (if st-p (s:track-state-stereo-num-text tr) (s:track-state-num-text tr))
                    (+ grid-x 6) (+ y0 (floor (- ch 10) 2))
                    (if st-p +accent-cyan+ +accent-amber+) :role :ui-bold :px 9 :motif-p motif-p)
            (draw-clipped-text c (s:track-state-name tr)
                               (+ grid-x (if st-p 51 31)) (+ y0 3) (- label-w (if st-p 55 35))
                               ink :role :ui-bold :px 10 :motif-p motif-p)
            (when (>= ch 25)
              (draw-clipped-text c (s:track-state-source-label tr)
                                 (+ grid-x (if st-p 51 31)) (+ y0 15) (- label-w (if st-p 55 35))
                                 +slate-muted+ :role :ui :px 8 :motif-p motif-p))

            ;; 8 Matrix Send Cells (aligned directly under Bus Cards 0..7)
            (dotimes (b eng:+aux-bus-count+)
              (let* ((ab (s:session-aux-bus reel b))
                     (cx (+ grid-x label-w gap (* b (+ col-w gap))))
                     (bcol (svref +bus-colors+ b))
                     (active-out (>= (s:aux-bus-out-pair ab) 0))
                     (guarded (s:track-return-guard-p reel tidx b))
                     (sv (s:track-aux-send tr b)))
                (if guarded
                    (progn
                      (canvas-fill-rect c cx y0 col-w ch #x2B1318FF)
                      (canvas-stroke-rect c cx y0 col-w ch 1 +accent-red+)
                      (let* ((lbl "RET GUARD")
                             (tw (ui-txt-w c lbl :role :ui-bold :px 9 :motif-p motif-p)))
                        (ui-txt c lbl (+ cx (max 3 (floor (- col-w tw) 2)))
                                (+ y0 (floor (- ch 10) 2)) +accent-red-hi+ :role :ui-bold :px 9 :motif-p motif-p)))
                    (let* ((clamped (max 0.0f0 (min 1.0f0 sv)))
                           (hot (> clamped 0.005f0))
                           (fw (round (* clamped (max 0 (- col-w 4)))))
                           (ptxt (s:track-aux-send-text tr b))
                           (tw (ui-txt-w c ptxt :role :ui-bold :px 9 :motif-p motif-p)))
                      (canvas-fill-rect c cx y0 col-w ch (if (evenp ri) #x0D1219FF #x0A0F15FF))
                      (canvas-stroke-rect c cx y0 col-w ch 1 (if hot bcol #x222C3AFF))
                      (when (> fw 0)
                        (canvas-fill-rect c (+ cx 2) (+ y0 2) fw (- ch 4)
                                          (if active-out bcol #x475567FF)))
                      (let ((ptx (+ cx (max 3 (floor (- col-w tw) 2)))))
                        (when hot
                          (canvas-fill-rect c (- ptx 3) (+ y0 (floor (- ch 13) 2)) (+ tw 6) 13 #x080D12CC))
                        (ui-txt c ptxt ptx (+ y0 (floor (- ch 10) 2))
                                (if hot +white+ #x495666FF)
                                :role :ui-bold :px 9 :motif-p motif-p))
                      (push-hit v cx y0 col-w ch :send-slider tidx b))))))))

      ;; Overlay footer bar
      (let ((fy (+ oy oh -20)))
        (canvas-draw-groove c (+ ox 8) (- fy 2) (- ow 16) :hi-rgba #x2B3646FF :lo-rgba #x070A0EFF)
        (draw-clipped-text c
                           (if (>= (view-rename-bus v) 0)
                               "Renaming Aux Bus: type name (syncs live to Roto-Control OLEDs), Enter to save, Esc to cancel"
                               "All 8 Bus names & send levels sync live to Roto-Control Mix Mode | R-Click cell: 0% | R-Click Out: Prev | Esc: Close")
                           (+ ox 12) (+ fy 2) (- ow 24)
                           (if (>= (view-rename-bus v) 0) +vfd-cyan+ +slate-dim+)
                           :role :ui :px 9 :motif-p motif-p)))))

;;; ---------------------------------------------------------------------------
;;; Studio Eurorack Tuner Overlay (Rack Overlay, Multi-Osc Strip, Big Desk)
;;; ---------------------------------------------------------------------------

(defun tuner-state-color (has-pitch locked-p cents)
  "Return high-contrast VFD color for current pitch state."
  (cond
    ((not has-pitch) +slate-muted+)
    (locked-p +accent-green+)
    ((>= (abs cents) 15.0f0) +accent-red+)
    ((minusp cents) +accent-amber+)
    (t +accent-cyan+)))

(defun tuner-state-dim-color (has-pitch locked-p cents)
  (cond
    ((not has-pitch) #x1A222CFF)
    (locked-p #x165232FF)
    ((>= (abs cents) 15.0f0) #x5A1C20FF)
    ((minusp cents) #x5C3D14FF)
    (t #x154A60FF)))

(defun paint-tuner-strobe (c x y w h ts has-pitch locked-p cents)
  "Draw Peterson-style dual-band animated VFD strobe + bottom precision cents scale & needle."
  (let* ((col (tuner-state-color has-pitch locked-p cents))
         (dim (tuner-state-dim-color has-pitch locked-p cents))
         (tol (s:tuner-tol-cents ts))
         (cx (+ x (floor w 2)))
         (lock-px (max 3 (round (* (/ tol 50.0f0) (* 0.48f0 (float w 1.0f0)))))))
    (canvas-fill-rect c x y w h #x03070BFF)
    ;; Center in-tune lock zone
    (canvas-fill-rect c (- cx lock-px) (+ y 1) (* lock-px 2) (- h 2)
                      (if locked-p #x113A24FF #x0A1C1EFF))
    (let* ((b1-y (+ y 6))
           (b1-h (max 12 (floor (* h 34) 100)))
           (b2-y (+ b1-y b1-h 6))
           (b2-h (max 10 (floor (* h 30) 100)))
           (b3-y (+ b2-y b2-h 7))
           (b3-h (max 10 (- (+ y h -5) b3-y))))
      ;; Band 1 (Coarse 12-seg strobe)
      (let* ((segs1 12)
             (sw1 (/ (float w 1.0f0) (float segs1 1.0f0)))
             (off1 (s:tuner-strobe-coarse ts))
             (bar-w1 (max 4 (round (* sw1 0.52f0)))))
        (loop for i from -1 to (1+ segs1) do
          (let* ((bx (+ x (round (* (+ (float i 1.0f0) off1) sw1))))
                 (x0 (max (+ x 2) bx))
                 (x1 (min (+ x w -2) (+ bx bar-w1))))
            (when (> x1 x0)
              (canvas-fill-rect c x0 b1-y (- x1 x0) b1-h dim)
              (canvas-fill-rect c x0 b1-y (- x1 x0) (min 4 b1-h) col)))))
      ;; Band 2 (Fine 24-seg strobe)
      (let* ((segs2 24)
             (sw2 (/ (float w 1.0f0) (float segs2 1.0f0)))
             (off2 (s:tuner-strobe-fine ts))
             (bar-w2 (max 3 (round (* sw2 0.44f0)))))
        (loop for i from -1 to (1+ segs2) do
          (let* ((bx (+ x (round (* (+ (float i 1.0f0) off2) sw2))))
                 (x0 (max (+ x 2) bx))
                 (x1 (min (+ x w -2) (+ bx bar-w2))))
            (when (> x1 x0)
              (canvas-fill-rect c x0 b2-y (- x1 x0) b2-h col)))))
      ;; Band 3 (Precision cents scale + deviation bar + needle)
      (canvas-fill-rect c (+ x 2) b3-y (- w 4) b3-h #x0B141BFF)
      (loop for tick from -45 to 45 by 5 do
        (let ((tx (+ cx (round (* (/ (float tick 1.0f0) 50.0f0) (* 0.48f0 (float w 1.0f0))))))
              (th (cond ((zerop tick) b3-h)
                        ((zerop (mod tick 10)) (max 4 (floor (* b3-h 7) 10)))
                        (t (max 3 (floor (* b3-h 4) 10))))))
          (canvas-fill-rect c tx b3-y 1 th
                            (cond ((zerop tick) +accent-green+)
                                  ((zerop (mod tick 10)) #x44626EFF)
                                  (t #x243640FF)))))
      (when has-pitch
        (let* ((clamped (max -50.0f0 (min 50.0f0 cents)))
               (nx (+ cx (round (* (/ clamped 50.0f0) (* 0.48f0 (float w 1.0f0))))))
               (bx0 (min cx nx))
               (bw (max 2 (abs (- nx cx)))))
          (canvas-fill-rect c bx0 (+ b3-y 3) bw (max 2 (- b3-h 6)) col)
          (canvas-fill-rect c (- nx 1) (+ y 2) 3 (- h 4) +white+))))
    ;; Center hairline & lock frame
    (canvas-fill-rect c cx (+ y 1) 1 (- h 2) (if locked-p +accent-green+ #x88A8B8AA))
    (canvas-stroke-rect c x y w h (if locked-p 2 1) (if locked-p +accent-green+ #x203640FF))))

(defun paint-tuner-scope (c x y w h ts has-pitch)
  "Draw live 128-sample triggered oscilloscope trace of the focused oscillator."
  (let* ((scope (s:tuner-scope-buf ts))
         (cy (+ y (floor h 2)))
         (amp (max 6.0f0 (* 0.40f0 (float h 1.0f0)))))
    (canvas-fill-rect c x y w h #x03070BFF)
    ;; Graticule
    (canvas-fill-rect c (+ x 1) cy (- w 2) 1 #x162932FF)
    (canvas-fill-rect c (+ x (floor w 2)) (+ y 1) 1 (- h 2) #x162932FF)
    (when has-pitch
      (let ((prev-py cy))
        (dotimes (k eng:+tuner-scope-len+)
          (let* ((sx (+ x 2 (floor (* k (- w 4)) (max 1 (1- eng:+tuner-scope-len+)))))
                 (sv (max -1.0f0 (min 1.0f0 (aref scope k))))
                 (py (max (+ y 2) (min (+ y h -3) (- cy (round (* sv amp)))))))
            (if (zerop k)
                (canvas-fill-rect c sx py 2 2 +vfd-cyan+)
                (let ((y0 (min prev-py py))
                      (y1 (max prev-py py)))
                  (canvas-fill-rect c sx y0 2 (max 2 (1+ (- y1 y0))) +vfd-cyan+)))
            (setf prev-py py)))))
    (canvas-stroke-rect c x y w h 1 #x203640FF)))

(defun paint-tuner-multi-cards (v c x y w h reel ts motif-p)
  "Draw 4 live simultaneous Multi-Oscillator tuner cards (click any card to focus)."
  (let* ((gap 8)
         (cw (floor (- w (* gap 3)) 4))
         (focus (s:tuner-focus-slot ts))
         (tracks (s:session-tracks reel))
         (tv (s:tuner-tracks ts)))
    (dotimes (slot eng:+tuner-slots+)
      (let* ((cx (+ x (* slot (+ cw gap))))
             (ti (aref tv slot))
             (tr (and (<= 0 ti (1- eng:+max-tracks+)) (svref tracks ti)))
             (midi (s:tuner-slot-midi ts slot))
             (has-p (>= midi 0))
             (cents (s:tuner-slot-cents ts slot))
             (hz (s:tuner-slot-hz ts slot))
             (locked (s:tuner-slot-locked-p ts slot))
             (sel-p (= slot focus))
             (col (tuner-state-color has-p locked cents))
             (pip-col (cond ((not has-p) :off)
                            (locked :green)
                            ((>= (abs cents) 15.0f0) :red)
                            ((minusp cents) :amber)
                            (t :cyan))))
        (canvas-fill-rect c cx y cw h +slate-vfd-well+)
        (canvas-stroke-rect c cx y cw h (if sel-p 2 1)
                            (cond (sel-p +vfd-cyan+)
                                  (locked +accent-green+)
                                  (t #x263848FF)))
        ;; Card click-to-focus hit (pushed before mini < / > buttons so buttons take priority)
        (push-hit v cx y cw h :tuner-select-slot slot 0)
        ;; Header: CH XX Name + < > cycle buttons + lock pip
        (let ((hdr (if tr (format nil "CH~2,'0d ~a" (1+ ti) (s:track-state-name tr)) "OFF")))
          (draw-clipped-text c hdr (+ cx 8) (+ y 6) (- cw 56) (if sel-p +vfd-cyan+ +slate-dim+)
                             :role :ui-bold :px 10 :motif-p motif-p))
        (paint-hw-btn v c (+ cx cw -46) (+ y 4) 15 15 "<" nil +slate-ink+ +slate-hi+ +slate-lo+
                      #x18212BFF :tuner-cycle-slot slot -1 :role :ui-bold :px 9 :motif-p motif-p)
        (paint-hw-btn v c (+ cx cw -29) (+ y 4) 15 15 ">" nil +slate-ink+ +slate-hi+ +slate-lo+
                      #x18212BFF :tuner-cycle-slot slot 1 :role :ui-bold :px 9 :motif-p motif-p)
        (canvas-blit-rgba c (spr:led-pip-sprite (view-atlas v) pip-col)
                          spr:+pip-size+ spr:+pip-size+ (+ cx cw -12) (+ y 7) 8 8 :linear-p t)
        ;; Note + Cents
        (let ((note-str (if has-p (s:tuner-note-name midi) "--"))
              (cents-str (if has-p (format nil "~,1@fc" cents) "---")))
          (ui-txt c note-str (+ cx 9) (+ y 24) col :role :ui-bold :px 22 :motif-p motif-p)
          (let ((ctw (ui-txt-w c cents-str :role :ui-bold :px 13 :motif-p motif-p)))
            (ui-txt c cents-str (+ cx cw -9 (- ctw)) (+ y 31) col :role :ui-bold :px 13 :motif-p motif-p)))
        ;; Mini center-zero bar
        (let* ((bx (+ cx 8))
               (by (+ y 53))
               (bw (- cw 16))
               (bh 10)
               (mid (+ bx (floor bw 2))))
          (canvas-fill-rect c bx by bw bh #x0C151DFF)
          (canvas-stroke-rect c bx by bw bh 1 #x20323FFF)
          (canvas-fill-rect c mid by 2 bh #x38D982AA)
          (when has-p
            (let ((px (+ mid (round (* (/ (max -50.0f0 (min 50.0f0 cents)) 50.0f0)
                                       (* 0.46f0 (float bw 1.0f0)))))))
              (canvas-fill-rect c (- px 4) (+ by 1) 8 (- bh 2) col))))
        ;; Footer: Hz + Role tag
        (let ((hz-str (if has-p (format nil "~,1f Hz" hz) "No signal"))
              (tag (cond ((and (eq (s:tuner-ref-mode ts) :rel) (zerop slot)) "REF")
                         (sel-p "FOCUS")
                         (locked "LOCK")
                         (t ""))))
          (ui-txt c hz-str (+ cx 8) (+ y h -17) +slate-dim+ :role :ui :px 10 :motif-p motif-p)
          (when (plusp (length tag))
            (let ((tw (ui-txt-w c tag :role :ui-bold :px 9 :motif-p motif-p)))
              (ui-txt c tag (+ cx cw -8 (- tw)) (+ y h -16)
                      (if sel-p +vfd-cyan+ +accent-green+) :role :ui-bold :px 9 :motif-p motif-p))))))))

(defun paint-tuner-overlay (v c x y w h reel motif-p ramp)
  "Draw DEFTAPE's floating Studio Eurorack Tuner (Rack Overlay, Multi-Osc Strip, or Big Desk mode)."
  (when (s:session-tuner-open-p reel)
    (let* ((ts (s:session-tuner reel))
           (mode (s:tuner-view-mode ts))
           (focus (s:tuner-focus-slot ts))
           (ti (aref (s:tuner-tracks ts) focus))
           (tr (and (<= 0 ti (1- eng:+max-tracks+)) (svref (s:session-tracks reel) ti)))
           (midi (s:tuner-slot-midi ts focus))
           (has-p (>= midi 0))
           (cents (s:tuner-slot-cents ts focus))
           (hz (s:tuner-slot-hz ts focus))
           (thz (s:tuner-slot-target-hz ts focus))
           (conf (s:tuner-slot-conf ts focus))
           (rms (s:tuner-slot-rms ts focus))
           (locked (s:tuner-slot-locked-p ts focus))
           (col (tuner-state-color has-p locked cents))
           (bg (if motif-p (bevel-ramp-base ramp) +slate-panel+))
           (hi (if motif-p (bevel-ramp-hi ramp) +slate-hi+))
           (lo (if motif-p (bevel-ramp-lo ramp) +slate-lo+))
           (ink (if motif-p #x1B222CFF +slate-ink+))
           (dim (if motif-p #x4D5868FF +slate-dim+))
           (btn-base (if motif-p (bevel-ramp-sel ramp) #x252D38FF))
           (ow (case mode
                 (:desk  (max 760 (- w 24)))
                 (:multi (min 1040 (max 760 (- w 32))))
                 (otherwise (min 960 (max 720 (- w 44))))))
           (oh (case mode
                 (:desk  (max 420 (- h 36)))
                 (:multi (min 454 (max 390 (- h 44))))
                 (otherwise (min 338 (max 296 (- h 64))))))
           (ox (+ x (floor (- w ow) 2)))
           (oy (+ y (floor (- h oh) 2))))
      ;; Translucent backdrop (click outside closes)
      (canvas-fill-rect c x y w h #x05080DC8)
      (push-hit v x y w h :tuner-close 0 0)
      (canvas-fill-drop-shadow c ox oy ow oh :offset-x 0 :offset-y 8 :spread 10 :alpha 180)
      (canvas-fill-machined-bevel c ox oy ow oh bg hi lo :bevel 2 :hairline-p t :sheen-p nil)
      (when (and (eq mode :desk) locked)
        (canvas-stroke-rect c ox oy ow oh 2 +accent-green+))
      ;; Catch-all noop inside panel so clicks never bleed through
      (push-hit v ox oy ow oh :tuner-noop 0 0)

      ;; Header bar
      (let* ((hy (+ oy 10))
             (hx (+ ox 12))
             (ch-title (if tr
                           (format nil "CH ~2,'0d - ~a" (1+ ti) (s:track-state-name tr))
                           "NO CHANNEL"))
             (tap-sub (if (s:tuner-audition-p ts)
                          "AUDITION MONITOR ON"
                          "SILENT PRE-FADER TAP")))
        (canvas-fill-rect c hx hy 68 20 +vfd-cyan+)
        (ui-txt c "TUNER" (+ hx 11) (+ hy 4) +black+ :role :ui-bold :px 11 :motif-p motif-p)
        (draw-clipped-text c ch-title (+ hx 78) (+ hy 2) 230 ink :role :ui-bold :px 13 :motif-p motif-p)
        (draw-clipped-text c tap-sub (+ hx 78) (+ hy 16) 220 dim :role :ui :px 9 :motif-p motif-p)

        ;; Right header buttons: RACK | MULTI | BIG DESK | AUDITION | REF SINE | AUTO | CLOSE
        (let ((rx (+ ox ow -12)))
          (flet ((hbtn (lbl act-col kind a1 &optional led)
                   (let ((bw (+ (if led 22 14) (ui-txt-w c lbl :role :ui-bold :px 10 :motif-p motif-p))))
                     (decf rx bw)
                     (paint-hw-btn v c rx hy bw 20 lbl act-col ink hi lo btn-base kind a1 0
                                   :role :ui-bold :px 10 :led-color led :motif-p motif-p)
                     (decf rx 4))))
            (hbtn "CLOSE" nil :tuner-close 0)
            (hbtn "AUTO" (when (s:tuner-auto-follow-p ts) +accent-green+) :tuner-toggle-auto 0)
            (hbtn "REF SINE" (when (s:tuner-ref-sine-p ts) +accent-amber+) :tuner-toggle-ref 0
                  (if (s:tuner-ref-sine-p ts) :amber :off))
            (hbtn "AUDITION" (when (s:tuner-audition-p ts) +accent-cyan+) :tuner-toggle-audition 0
                  (if (s:tuner-audition-p ts) :cyan :off))
            (decf rx 6)
            (hbtn "BIG DESK" (when (eq mode :desk) +vfd-cyan+) :tuner-mode 2)
            (hbtn "MULTI" (when (eq mode :multi) +vfd-cyan+) :tuner-mode 1)
            (hbtn "RACK" (when (eq mode :rack) +vfd-cyan+) :tuner-mode 0))))

      (canvas-draw-groove c (+ ox 10) (+ oy 36) (- ow 20) :hi-rgba hi :lo-rgba lo)

      ;; Main Body
      (let* ((bx (+ ox 12))
             (bw (- ow 24))
             (by (+ oy 44))
             (note-str (if has-p (s:tuner-note-name midi) "--"))
             (cents-str (if has-p (format nil "~,1@f c" cents) "--.- c"))
             (hz-str (if has-p (format nil "~,2f Hz" hz) "Waiting for signal..."))
             (dir-str (cond ((not has-p) "NO SIGNAL - PLAY OR TURN UP VCO")
                            (locked "* LOCKED IN TUNE *")
                            ((minusp cents) "< FLAT - TURN COARSE/FINE UP")
                            (t "SHARP - TURN COARSE/FINE DOWN >")))
             (ref-str (if (eq (s:tuner-ref-mode ts) :rel)
                          (format nil "REL CH~2,'0d (~,1@fst)" (1+ (aref (s:tuner-tracks ts) 0)) (s:tuner-interval-st ts))
                          (format nil "CHROMATIC (A4=~d Hz)" (round (s:tuner-a4-hz ts))))))

        (if (eq mode :desk)
            ;; === BIG DESK / DISTANCE VIEW ===
            (let* ((cards-h 84)
                   (ctrl-h 32)
                   (vfd-h (max 210 (- oh 56 cards-h ctrl-h 14))))
              (canvas-fill-rect c bx by bw vfd-h +slate-vfd-well+)
              (canvas-stroke-rect c bx by bw vfd-h (if locked 2 1) (if locked +accent-green+ #x263945FF))
              ;; Top giant Note + Cents + Direction
              (let* ((top-h (max 105 (floor (* vfd-h 46) 100)))
                     (nw (ui-txt-w c note-str :role :ui-bold :px 76 :motif-p motif-p))
                     (nx (+ bx (max 28 (- (floor bw 2) nw 24))))
                     (ny (+ by (max 8 (floor (- top-h 76) 2))))
                     (sx (+ bx (floor bw 2) 12)))
                (ui-txt c note-str nx ny col :role :ui-bold :px 76 :motif-p motif-p)
                (ui-txt c cents-str sx (+ ny 6) col :role :ui-bold :px 34 :motif-p motif-p)
                (ui-txt c (if has-p (format nil "~,2f Hz  |  Target ~,2f Hz" hz thz) hz-str)
                        sx (+ ny 46) #x8EC5BBFF :role :ui :px 14 :motif-p motif-p)
                (let* ((dw (+ 18 (ui-txt-w c dir-str :role :ui-bold :px 12 :motif-p motif-p))))
                  (canvas-fill-rect c sx (+ ny 68) dw 22 (if locked +accent-green+ #x111A22FF))
                  (canvas-stroke-rect c sx (+ ny 68) dw 22 1 col)
                  (ui-txt c dir-str (+ sx 9) (+ ny 73) (if locked +black+ col)
                          :role :ui-bold :px 12 :motif-p motif-p))
                ;; Full-width giant dual-band strobe
                (let ((st-y (+ by top-h 6))
                      (st-h (max 84 (- vfd-h top-h 28))))
                  (paint-tuner-strobe c (+ bx 14) st-y (- bw 28) st-h ts has-p locked cents)
                  (ui-txt c "-50c" (+ bx 14) (+ st-y st-h 4) #x5B7C7FFF :role :ui :px 10 :motif-p motif-p)
                  (let ((zw (ui-txt-w c "0.0c IN TUNE" :role :ui-bold :px 10 :motif-p motif-p)))
                    (ui-txt c "0.0c IN TUNE" (+ bx (floor (- bw zw) 2)) (+ st-y st-h 4)
                            +accent-green+ :role :ui-bold :px 10 :motif-p motif-p))
                  (let ((pw (ui-txt-w c "+50c" :role :ui :px 10 :motif-p motif-p)))
                    (ui-txt c "+50c" (+ bx bw -14 (- pw)) (+ st-y st-h 4) #x5B7C7FFF :role :ui :px 10 :motif-p motif-p))))
              ;; Compact 4-osc strip below
              (paint-tuner-multi-cards v c bx (+ by vfd-h 8) bw cards-h reel ts motif-p))

            ;; === RACK OVERLAY & MULTI-OSC STRIP TOP VFD WELL ===
            (let* ((vfd-h 194)
                   (note-w 186)
                   (scope-w 204)
                   (strobe-x (+ bx note-w 14))
                   (strobe-w (max 220 (- bw note-w scope-w 28)))
                   (scope-x (+ strobe-x strobe-w 14)))
              (canvas-fill-machined-bevel c bx by bw vfd-h +slate-vfd-well+ #x2F4152FF #x04070AFF
                                          :bevel 1 :sunken-p t :hairline-p t :sheen-p nil)
              ;; Left column: Giant Note + Cents + Hz
              (let ((nw (ui-txt-w c note-str :role :ui-bold :px 56 :motif-p motif-p))
                    (cw (ui-txt-w c cents-str :role :ui-bold :px 18 :motif-p motif-p))
                    (hw (ui-txt-w c hz-str :role :ui :px 12 :motif-p motif-p)))
                (ui-txt c note-str (+ bx (max 8 (floor (- note-w nw) 2))) (+ by 22)
                        col :role :ui-bold :px 56 :motif-p motif-p)
                (let* ((pill-w (max 94 (+ cw 18)))
                       (pill-x (+ bx (floor (- note-w pill-w) 2))))
                  (canvas-fill-rect c pill-x (+ by 96) pill-w 28 (if locked #x103622FF #x0C161DFF))
                  (canvas-stroke-rect c pill-x (+ by 96) pill-w 28 1 col)
                  (ui-txt c cents-str (+ bx (floor (- note-w cw) 2)) (+ by 101)
                          col :role :ui-bold :px 18 :motif-p motif-p))
                (ui-txt c hz-str (+ bx (max 8 (floor (- note-w hw) 2))) (+ by 136)
                        #x9ED8CAFF :role :ui :px 12 :motif-p motif-p)
                (let ((tw (ui-txt-w c ref-str :role :ui :px 9 :motif-p motif-p)))
                  (draw-clipped-text c ref-str (+ bx (max 6 (floor (- note-w tw) 2))) (+ by 158)
                                     (- note-w 12) +slate-dim+ :role :ui :px 9 :motif-p motif-p)))
              ;; Vertical divider 1
              (canvas-fill-rect c (+ bx note-w 6) (+ by 10) 1 (- vfd-h 20) #x1A3038FF)
              ;; Center column: Dual-band Peterson Strobe
              (ui-txt c "DUAL-BAND VFD STROBE" strobe-x (+ by 10) #x7CA4A0FF :role :ui-bold :px 10 :motif-p motif-p)
              (let* ((lw (+ 14 (ui-txt-w c dir-str :role :ui-bold :px 9 :motif-p motif-p)))
                     (lx (+ strobe-x strobe-w (- lw))))
                (canvas-fill-rect c lx (+ by 8) lw 16 (if locked +accent-green+ #x0E1B22FF))
                (canvas-stroke-rect c lx (+ by 8) lw 16 1 (if locked +accent-green+ #x2B4850FF))
                (ui-txt c dir-str (+ lx 7) (+ by 11) (if locked +black+ col) :role :ui-bold :px 9 :motif-p motif-p))
              (paint-tuner-strobe c strobe-x (+ by 30) strobe-w 132 ts has-p locked cents)
              (ui-txt c "-50c" strobe-x (+ by 168) #x5B7C7FFF :role :ui :px 10 :motif-p motif-p)
              (let ((zw (ui-txt-w c "0.0c" :role :ui-bold :px 10 :motif-p motif-p)))
                (ui-txt c "0.0c" (+ strobe-x (floor (- strobe-w zw) 2)) (+ by 168)
                        +accent-green+ :role :ui-bold :px 10 :motif-p motif-p))
              (let ((pw (ui-txt-w c "+50c" :role :ui :px 10 :motif-p motif-p)))
                (ui-txt c "+50c" (+ strobe-x strobe-w (- pw)) (+ by 168) #x5B7C7FFF :role :ui :px 10 :motif-p motif-p))
              ;; Vertical divider 2
              (canvas-fill-rect c (- scope-x 7) (+ by 10) 1 (- vfd-h 20) #x1A3038FF)
              ;; Right column: Live Triggered Waveform Scope + Input/Confidence readouts
              (ui-txt c "INPUT TAP SCOPE" scope-x (+ by 10) #x7CA4A0FF :role :ui-bold :px 10 :motif-p motif-p)
              (paint-tuner-scope c scope-x (+ by 30) (- scope-w 10) 92 ts has-p)
              (let ((db-str (if (> rms 0.0001f0)
                                (format nil "~,1f dBFS" (* 20.0f0 (log (float rms 1.0d0) 10.0d0)))
                                "-inf dBFS"))
                    (cf-str (if has-p (format nil "~d%" (round (* conf 100.0f0))) "--")))
                (ui-txt c "INPUT" scope-x (+ by 130) +slate-dim+ :role :ui :px 10 :motif-p motif-p)
                (ui-txt c db-str (+ scope-x 76) (+ by 130) +vfd-cyan+ :role :ui-bold :px 10 :motif-p motif-p)
                (ui-txt c "CONF" scope-x (+ by 148) +slate-dim+ :role :ui :px 10 :motif-p motif-p)
                (ui-txt c cf-str (+ scope-x 76) (+ by 148) +vfd-cyan+ :role :ui-bold :px 10 :motif-p motif-p)
                (ui-txt c "TARGET" scope-x (+ by 166) +slate-dim+ :role :ui :px 10 :motif-p motif-p)
                (ui-txt c (if has-p (format nil "~,1f Hz" thz) "--") (+ scope-x 76) (+ by 166)
                        +accent-green+ :role :ui-bold :px 10 :motif-p motif-p))

              ;; Optional Multi-Osc 4-Card Strip in :MULTI mode
              (when (eq mode :multi)
                (paint-tuner-multi-cards v c bx (+ by vfd-h 10) bw 94 reel ts motif-p))))

        ;; Bottom Parameter Strip (all modes!)
        (let* ((py (+ oy oh -34))
               (px (+ ox 12))
               (src-lbl (if tr (format nil "CH~2,'0d ~a" (1+ ti) (s:track-state-name tr)) "CH --")))
          (canvas-draw-groove c (+ ox 10) (- py 6) (- ow 20) :hi-rgba hi :lo-rgba lo)
          ;; Source selector
          (ui-txt c "SRC" px (+ py 5) dim :role :ui-bold :px 10 :motif-p motif-p)
          (incf px 28)
          (paint-hw-btn v c px py 20 22 "<" nil ink hi lo btn-base :tuner-cycle-slot focus -1
                        :role :ui-bold :px 11 :motif-p motif-p)
          (incf px 22)
          (canvas-fill-rect c px py 126 22 +slate-vfd-well+)
          (canvas-stroke-rect c px py 126 22 1 #x2A3948FF)
          (draw-clipped-text c src-lbl (+ px 6) (+ py 5) 114 +vfd-cyan+ :role :ui-bold :px 10 :motif-p motif-p)
          (incf px 128)
          (paint-hw-btn v c px py 20 22 ">" nil ink hi lo btn-base :tuner-cycle-slot focus 1
                        :role :ui-bold :px 11 :motif-p motif-p)
          (incf px 30)

          ;; Reference A4 / Relative
          (let ((a4-lbl (format nil "A4=~d" (round (s:tuner-a4-hz ts)))))
            (paint-hw-btn v c px py 58 22 a4-lbl (when (eq (s:tuner-ref-mode ts) :abs) +vfd-cyan+)
                          ink hi lo btn-base :tuner-ref-mode 0 0 :role :ui-bold :px 10 :motif-p motif-p)
            (incf px 60)
            (paint-hw-btn v c px py 18 22 "-" nil ink hi lo btn-base :tuner-a4 -1 0 :role :ui-bold :px 11 :motif-p motif-p)
            (incf px 20)
            (paint-hw-btn v c px py 18 22 "+" nil ink hi lo btn-base :tuner-a4 1 0 :role :ui-bold :px 11 :motif-p motif-p)
            (incf px 22)
            (paint-hw-btn v c px py 68 22 "REL CH1" (when (eq (s:tuner-ref-mode ts) :rel) +accent-cyan+)
                          ink hi lo btn-base :tuner-ref-mode 1 0 :role :ui-bold :px 10 :motif-p motif-p)
            (incf px 78))

          ;; Interval presets (arg1 = hundredths of a semitone: 0, -1200, 700, 1200, 7)
          (let ((cur-st (s:tuner-interval-st ts)))
            (dolist (spec '(("UNI" 0 0.0f0 34) ("-OCT" -1200 -12.0f0 40)
                            ("+5TH" 700 7.0f0 40) ("+OCT" 1200 12.0f0 42) ("+7c" 7 0.07f0 34)))
              (let ((lbl (first spec)) (code (second spec)) (val (third spec)) (bw (fourth spec)))
                (when (< (+ px bw) (+ ox ow -132))
                  (paint-hw-btn v c px py bw 22 lbl
                                (when (< (abs (- cur-st val)) 0.01f0) +accent-amber+)
                                ink hi lo btn-base :tuner-interval code 0
                                :role :ui-bold :px 9 :motif-p motif-p)
                  (incf px (+ bw 3))))))

          ;; Lock tolerance on right (+/-1c, +/-2c, +/-5c)
          (let ((tx (+ ox ow -12))
                (tol (s:tuner-tol-cents ts)))
            (dolist (spec '(("5c" 5 28) ("2c" 2 28) ("1c" 1 28)))
              (let ((lbl (first spec)) (val (second spec)) (bw (third spec)))
                (decf tx bw)
                (paint-hw-btn v c tx py bw 22 lbl
                              (when (< (abs (- tol (float val 1.0f0))) 0.2f0) +accent-green+)
                              ink hi lo btn-base :tuner-tol val 0
                              :role :ui-bold :px 9 :motif-p motif-p)
                (decf tx 3)))))))))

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
                    (rbtn "TUNE" (when (s:session-tuner-open-p reel) +vfd-cyan+) :toggle-tuner)
                    (rbtn "ROUTES" (when (view-router-open-p v) +vfd-cyan+) :toggle-router)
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
                                  "Space: Play/Stop | R: Rec | 0: RTZ | W: Wave | T: Tuner | P: Routes Matrix"))
                               (+ x 10) (+ fy 5) (- w 20)
                               (if (or show-toast (>= (view-rename-idx v) 0)) +vfd-cyan+ +slate-dim+)
                               :role :ui :px 10 :motif-p motif-p))

          ;; Floating Popovers, Patchbay Matrix & Studio Eurorack Tuner Overlay (drawn on top, highest hit priority)
          (paint-patch-popover v canvas x y w h reel motif-p chrome-ramp)
          (paint-channel-sends-popover v canvas x y w h reel motif-p chrome-ramp)
          (paint-router-overlay v canvas x y w h reel motif-p chrome-ramp)
          (paint-tuner-overlay v canvas x y w h reel motif-p chrome-ramp))
      (error (e)
        (ignore-errors (s::set-toast reel (format nil "Render err: ~a" e)))))))

;;; ---------------------------------------------------------------------------
;;; Pointer & Keyboard Interaction
;;; ---------------------------------------------------------------------------

(defun commit-rename (v)
  (when (>= (view-rename-idx v) 0)
    (s:rename-track (view-reel v) (view-rename-idx v) (view-rename-buf v))
    (setf (view-rename-idx v) -1
          (view-rename-buf v) ""))
  (when (>= (view-rename-bus v) 0)
    (s:rename-aux-bus (view-reel v) (view-rename-bus v) (view-rename-buf v))
    (setf (view-rename-bus v) -1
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
      (:send-slider
       (let ((pct (/ (float (- lx (view-drag-x0 v)) 1.0f0)
                     (float (max 1 (view-drag-w v)) 1.0f0))))
         (s:set-track-aux-send reel idx (view-drag-bus v) pct)))
      (:bus-gain
       (let ((pct (max 0.0f0 (min 1.0f0 (/ (float (- lx (view-drag-x0 v)) 1.0f0)
                                           (float (max 1 (view-drag-w v)) 1.0f0))))))
         (s:set-aux-gain reel (view-drag-bus v) (* pct 1.5f0)))))))

(defmethod ui-handle-pointer ((v portastudio-view) phase x y button mods)
  (declare (ignore mods))
  (let* ((lx (+ (view-draw-x v) (- x (ui-x v))))
         (ly (+ (view-draw-y v) (- y (ui-y v))))
         (reel (view-reel v)))
    (handler-case
        (case phase
          (:press
           (let ((hb (find-hit v lx ly)))
             ;; Dismiss PipeWire source popover if clicking outside popover items
             (when (and (>= (view-patch-idx v) 0)
                        (or (null hb)
                            (not (member (hit-box-kind hb) '(:popover-noop :patch-pick :patch-unpatch :rescan :open-patch)))))
               (setf (view-patch-idx v) -1)
               (ui-invalidate v))
             ;; Dismiss per-channel Sends popover if clicking outside its items
             (when (and (>= (view-sends-idx v) 0)
                        (or (null hb)
                            (not (member (hit-box-kind hb) '(:sends-noop :send-slider :clear-track-sends :open-router-from-sends :open-sends)))))
               (setf (view-sends-idx v) -1)
               (ui-invalidate v))
             ;; Commit inline track/bus rename if clicking away
             (when (and (or (>= (view-rename-idx v) 0) (>= (view-rename-bus v) 0))
                        (or (null hb) (not (member (hit-box-kind hb) '(:rename-track :rename-bus)))))
               (commit-rename v)
               (ui-invalidate v))
             (when hb
               (let ((k (hit-box-kind hb))
                     (a1 (hit-box-arg1 hb))
                     (a2 (hit-box-arg2 hb)))
                 (cond
                   ;; Right-click shortcuts: reset fader/knob/send/bus-gain, prev output, clear return, toggle PRE/POST, or open Matrix
                   ((and (= button +right-button+)
                         (member k '(:fader :master-fader :knob-trim :knob-pan :send-slider :bus-gain
                                     :cycle-aux-out :cycle-aux-return :open-router-bus :open-sends)))
                    (case k
                      (:fader (s:set-track-gain reel a1 0.75f0))
                      (:master-fader (s:set-master-gain reel 0.75f0))
                      (:knob-trim (s:set-track-trim reel a1 0.50f0))
                      (:knob-pan (s:set-track-pan reel a1 0.0f0))
                      (:send-slider
                       (s:set-track-aux-send reel a1 a2 0.0f0)
                       (s:save-reel reel))
                      (:bus-gain
                       (s:set-aux-gain reel a1 1.0f0)
                       (s:save-reel reel))
                      (:cycle-aux-out (s:cycle-aux-out-pair reel a1 -1))
                      (:cycle-aux-return (s:set-aux-return-track reel a1 -1))
                      (:open-router-bus (s:toggle-aux-pre reel a1))
                      (:open-sends
                       (setf (view-sends-idx v) -1
                             (view-patch-idx v) -1
                             (view-router-open-p v) t
                             (view-router-layer v) (s:session-layer reel))))
                    (ui-invalidate v)
                    (return-from ui-handle-pointer t))
                   ((= button +left-button+)
                    (when (member k '(:fader :knob-trim :knob-pan :send-slider :open-sends :arm :mon :mute :solo :rename-track :open-patch :stereo-link))
                      (setf (s:session-selected-track reel) a1))
                    (case k
                      ((:popover-noop :sends-noop :router-noop) nil)
                      (:wave-scrub
                       (setf (view-drag-kind v) :wave-scrub
                             (view-drag-x0 v) (hit-box-x hb)
                             (view-drag-w v) (hit-box-w hb))
                       (scrub-waveform-at v lx)
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
                      (:send-slider
                       (setf (view-drag-kind v) :send-slider
                             (view-drag-idx v) a1
                             (view-drag-bus v) a2
                             (view-drag-x0 v) (hit-box-x hb)
                             (view-drag-w v) (hit-box-w hb))
                       (update-drag v lx ly)
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
                      (:bus-gain
                       (setf (view-drag-kind v) :bus-gain
                             (view-drag-idx v) 0
                             (view-drag-bus v) a1
                             (view-drag-x0 v) (hit-box-x hb)
                             (view-drag-w v) (hit-box-w hb))
                       (update-drag v lx ly)
                       (ui-invalidate v)
                       (return-from ui-handle-pointer (values t v)))
                      (:open-sends
                       (setf (view-patch-idx v) -1)
                       (if (= (view-sends-idx v) a1)
                           (setf (view-sends-idx v) -1)
                           (setf (view-sends-idx v) a1
                                 (view-sends-x v) (hit-box-x hb)
                                 (view-sends-y v) (+ (hit-box-y hb) (hit-box-h hb) 3))))
                      (:clear-track-sends
                       (s:clear-track-aux-sends reel a1))
                      ((:toggle-router :open-router-from-sends :open-router-bus)
                       (setf (view-patch-idx v) -1
                             (view-sends-idx v) -1
                             (view-router-open-p v) (if (eq k :toggle-router)
                                                        (not (view-router-open-p v))
                                                        t))
                       (when (view-router-open-p v)
                         (setf (view-router-layer v) (s:session-layer reel))))
                      (:close-router
                       (commit-rename v)
                       (setf (view-router-open-p v) nil))
                      (:router-layer
                       (let ((sym (svref +layer-ids+ a1)))
                         (when sym (setf (view-router-layer v) sym))))
                      (:rename-bus
                       (let ((ab (s:session-aux-bus reel a1)))
                         (setf (view-rename-idx v) -1
                               (view-rename-bus v) a1
                               (view-rename-buf v) (copy-seq (s:aux-bus-name ab)))))
                      (:toggle-aux-mono (s:toggle-aux-mono reel a1))
                      (:toggle-aux-pre (s:toggle-aux-pre reel a1))
                      (:cycle-aux-return (s:cycle-aux-return-track reel a1 1))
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
                         (s::set-toast reel
                                       (cond
                                         ((mc:midi-controller-connected-p ctrl)
                                          (format nil "ROTO reset & handshake sent (~a)"
                                                  (mc:midi-controller-device-path ctrl)))
                                         ((string= (mc:midi-controller-status-text ctrl) "ROTO: BUSY")
                                          (format nil "ROTO busy (~a held by another process)"
                                                  (or (mc:midi-controller-device-path ctrl) "midi")))
                                         (t "No Roto-Control / RawMIDI controller found")))))
                      (:toggle-tuner
                       (setf (view-patch-idx v) -1
                             (view-sends-idx v) -1
                             (view-router-open-p v) nil)
                       (s:tuner-toggle reel))
                      (:tuner-close
                       (s:tuner-close reel))
                      (:tuner-noop nil)
                      (:tuner-mode
                       (s:tuner-set-view-mode reel (case a1 (1 :multi) (2 :desk) (otherwise :rack))))
                      (:tuner-select-slot
                       (s:tuner-select-slot reel a1))
                      (:tuner-cycle-slot
                       (s:tuner-cycle-slot-track reel a1 a2))
                      (:tuner-toggle-audition
                       (let ((ts (s:session-tuner reel)))
                         (s:tuner-set-audition reel (not (s:tuner-audition-p ts)))))
                      (:tuner-toggle-ref
                       (let ((ts (s:session-tuner reel)))
                         (s:tuner-set-ref-sine reel (not (s:tuner-ref-sine-p ts)))))
                      (:tuner-toggle-auto
                       (let ((ts (s:session-tuner reel)))
                         (setf (s:tuner-auto-follow-p ts) (not (s:tuner-auto-follow-p ts)))))
                      (:tuner-ref-mode
                       (s:tuner-set-ref-mode reel (if (= a1 1) :rel :abs)))
                      (:tuner-a4
                       (s:tuner-adjust-a4 reel a1))
                      (:tuner-interval
                       (s:tuner-set-interval reel (/ (float a1 1.0f0) 100.0f0)))
                      (:tuner-tol
                       (s:tuner-set-tol reel (float a1 1.0f0)))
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
          ;; Inline track or Aux bus rename keyboard capture
          (when (or (>= (view-rename-idx v) 0) (>= (view-rename-bus v) 0))
            (handler-case
                (cond
                  ((= ks #xff0d) ; Return
                   (commit-rename v))
                  ((= ks #xff1b) ; Escape
                   (setf (view-rename-idx v) -1
                         (view-rename-bus v) -1
                         (view-rename-buf v) ""))
                  ((= ks #xff08) ; Backspace
                   (let ((buf (view-rename-buf v)))
                     (when (plusp (length buf))
                       (setf (view-rename-buf v) (subseq buf 0 (1- (length buf)))))))
                  ((and (<= 32 ks 126) (not (logtest #x4c mods)))
                   (let ((buf (view-rename-buf v))
                         (lim (if (>= (view-rename-bus v) 0) 12 24)))
                     (when (< (length buf) lim)
                       (setf (view-rename-buf v)
                             (concatenate 'string buf (string (code-char ks))))))))
              (error (e)
                (ignore-errors (s::set-toast reel (format nil "Rename err: ~a" e)))))
            (ui-invalidate v)
            (return-from win:app-handle-key t))

          ;; Escape dismisses Studio Tuner, Patchbay Matrix, Sends Popover, or Source Patch Popover
          (when (and (= ks #xff1b)
                     (or (s:session-tuner-open-p reel)
                         (view-router-open-p v)
                         (>= (view-sends-idx v) 0)
                         (>= (view-patch-idx v) 0)))
            (when (s:session-tuner-open-p reel)
              (s:tuner-close reel))
            (setf (view-router-open-p v) nil
                  (view-sends-idx v) -1
                  (view-patch-idx v) -1)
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
                      ((or (= ks (char-code #\p)) (= ks (char-code #\P)))
                       (when (s:session-tuner-open-p reel) (s:tuner-close reel))
                       (setf (view-patch-idx v) -1
                             (view-sends-idx v) -1
                             (view-router-open-p v) (not (view-router-open-p v)))
                       (when (view-router-open-p v)
                         (setf (view-router-layer v) (s:session-layer reel))))
                      ((or (= ks (char-code #\t)) (= ks (char-code #\T)))
                       (setf (view-patch-idx v) -1
                             (view-sends-idx v) -1
                             (view-router-open-p v) nil)
                       (s:tuner-toggle reel))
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

(defun open-view (session)
  "Return the PORTASTUDIO-VIEW for any live DEFTAPE window in SESSION (even on a background activity)."
  (let ((w (deftape-window session)))
    (when w
      (app-view (win:native-window-app w)))))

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
    (let ((v (live-view session))
          (av (open-view session)))
      (or (and v (s:session-moving-p (view-reel v)))
          (and av (mc:midi-controller-tx-pending-p (s:session-midi-ctrl (view-reel av))))))))

(defun poll (session)
  "Session poller: always keep Roto-Control MIDI alive across activities; repaint only when DEFTAPE is visible."
  (ignore-errors
    (let ((av (open-view session))
          (vis (live-view session)))
      (when av
        (let ((reel (view-reel av)))
          ;; Auto-attach MIDI/Roto-Control on first poll after live Tier 2 hot-reload
          (when (null (s:session-midi-ctrl reel))
            (mc:reconnect-midi-controller reel)
            (when vis (ui-invalidate vis)))
          (let ((c1 (when vis (s:poll-telemetry reel)))
                (c2 (mc:poll-midi-controller (s:session-midi-ctrl reel) reel)))
            (when (and vis (or c1 c2))
              (ui-invalidate vis))))))))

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
  "0.4.1")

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
