;;;; Bespoke TASCAM Portastudio Silkscreen & 7-Segment VFD Font Loader for DEFTAPE.
;;;; Loads bundled SIL OFL 1.1 TrueType faces (Michroma, Chakra Petch, DSEG7 Classic)
;;;; directly into Generix's native FreeType2 + GPU glyph-atlas pipeline with
;;;; zero steady-state allocation and full HiDPI scaling.

(defpackage #:deftape.fonts
  (:use #:cl #:generix.canvas)
  (:export #:*font-dir*
           #:tascam-draw-text
           #:tascam-measure-text
           #:tascam-draw-clipped-text
           #:fonts-ready-p))

(in-package #:deftape.fonts)

(defvar *font-dir* nil
  "Directory containing bundled DEFTAPE .ttf files (assets/fonts/).")

(defvar *face-cache* (make-hash-table :test #'eql)
  "Cache mapping (logior (ash role-code 16) phys-px) -> FreeType handle SAP.")

(defvar *font-root-hint*
  (when (or *compile-file-truename* *load-truename*)
    (let ((base (make-pathname :name nil :type nil
                               :defaults (or *load-truename* *compile-file-truename*))))
      (merge-pathnames "../assets/fonts/" base)))
  "Compile/load-time fallback hint for DEFTAPE bundled font directory.")

(defun resolve-font-dir ()
  "Resolve the bundled assets/fonts/ directory across Tier 2, ASDF, and play-live."
  (or (when (and *font-dir* (probe-file (merge-pathnames "Michroma-Regular.ttf" *font-dir*)))
        *font-dir*)
      (loop for sys-name in '("generix-pkg-deftape" "deftape/generix" "deftape")
            for sys = (ignore-errors (asdf:find-system sys-name nil))
            for root = (and sys (asdf:system-source-directory sys))
            for dir = (and root (merge-pathnames "assets/fonts/" root))
            when (and dir (probe-file (merge-pathnames "Michroma-Regular.ttf" dir)))
              do (return (setf *font-dir* (namestring (truename dir)))))
      (when (and *font-root-hint*
                 (probe-file (merge-pathnames "Michroma-Regular.ttf" *font-root-hint*)))
        (setf *font-dir* (namestring (truename *font-root-hint*))))))

(defun role-code (role)
  (case role
    (:brand   1)
    (:ui-bold 2)
    (:ui      3)
    (:vfd     4)
    (otherwise 0)))

(defun role-filename (role)
  (case role
    (:brand   "Michroma-Regular.ttf")
    (:ui-bold "ChakraPetch-Bold.ttf")
    (:ui      "ChakraPetch-Medium.ttf")
    (:vfd     "DSEG7Classic-Bold.ttf")
    (otherwise nil)))

(defun role-fallback-font (role)
  (case role
    (:brand   :ui-bold)
    (:ui-bold :ui-bold)
    (:ui      :ui-small)
    (:vfd     '(:mono-bold . 24))
    (otherwise :ui-small)))

(defun get-ft-handle (role phys-px)
  "Return a cached Generix FreeType2 handle for ROLE at physical pixel size PHYS-PX."
  (declare (type fixnum phys-px))
  (let* ((rc (role-code role))
         (px (max 8 (min 144 phys-px)))
         (key (logior (ash rc 16) px)))
    (or (gethash key *face-cache*)
        (let ((dir (resolve-font-dir))
              (fname (role-filename role)))
          (when (and dir fname generix.canvas::*font-lib-loaded*)
            (let* ((path (concatenate 'string dir fname))
                   (handle (when (probe-file path)
                             (generix.canvas::%open-ft-checked path px))))
              (when handle
                (setf (gethash key *face-cache*) handle)
                handle)))))))

(defun fonts-ready-p ()
  "Return T when the bundled TASCAM silkscreen & VFD TrueType faces are loadable."
  (and (get-ft-handle :brand 14)
       (get-ft-handle :ui-bold 13)
       (get-ft-handle :ui 11)
       (get-ft-handle :vfd 24)
       t))

(defun tascam-measure-text (canvas text &key (role :ui) (px 11) (start 0) (end (length text)))
  "Measure TEXT[START..END) in logical pixels for TASCAM font ROLE at logical size PX."
  (declare (type string text) (type fixnum px start end))
  (if (or (zerop (length text)) (<= end start))
      0
      (let* ((sfp (if canvas (canvas-scale-fp canvas) +canvas-scale-fp-one+))
             (phys-px (if (> sfp +canvas-scale-fp-one+)
                          (values (round (* px sfp) +canvas-scale-fp-one+))
                          px))
             (f (get-ft-handle role phys-px)))
        (if f
            (let ((adv (generix.canvas::%measure-prefix f text end start)))
              (if (> sfp +canvas-scale-fp-one+)
                  (values (round (* adv +canvas-scale-fp-one+) sfp))
                  adv))
            (canvas-measure-text canvas text :font (role-fallback-font role) :start start :end end)))))

(defun tascam-draw-text (canvas text x y rgba &key (role :ui) (px 11) (start 0) (end (length text)))
  "Draw TEXT[START..END) at logical (X, Y) using bundled TASCAM/VFD TrueType font ROLE
through Generix's GPU glyph atlas (0 B steady-state) or CPU FreeType cell fallback."
  (declare (type string text) (type fixnum x y px start end)
           (type (unsigned-byte 32) rgba))
  (when (and (stringp text) (< start end))
    (let* ((meta (generix.canvas::%canvas-hidpi-meta canvas))
           (sfp (if meta (generix.canvas::chm-scale-fp meta) +canvas-scale-fp-one+))
           (phys-px (if meta (values (round (* px sfp) +canvas-scale-fp-one+)) px))
           (f (get-ft-handle role phys-px)))
      (if f
          (let ((px-x (if meta (canvas-scale-px x sfp) x))
                (px-y (if meta (canvas-scale-px y sfp) y))
                (w (if meta (generix.canvas::chm-pixel-width meta) (canvas-width canvas)))
                (h (if meta (generix.canvas::chm-pixel-height meta) (canvas-height canvas))))
            (multiple-value-bind (left top right bottom)
                (if meta
                    (generix.canvas::%physical-clip-bounds canvas)
                    (generix.canvas::%clip-bounds canvas))
              (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
                (when (and dl generix.canvas::*gpu-ui-text-hook*)
                  (let ((adv (funcall (the function generix.canvas::*gpu-ui-text-hook*)
                                      dl f text start end px-x px-y rgba left top right bottom)))
                    (return-from tascam-draw-text
                      (if meta (values (round (* adv +canvas-scale-fp-one+) sfp)) adv)))))
              (let ((adv (generix.canvas::%font-cell-range
                          f (canvas-sap canvas) w h px-x px-y rgba text start end
                          left top right bottom)))
                (if meta (values (round (* adv +canvas-scale-fp-one+) sfp)) adv))))
          (canvas-draw-text canvas text x y rgba
                            :font (role-fallback-font role) :start start :end end)))))

(defun tascam-draw-clipped-text (canvas text x y max-w rgba &key (role :ui) (px 11))
  "Draw TEXT clipped cleanly to MAX-W logical pixels without allocating a substring."
  (when (and (stringp text) (plusp max-w))
    (let ((len (length text)))
      (when (plusp len)
        (let ((end len))
          (loop while (and (> end 0)
                           (> (tascam-measure-text canvas text :role role :px px :start 0 :end end) max-w))
                do (decf end))
          (when (> end 0)
            (tascam-draw-text canvas text x y rgba :role role :px px :start 0 :end end)))))))
