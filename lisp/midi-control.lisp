;;;; Generic Bidirectional MIDI Control Layer & Native Melbourne Instruments
;;;; Roto-Control Mix Mode Driver (ROTO-CONTROL_SYSEX_API_v1.6) for DEFTAPE.
;;;;
;;;; Zero external dependencies (pure SBCL + sb-posix nonblocking ALSA RawMIDI).
;;;; Strict 0 B steady-state idle allocation in POLL-MIDI-CONTROLLER and SYNC-MIDI-CONTROLLER.

(in-package #:deftape.midi)

;;; ---------------------------------------------------------------------------
;;; Roto-Control SysEx & Mix Mode Protocol Constants (API v1.6)
;;; ---------------------------------------------------------------------------

(defconstant +mi-sysex-1+ #x00)
(defconstant +mi-sysex-2+ #x22)
(defconstant +mi-sysex-3+ #x03)
(defconstant +roto-dev-id+ #x02)

(defconstant +grp-general+ #x0A)
(defconstant +grp-plugin+  #x0B)
(defconstant +grp-mixer+   #x0C)

;; General commands (0x0A)
(defconstant +cmd-daw-started+        #x01)
(defconstant +cmd-ping-daw+           #x02)
(defconstant +cmd-daw-ping-resp+      #x03)
(defconstant +cmd-num-tracks+         #x04)
(defconstant +cmd-first-track+        #x05)
(defconstant +cmd-set-first-track+    #x06)
(defconstant +cmd-track-details+      #x07)
(defconstant +cmd-track-details-end+  #x08)
(defconstant +cmd-roto-select-track+  #x09)
(defconstant +cmd-req-transport+      #x0A)
(defconstant +cmd-transport-status+   #x0B)
(defconstant +cmd-roto-daw-connected+ #x0C)
(defconstant +cmd-req-fw-version+     #x0D)
(defconstant +cmd-roto-fw-version+    #x0E)
(defconstant +cmd-set-track-details+  #x11)
(defconstant +cmd-reset-track-details+ #x12)
(defconstant +cmd-set-track-colour+   #x13)
(defconstant +cmd-page-left+          #x14)
(defconstant +cmd-page-right+         #x15)
(defconstant +cmd-show-ctrl-val+      #x18)

;; Mixer commands (0x0C)
(defconstant +mix-set-all-tracks+     #x01)
(defconstant +mix-set-track-focus+    #x02)
(defconstant +mix-num-sends+          #x03)
(defconstant +mix-daw-select-track+   #x04)
(defconstant +mix-set-all-mode+       #x05)
(defconstant +mix-req-send-names+     #x07)
(defconstant +mix-send-track-names+   #x08)
(defconstant +mix-refresh+            #x09)
(defconstant +mix-vu-points+          #x0B)
(defconstant +mix-vu-states+          #x0C)
(defconstant +mix-vol-0db-pos+        #x0D)
(defconstant +mix-daw-select-focus+   #x0A)

;; Mix Mode MIDI Channel 16 CCs (0xBF)
(defconstant +roto-cc-status+   #xBF)
(defconstant +roto-knob-msb-0+  12)  ; CC 12..19
(defconstant +roto-knob-lsb-0+  44)  ; CC 44..51
(defconstant +roto-switch-0+    20)  ; CC 20..27
(defconstant +roto-transport-0+ 28)  ; CC 28..35
(defconstant +roto-touch-0+     52)  ; CC 52..59
(defconstant +roto-meter-0+     65)  ; CC 65..80 (L, R per slot)

(defconstant +daw-type-ableton+ #x01)
(defconstant +daw-type-cubase+  #x05)
(defconstant +roto-name-len+    12)
(defconstant +tx-q-slots+       64)
(defconstant +o-cloexec-linux+  #x80000)
(defconstant +fd-cloexec+       1)

;; Colour Scheme indices from Appendix A of ROTO-CONTROL_SYSEX_API_v1.6.pdf
(defconstant +col-analog+ 22) ; #10A4E5 cyan-blue
(defconstant +col-adat+    1) ; #FFA527 amber
(defconstant +col-pw+     19) ; #3FC300 emerald
(defconstant +col-armed+  14) ; #FF3634 crimson
(defconstant +col-master+ 27) ; #D8D0C8 titanium
(defconstant +col-aux1+   21) ; #19E9F6 bright cyan  (Bus 1: Octa A/B)
(defconstant +col-aux2+    3) ; #FFF477 warm gold    (Bus 2: Octa C/D)
(defconstant +col-aux3+   10) ; #B45AFF vivid violet (Bus 3: Reverb)
(defconstant +col-aux4+   19) ; #3FC300 emerald      (Bus 4)
(defconstant +col-aux5+   22) ; #10A4E5 sky blue     (Bus 5)
(defconstant +col-aux6+   13) ; #FF6088 rose         (Bus 6)
(defconstant +col-aux7+    1) ; #FFA527 orange       (Bus 7)
(defconstant +col-aux8+   24) ; #5CEAD2 mint         (Bus 8)

(defparameter *aux-roto-colors*
  #(+col-aux1+ +col-aux2+ +col-aux3+ +col-aux4+ +col-aux5+ +col-aux6+ +col-aux7+ +col-aux8+))

;;; ---------------------------------------------------------------------------
;;; Generic MIDI CC Mapping Table (Layer 1 — Any Controller / MIDI Mode)
;;; ---------------------------------------------------------------------------

(defun default-generic-cc-map ()
  "Return a default bidirectional MIDI CC mapping alist on Channel 1 for generic controllers."
  (append
   (loop for i below 8 collect (list :ch 0 :cc (+ 1 i)  :param :gain :slot i))
   (loop for i below 8 collect (list :ch 0 :cc (+ 16 i) :param :pan  :slot i))
   (loop for i below 8 collect (list :ch 0 :cc (+ 24 i) :param :aux1 :slot i))
   (loop for i below 8 collect (list :ch 0 :cc (+ 32 i) :param :aux2 :slot i))
   (loop for i below 8 collect (list :ch 0 :cc (+ 48 i) :param :arm  :slot i))
   (loop for i below 8 collect (list :ch 0 :cc (+ 56 i) :param :mute :slot i))
   (loop for i below 8 collect (list :ch 0 :cc (+ 64 i) :param :solo :slot i))
   '((:ch 0 :cc 102 :param :stop)
     (:ch 0 :cc 103 :param :play)
     (:ch 0 :cc 104 :param :rec)
     (:ch 0 :cc 105 :param :rtz)
     (:ch 0 :cc 106 :param :bank-prev)
     (:ch 0 :cc 107 :param :bank-next)
     (:ch 0 :cc 108 :param :master-gain))))

;;; ---------------------------------------------------------------------------
;;; Controller State (CLOS for Live Hot-Reload Safety, Pre-Allocated Buffers)
;;; ---------------------------------------------------------------------------

(defclass midi-controller ()
  ((fd                :initarg :fd                :initform -1          :accessor %mc-fd)
   (device-path       :initarg :device-path       :initform nil         :accessor midi-controller-device-path)
   (is-roto-p         :initarg :is-roto-p         :initform nil         :accessor %mc-is-roto-p)
   (roto-connected-p  :initarg :roto-connected-p  :initform nil         :accessor midi-controller-roto-connected-p)
   (auto-reconnect-p  :initarg :auto-reconnect-p  :initform t           :accessor %mc-auto-reconnect-p)
   (last-open-errno   :initarg :last-open-errno   :initform 0           :accessor %mc-last-open-errno)
   (last-retry-tick   :initform 0                                       :accessor %mc-last-retry-tick)
   (tx-hook           :initarg :tx-hook           :initform nil         :accessor %mc-tx-hook)
   (cc-map            :initarg :cc-map            :initform (default-generic-cc-map) :accessor midi-controller-cc-map)
   (status-text       :initarg :status-text       :initform "ROTO: IDLE" :accessor midi-controller-status-text)
   ;; Roto Mix Mode state
   (all-tracks-mode   :initform 0      :accessor midi-controller-all-tracks-mode) ; 0=audio, 1=master/aux
   (knob-mode         :initform :level :accessor midi-controller-knob-mode)       ; :level | :pan | :send
   (switch-mode       :initform :mute  :accessor midi-controller-switch-mode)     ; :mute | :solo | :arm | :mon
   (send-index        :initform 0      :accessor midi-controller-send-index)      ; 0..7 configurable aux bus
   (focus-mode-p      :initform nil    :accessor midi-controller-focus-mode-p)
   (plugin-mode-p     :initform nil    :accessor %mc-plugin-mode-p)
   (cubase-mode-p     :initform nil    :accessor %mc-cubase-mode-p)
   (fw-major          :initform 0      :accessor %mc-fw-major)
   (fw-minor          :initform 0      :accessor %mc-fw-minor)
   (fw-patch          :initform 0      :accessor %mc-fw-patch)
   (ping-pending-p    :initform nil    :accessor %mc-ping-pending-p)
   (bank-first-track  :initform 0      :accessor midi-controller-bank-first-track)
   ;; Pre-allocated 64-slot x 128B non-blocking SysEx TX pacing ring queue (5 ms spacing)
   (tx-q-bufs         :initform (let ((v (make-array +tx-q-slots+)))
                                  (dotimes (i +tx-q-slots+ v)
                                    (setf (svref v i) (make-array 128 :element-type '(unsigned-byte 8)))))
                      :reader %mc-tx-q-bufs)
   (tx-q-lens         :initform (make-array +tx-q-slots+ :element-type 'fixnum :initial-element 0) :reader %mc-tx-q-lens)
   (tx-q-head         :initform 0      :accessor %mc-tx-q-head)
   (tx-q-tail         :initform 0      :accessor %mc-tx-q-tail)
   (tx-q-last-tick    :initform 0      :accessor %mc-tx-q-last-tick)
   ;; Pre-allocated raw MIDI parser state (0 B steady-state)
   (rx-buf            :initform (make-array 512 :element-type '(unsigned-byte 8)) :reader %mc-rx-buf)
   (tx-buf            :initform (make-array 256 :element-type '(unsigned-byte 8)) :reader %mc-tx-buf)
   (sysex-buf         :initform (make-array 256 :element-type '(unsigned-byte 8)) :reader %mc-sysex-buf)
   (sysex-len         :initform 0      :accessor %mc-sysex-len)
   (in-sysex-p        :initform nil    :accessor %mc-in-sysex-p)
   (running-status    :initform 0      :accessor %mc-running-status)
   (data-byte-0       :initform -1     :accessor %mc-data-byte-0)
   ;; 14-bit CC MSB + touch + echo-suppression vectors
   (rx-msb            :initform (make-array 8 :element-type 'fixnum :initial-element 0) :reader %mc-rx-msb)
   (rx-has-msb        :initform (make-array 8 :element-type 'bit :initial-element 0) :reader %mc-rx-has-msb)
   (touched           :initform (make-array 8 :element-type 'bit :initial-element 0) :reader %mc-touched)
   (rx-suppress-until :initform (make-array 8 :element-type 'fixnum :initial-element 0) :reader %mc-rx-suppress-until)
   ;; Shadow arrays for 0 B change detection when pushing DEFTAPE -> Roto/MIDI
   (shadow-knobs      :initform (make-array 8 :element-type 'fixnum :initial-element -1) :reader %mc-shadow-knobs)
   (shadow-leds       :initform (make-array 8 :element-type 'fixnum :initial-element -1) :reader %mc-shadow-leds)
   (shadow-meters     :initform (make-array 16 :element-type 'fixnum :initial-element -1) :reader %mc-shadow-meters)
   (shadow-vu-states  :initform (make-array 8 :element-type 'fixnum :initial-element -1) :reader %mc-shadow-vu-states)
   (shadow-names      :initform (make-array 8 :initial-element nil) :reader %mc-shadow-names)
   (shadow-colors     :initform (make-array 8 :element-type 'fixnum :initial-element -1) :reader %mc-shadow-colors)
   (shadow-slot-tracks :initform (make-array 8 :element-type 'fixnum :initial-element -2) :accessor %mc-shadow-slot-tracks-slot)
   (shadow-slot-stereo :initform (make-array 8 :element-type 'fixnum :initial-element -1) :accessor %mc-shadow-slot-stereo-slot)
   (shadow-transport  :initform -1     :accessor %mc-shadow-transport)
   (shadow-bank-first :initform -1     :accessor %mc-shadow-bank-first)
   (shadow-layer      :initform nil    :accessor %mc-shadow-layer)
   (shadow-aux1-name  :initform nil    :accessor %mc-shadow-aux1-name)
   (shadow-aux2-name  :initform nil    :accessor %mc-shadow-aux2-name)
   (shadow-aux-names  :initform (make-array eng:+aux-bus-count+ :initial-element nil) :reader %mc-shadow-aux-names)
   (last-ping-tick    :initform 0      :accessor %mc-last-ping-tick)
   (last-meter-tick   :initform 0      :accessor %mc-last-meter-tick))
  (:documentation "Nonblocking ALSA RawMIDI controller state supporting generic CC maps and native Roto-Control Mix Mode."))

(defun make-midi-controller (&rest args)
  "Construct a MIDI-CONTROLLER instance."
  (apply #'make-instance 'midi-controller args))

(defun midi-controller-connected-p (ctrl)
  "Return T when CTRL has an open ALSA RawMIDI file descriptor (or active test TX hook)."
  (and ctrl (or (>= (%mc-fd ctrl) 0) (not (null (%mc-tx-hook ctrl))))))

(defun midi-controller-tx-pending-p (ctrl)
  "Return T when CTRL has queued SysEx packets awaiting paced transmission."
  (and ctrl (/= (the fixnum (%mc-tx-q-head ctrl)) (the fixnum (%mc-tx-q-tail ctrl)))))

(defun %switch-mode-tag (ctrl)
  (case (midi-controller-switch-mode ctrl)
    (:solo " [SOLO]")
    (:arm  " [ARM]")
    (:mon  " [MON]")
    (otherwise "")))

(defun midi-controller-mode-label (ctrl &optional sess)
  "Return a short cached ASCII mode label for CTRL."
  (cond
    ((null ctrl) "ROTO: IDLE")
    ((not (midi-controller-connected-p ctrl))
     (if (= (%mc-last-open-errno ctrl) sb-posix:ebusy)
         "ROTO: BUSY"
         "ROTO: IDLE"))
    ((midi-controller-roto-connected-p ctrl)
     (let ((sw (%switch-mode-tag ctrl)))
       (cond
         ((%mc-plugin-mode-p ctrl) "ROTO: PLUGIN (MIX)")
         ((midi-controller-focus-mode-p ctrl) "ROTO: FOCUS")
         ((= (midi-controller-all-tracks-mode ctrl) 1) "ROTO: MASTER")
         ((eq (midi-controller-knob-mode ctrl) :send)
          (let* ((si (max 0 (min (1- eng:+aux-bus-count+) (midi-controller-send-index ctrl))))
                 (base (if sess
                           (format nil "ROTO: ~a" (s:aux-bus-name (s:session-aux-bus sess si)))
                           (case si
                             (0 "ROTO: OCTA A/B")
                             (1 "ROTO: OCTA C/D")
                             (2 "ROTO: REVERB")
                             (otherwise (format nil "ROTO: AUX ~d" (1+ si)))))))
            (if (plusp (length sw)) (concatenate 'string base sw) base)))
         ((eq (midi-controller-knob-mode ctrl) :pan)
          (if (plusp (length sw)) (concatenate 'string "ROTO: PAN" sw) "ROTO: PAN"))
         (t
          (if (plusp (length sw)) (concatenate 'string "ROTO: MIX" sw) "ROTO: MIX")))))
    ((%mc-is-roto-p ctrl) "ROTO: WAIT MIX")
    (t "MIDI: CC")))

(defun %update-status-text (ctrl sess)
  (let* ((lbl (midi-controller-mode-label ctrl sess))
         (changed (not (string= lbl (midi-controller-status-text ctrl)))))
    (setf (midi-controller-status-text ctrl) lbl)
    (when sess (setf (s:session-roto-status-text sess) lbl))
    changed))

(defun %fatal-io-errno-p (err)
  "Return T when POSIX ERR indicates a dead/disconnected RawMIDI fd rather than nonblocking EAGAIN/EINTR."
  (and (integerp err)
       (/= err 0)
       (/= err sb-posix:eagain)
       (/= err sb-posix:ewouldblock)
       (/= err sb-posix:eintr)))

(defun %flush-tx-queue (ctrl)
  "Discard any pending paced SysEx packets in CTRL's TX ring queue."
  (setf (%mc-tx-q-head ctrl) 0
        (%mc-tx-q-tail ctrl) 0))

(defun %reset-parser (ctrl)
  "Reset CTRL's MIDI 1.0 byte stream parser to a clean ground state."
  (setf (%mc-in-sysex-p ctrl) nil
        (%mc-sysex-len ctrl) 0
        (%mc-running-status ctrl) 0
        (%mc-data-byte-0 ctrl) -1))

(defun %open-rawmidi-fd (path)
  "Open PATH nonblocking with O_CLOEXEC + F_SETFD FD_CLOEXEC so child processes never inherit ALSA RawMIDI fds.
Returns (values fd errno)."
  (handler-case
      (let ((fd (sb-posix:open path (logior sb-posix:o-rdwr sb-posix:o-nonblock +o-cloexec-linux+))))
        (ignore-errors (sb-posix:fcntl fd sb-posix:f-setfd +fd-cloexec+))
        (values fd 0))
    (sb-posix:syscall-error (e)
      (values -1 (sb-posix:syscall-errno e)))
    (error ()
      (values -1 -1))))

(defun %drain-rx-fd (ctrl)
  "Nonblockingly drain stale kernel RX bytes right after opening CTRL's RawMIDI fd."
  (let ((fd (%mc-fd ctrl))
        (buf (%mc-rx-buf ctrl)))
    (when (>= fd 0)
      (dotimes (i 32)
        (multiple-value-bind (n err)
            (sb-sys:with-pinned-objects (buf)
              (sb-unix:unix-read fd (sb-sys:vector-sap buf) 512))
          (declare (ignore err))
          (when (or (null n) (<= (the fixnum n) 0))
            (return)))))))

(defun %handle-fd-disconnect (ctrl sess)
  "Close a dead/unplugged RawMIDI fd cleanly and arm automatic hot-plug rediscovery."
  (let ((fd (%mc-fd ctrl)))
    (when (>= fd 0)
      (ignore-errors (sb-posix:close fd))
      (setf (%mc-fd ctrl) -1)))
  (setf (midi-controller-roto-connected-p ctrl) nil
        (%mc-plugin-mode-p ctrl) nil
        (%mc-cubase-mode-p ctrl) nil
        (%mc-fw-major ctrl) 0
        (%mc-fw-minor ctrl) 0
        (%mc-fw-patch ctrl) 0
        (%mc-ping-pending-p ctrl) nil
        (%mc-last-open-errno ctrl) 0
        (%mc-last-retry-tick ctrl) (get-internal-real-time))
  (%flush-tx-queue ctrl)
  (%reset-parser ctrl)
  (%reset-shadows ctrl)
  (%update-status-text ctrl sess)
  t)

;;; ---------------------------------------------------------------------------
;;; ALSA RawMIDI Hardware Discovery & Low-Level Nonblocking TX/RX
;;; ---------------------------------------------------------------------------

(defun discover-roto-control-path ()
  "Scan /proc/asound/card*/id for a Melbourne Instruments Roto-Control and return /dev/snd/midiC<N>D0 or NIL."
  (loop for card from 0 below 32 do
    (let ((id-path (format nil "/proc/asound/card~d/id" card)))
      (when (probe-file id-path)
        (let ((id (ignore-errors
                    (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 (with-open-file (in id-path :direction :input)
                                   (or (read-line in nil "") ""))))))
          (when (and id (or (search "RotoControl" id :test #'char-equal)
                            (search "Roto-Control" id :test #'char-equal)
                            (search "Roto" id :test #'char-equal)))
            (let ((dev (format nil "/dev/snd/midiC~dD0" card)))
              (when (probe-file dev)
                (return-from discover-roto-control-path dev))))))))
  nil)

(defun %tx-bytes (ctrl vec len &optional sess)
  "Write LEN bytes from VEC to CTRL's ALSA RawMIDI fd and/or test TX hook (0 B on fd path).
Detects fatal write errnos (ENODEV/EIO/EBADF) and closes the stale fd immediately."
  (declare (type (simple-array (unsigned-byte 8) (*)) vec)
           (type fixnum len))
  (let ((hook (%mc-tx-hook ctrl)))
    (when hook
      (funcall hook (subseq vec 0 len))))
  (let ((fd (%mc-fd ctrl)))
    (when (and (>= fd 0) (plusp len))
      (multiple-value-bind (n err)
          (sb-sys:with-pinned-objects (vec)
            (sb-unix:unix-write fd (sb-sys:vector-sap vec) 0 len))
        (when (and (null n) (%fatal-io-errno-p err))
          (%handle-fd-disconnect ctrl sess))))))

(defun %tx-sysex-buf (ctrl vec len)
  "Send SysEx buffer LEN bytes immediately on test hook, or enqueue with 5 ms hardware pacing on live fd."
  (declare (type (simple-array (unsigned-byte 8) (*)) vec)
           (type fixnum len))
  (if (or (%mc-tx-hook ctrl) (< (%mc-fd ctrl) 0))
      (%tx-bytes ctrl vec len)
      (let* ((bufs (%mc-tx-q-bufs ctrl))
             (cap (length bufs))
             (head (the fixnum (%mc-tx-q-head ctrl)))
             (tail (the fixnum (%mc-tx-q-tail ctrl)))
             (next (mod (1+ tail) cap)))
        ;; If queue is empty and >=5 ms since last SysEx, send immediately!
        (let ((now (get-internal-real-time))
              (min-dt (floor internal-time-units-per-second 200))) ; 5 ms
          (if (and (= head tail) (>= (- now (%mc-tx-q-last-tick ctrl)) min-dt))
              (progn
                (setf (%mc-tx-q-last-tick ctrl) now)
                (%tx-bytes ctrl vec len))
              (when (and (/= next head) (<= len 128))
                (let ((dst (svref bufs tail)))
                  (declare (type (simple-array (unsigned-byte 8) (*)) dst))
                  (dotimes (i len)
                    (setf (aref dst i) (aref vec i)))
                  (setf (aref (%mc-tx-q-lens ctrl) tail) len
                        (%mc-tx-q-tail ctrl) next))))))))

(defun %drain-tx-queue (ctrl &optional sess)
  "Drain at most one paced SysEx packet every 5 ms (0 B steady-state when empty)."
  (let ((head (the fixnum (%mc-tx-q-head ctrl)))
        (tail (the fixnum (%mc-tx-q-tail ctrl))))
    (when (/= head tail)
      (let ((now (get-internal-real-time))
            (min-dt (floor internal-time-units-per-second 200))) ; 5 ms
        (when (>= (- now (%mc-tx-q-last-tick ctrl)) min-dt)
          (let* ((bufs (%mc-tx-q-bufs ctrl))
                 (cap (length bufs))
                 (buf (svref bufs head))
                 (len (aref (%mc-tx-q-lens ctrl) head)))
            (setf (%mc-tx-q-head ctrl) (mod (1+ head) cap)
                  (%mc-tx-q-last-tick ctrl) now)
            (%tx-bytes ctrl buf len sess)))))))

(defun %tx-cc (ctrl status cc val)
  "Send a 3-byte MIDI CC message without heap allocation."
  (declare (type fixnum status cc val))
  (let ((buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) (logand status #xFF)
          (aref buf 1) (logand cc #x7F)
          (aref buf 2) (logand val #x7F))
    (%tx-bytes ctrl buf 3)))

(defun %tx-cc14 (ctrl cc-msb val14)
  "Send a 14-bit Roto-Control Mix Mode CC pair on Channel 16 (MSB on CC-MSB, LSB on CC-MSB+32)."
  (declare (type fixnum cc-msb val14))
  (let* ((v (max 0 (min 16383 val14)))
         (msb (logand (ash v -7) #x7F))
         (lsb (logand v #x7F))
         (buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) +roto-cc-status+
          (aref buf 1) (logand cc-msb #x7F)
          (aref buf 2) msb
          (aref buf 3) +roto-cc-status+
          (aref buf 4) (logand (+ cc-msb 32) #x7F)
          (aref buf 5) lsb)
    (%tx-bytes ctrl buf 6)))

(defun %write-ascii-13! (buf pos str)
  "Write 12 ASCII bytes + NUL terminator into BUF starting at POS. Returns POS+13."
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum pos))
  (let* ((s (or str ""))
         (slen (length s)))
    (dotimes (i +roto-name-len+)
      (let ((code (if (< i slen) (char-code (char s i)) 0)))
        (setf (aref buf (+ pos i))
              (cond ((zerop code) 0)
                    ((<= #x20 code #x7E) code)
                    (t #x3F)))))
    (setf (aref buf (+ pos +roto-name-len+)) 0)
    (+ pos 13)))

(defun %tx-roto-sysex (ctrl group cmd &rest payload-bytes)
  "Send a Roto-Control SysEx command F0 00 22 03 02 <group> <cmd> <payload...> F7."
  (let ((buf (%mc-tx-buf ctrl))
        (pos 0))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) (logand group #x7F)
          (aref buf 6) (logand cmd #x7F)
          pos 7)
    (dolist (b payload-bytes)
      (when (< pos 254)
        (setf (aref buf pos) (logand b #x7F))
        (incf pos)))
    (setf (aref buf pos) #xF7)
    (%tx-sysex-buf ctrl buf (1+ pos))))

(defun %tx-roto-sysex-immediate (ctrl group cmd &rest payload-bytes)
  "Send a small handshake SysEx reply immediately (bypassing the pacing queue) so PING_DAW never times out."
  (let ((buf (%mc-tx-buf ctrl))
        (pos 0))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) (logand group #x7F)
          (aref buf 6) (logand cmd #x7F)
          pos 7)
    (dolist (b payload-bytes)
      (when (< pos 254)
        (setf (aref buf pos) (logand b #x7F))
        (incf pos)))
    (setf (aref buf pos) #xF7)
    (setf (%mc-tx-q-last-tick ctrl) (get-internal-real-time))
    (%tx-bytes ctrl buf (1+ pos))))

(defun %tx-roto-track-details (ctrl track-idx name color-scheme grouped-p)
  "Send 0A 07 TRACK_DETAILS <ti:2> <13B name> <color> <grouped>."
  (let ((buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) +grp-general+
          (aref buf 6) +cmd-track-details+
          (aref buf 7) (logand (ash track-idx -7) #x7F)
          (aref buf 8) (logand track-idx #x7F))
    (let ((pos (%write-ascii-13! buf 9 name)))
      (setf (aref buf pos) (logand color-scheme #x7F)
            (aref buf (+ pos 1)) (if grouped-p 1 0)
            (aref buf (+ pos 2)) #xF7)
      (%tx-sysex-buf ctrl buf (+ pos 3)))))

(defun %tx-roto-set-track-details (ctrl track-idx name color-scheme grouped-p)
  "Send 0A 11 SET_TRACK_DETAILS <ti:2> <13B name> <color> <grouped> to update a single slot in-place without tearing down the bank."
  (let ((buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) +grp-general+
          (aref buf 6) +cmd-set-track-details+
          (aref buf 7) (logand (ash track-idx -7) #x7F)
          (aref buf 8) (logand track-idx #x7F))
    (let ((pos (%write-ascii-13! buf 9 name)))
      (setf (aref buf pos) (logand color-scheme #x7F)
            (aref buf (+ pos 1)) (if grouped-p 1 0)
            (aref buf (+ pos 2)) #xF7)
      (%tx-sysex-buf ctrl buf (+ pos 3)))))

(defun %tx-roto-reset-track-details (ctrl slot-idx)
  "Send 0A 12 RESET_TRACK_DETAILS <ti:2> to clear an empty slot in Cubase mode."
  (%tx-roto-sysex ctrl +grp-general+ +cmd-reset-track-details+
                  (logand (ash slot-idx -7) #x7F) (logand slot-idx #x7F)))

(defun %color-scheme->rgb (scheme)
  "Map DEFTAPE Roto colour-scheme index to crisp 24-bit RGB bytes (0 B)."
  (case scheme
    (14 (values #xFF #x36 #x34)) ; armed crimson
    (22 (values #x10 #xA4 #xE5)) ; analog cyan-blue
    (1  (values #xFF #xA5 #x27)) ; adat amber
    (19 (values #x3F #xC3 #x00)) ; pipewire emerald
    (27 (values #xD8 #xD0 #xC8)) ; master titanium
    (21 (values #x19 #xE9 #xF6)) ; aux1 bright cyan
    (3  (values #xFF #xF4 #x77)) ; aux2 warm gold
    (10 (values #xB4 #x5A #xFF)) ; aux3 vivid violet
    (13 (values #xFF #x60 #x88)) ; aux6 rose
    (24 (values #x5C #xEA #xD2)) ; aux8 mint
    (otherwise (values #x4A #xC8 #xF0))))

(defun %tx-roto-set-track-colour (ctrl slot-idx scheme)
  "Send 0A 13 SET_TRACK_COLOUR <ti:2> <r_hi r_lo g_hi g_lo b_hi b_lo> (Cubase 4.0+ 24-bit RGB)."
  (multiple-value-bind (r g b) (%color-scheme->rgb scheme)
    (%tx-roto-sysex ctrl +grp-general+ +cmd-set-track-colour+
                    (logand (ash slot-idx -7) #x7F) (logand slot-idx #x7F)
                    (logand (ash r -7) 1) (logand r #x7F)
                    (logand (ash g -7) 1) (logand g #x7F)
                    (logand (ash b -7) 1) (logand b #x7F))))

(defun %tx-roto-daw-select-focus (ctrl slot-idx name scheme)
  "Send 0C 0A DAW_SELECT_FOCUS_TRACK <ti:2> <13B name> <r:2 g:2 b:2> (Cubase 4.0+ focus header)."
  (multiple-value-bind (r g b) (%color-scheme->rgb scheme)
    (let ((buf (%mc-tx-buf ctrl)))
      (setf (aref buf 0) #xF0
            (aref buf 1) +mi-sysex-1+
            (aref buf 2) +mi-sysex-2+
            (aref buf 3) +mi-sysex-3+
            (aref buf 4) +roto-dev-id+
            (aref buf 5) +grp-mixer+
            (aref buf 6) +mix-daw-select-focus+
            (aref buf 7) (logand (ash slot-idx -7) #x7F)
            (aref buf 8) (logand slot-idx #x7F))
      (let ((pos (%write-ascii-13! buf 9 name)))
        (setf (aref buf pos)       (logand (ash r -7) 1)
              (aref buf (+ pos 1)) (logand r #x7F)
              (aref buf (+ pos 2)) (logand (ash g -7) 1)
              (aref buf (+ pos 3)) (logand g #x7F)
              (aref buf (+ pos 4)) (logand (ash b -7) 1)
              (aref buf (+ pos 5)) (logand b #x7F)
              (aref buf (+ pos 6)) #xF7)
        (%tx-sysex-buf ctrl buf (+ pos 7))))))

(defun %tx-roto-daw-select-track (ctrl track-idx name color-scheme grouped-p)
  "Send 0C 04 DAW_SELECT_TRACK <ti:2> <13B name> <color> <grouped> (matches ROTO_CONTROL.py _return_tracks)."
  (let ((buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) +grp-mixer+
          (aref buf 6) +mix-daw-select-track+
          (aref buf 7) (logand (ash track-idx -7) #x7F)
          (aref buf 8) (logand track-idx #x7F))
    (let ((pos (%write-ascii-13! buf 9 name)))
      (setf (aref buf pos) (logand color-scheme #x7F)
            (aref buf (+ pos 1)) (if grouped-p 1 0)
            (aref buf (+ pos 2)) #xF7)
      (%tx-sysex-buf ctrl buf (+ pos 3)))))

(defun %tx-roto-send-names (ctrl sess)
  "Send 0C 08 SEND_TRACK_NAMES with all 8 configurable DEFTAPE Aux bus names."
  (let ((buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) +grp-mixer+
          (aref buf 6) +mix-send-track-names+
          (aref buf 7) 0)
    (let ((pos 8))
      (dotimes (b 8)
        (setf pos (%write-ascii-13! buf pos
                                    (if (< b eng:+aux-bus-count+)
                                        (s:aux-bus-name (s:session-aux-bus sess b))
                                        ""))))
      (setf (aref buf pos) #xF7)
      (%tx-sysex-buf ctrl buf (1+ pos)))))

(defun %tx-roto-show-value (ctrl is-btn-p slot text)
  "Send 0A 18 SHOW_CONTROL_VALUE so Roto's OLED shows live dB / Pan / Octa Send while touched."
  (let ((buf (%mc-tx-buf ctrl)))
    (setf (aref buf 0) #xF0
          (aref buf 1) +mi-sysex-1+
          (aref buf 2) +mi-sysex-2+
          (aref buf 3) +mi-sysex-3+
          (aref buf 4) +roto-dev-id+
          (aref buf 5) +grp-general+
          (aref buf 6) +cmd-show-ctrl-val+
          (aref buf 7) (if is-btn-p 1 0)
          (aref buf 8) (logand slot #x7F))
    (let ((pos (%write-ascii-13! buf 9 text)))
      (setf (aref buf pos) #xF7)
      (%tx-sysex-buf ctrl buf (1+ pos)))))

(defun %tx-roto-transport (ctrl sess)
  "Send 0A 0B TRANSPORT_STATUS <play stop rec 0 0 0 0 0>."
  (let* ((e (s:session-engine sess))
         (play (if (and e (eng:engine-playing-p e)) 1 0))
         (rec  (if (and e (eng:engine-recording-p e)) 1 0)))
    (%tx-roto-sysex ctrl +grp-general+ +cmd-transport-status+ play 0 rec 0 0 0 0 0)))

(defun %mc-shadow-slot-tracks (ctrl)
  "Return CTRL's 8-slot track-index shadow vector (lazy init for live hot-reload safety, 0 B steady-state)."
  (or (and (slot-boundp ctrl 'shadow-slot-tracks) (%mc-shadow-slot-tracks-slot ctrl))
      (setf (%mc-shadow-slot-tracks-slot ctrl) (make-array 8 :element-type 'fixnum :initial-element -2))))

(defun %mc-shadow-slot-stereo (ctrl)
  "Return CTRL's 8-slot stereo-head flag shadow vector (lazy init for live hot-reload safety, 0 B steady-state)."
  (or (and (slot-boundp ctrl 'shadow-slot-stereo) (%mc-shadow-slot-stereo-slot ctrl))
      (setf (%mc-shadow-slot-stereo-slot ctrl) (make-array 8 :element-type 'fixnum :initial-element -1))))

(defun %reset-shadows (ctrl)
  "Invalidate all shadow caches so the next sync pushes a complete hardware refresh."
  (fill (%mc-shadow-knobs ctrl) -1)
  (fill (%mc-shadow-leds ctrl) -1)
  (fill (%mc-shadow-meters ctrl) -1)
  (fill (%mc-shadow-vu-states ctrl) -1)
  (fill (%mc-shadow-names ctrl) nil)
  (fill (%mc-shadow-colors ctrl) -1)
  (fill (%mc-shadow-slot-tracks ctrl) -2)
  (fill (%mc-shadow-slot-stereo ctrl) -1)
  (fill (%mc-shadow-aux-names ctrl) nil)
  (setf (%mc-shadow-transport ctrl) -1
        (%mc-shadow-bank-first ctrl) -1
        (%mc-shadow-layer ctrl) nil
        (%mc-shadow-aux1-name ctrl) nil
        (%mc-shadow-aux2-name ctrl) nil))

;;; ---------------------------------------------------------------------------
;;; Open / Close / Reconnect Lifecycle
;;; ---------------------------------------------------------------------------

(defun open-midi-controller (&key device-path (auto-discover t) tx-hook)
  "Open ALSA RawMIDI device with O_CLOEXEC (auto-discovering Roto-Control by default) and initiate handshake."
  (let* ((discovered (when (or auto-discover device-path) (discover-roto-control-path)))
         (path (or device-path (and auto-discover discovered)))
         (roto-p (or (and path discovered (string= path discovered))
                     (and tx-hook t)))
         (fd -1)
         (open-err 0))
    (when (and path (null tx-hook))
      (multiple-value-setq (fd open-err) (%open-rawmidi-fd path)))
    (let ((ctrl (make-midi-controller :fd fd
                                      :device-path path
                                      :is-roto-p roto-p
                                      :auto-reconnect-p (and auto-discover (null tx-hook))
                                      :last-open-errno open-err
                                      :tx-hook tx-hook)))
      (setf (%mc-last-retry-tick ctrl) (get-internal-real-time))
      (when (>= fd 0)
        (%drain-rx-fd ctrl))
      (when (and (midi-controller-connected-p ctrl) roto-p)
        (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-daw-started+)
        (setf (%mc-last-ping-tick ctrl) (get-internal-real-time)))
      (setf (midi-controller-status-text ctrl) (midi-controller-mode-label ctrl))
      ctrl)))

(defun close-midi-controller (ctrl)
  "Cleanly close CTRL's ALSA RawMIDI descriptor."
  (when ctrl
    (let ((fd (%mc-fd ctrl)))
      (when (>= fd 0)
        (ignore-errors (sb-posix:close fd))
        (setf (%mc-fd ctrl) -1)))
    (%flush-tx-queue ctrl)
    (%reset-parser ctrl)
    (setf (midi-controller-roto-connected-p ctrl) nil
          (%mc-plugin-mode-p ctrl) nil
          (%mc-cubase-mode-p ctrl) nil
          (%mc-fw-major ctrl) 0
          (%mc-fw-minor ctrl) 0
          (%mc-fw-patch ctrl) 0
          (%mc-ping-pending-p ctrl) nil
          (%mc-last-open-errno ctrl) 0
          (midi-controller-status-text ctrl) "ROTO: IDLE")))

(defun reconnect-midi-controller (sess)
  "Close any stale MIDI handle, rediscover Roto-Control, drain stale RX bytes, and send a fresh DAW_STARTED handshake."
  (when (s:session-midi-ctrl sess)
    (close-midi-controller (s:session-midi-ctrl sess)))
  (let ((ctrl (open-midi-controller :auto-discover t)))
    (setf (s:session-midi-ctrl sess) ctrl)
    (%update-status-text ctrl sess)
    ctrl))

;;; ---------------------------------------------------------------------------
;;; Bank & Track Mapping Helpers (8-Track Pages <-> DEFTAPE Layers)
;;; ---------------------------------------------------------------------------

(defun %layer->first-track (layer)
  (case layer
    (:b1 0)
    (:b2 8)
    (:b3 16)
    (:b4 24)
    (:pw 32)
    (otherwise 0)))

(defun %first-track->layer (first-idx)
  (cond
    ((< first-idx 8)  :b1)
    ((< first-idx 16) :b2)
    ((< first-idx 24) :b3)
    ((< first-idx 32) :b4)
    (t :pw)))

(defun %track-hidden-r-p (tracks idx)
  "Return T if track IDX is the right-channel mate of a stereo-linked pair (0 B)."
  (declare (type fixnum idx))
  (and (> idx 0) (s:track-state-stereo-head-p (svref tracks (1- idx)))))

(defun %normalize-track-index (sess idx)
  "Normalize IDX to its stereo-head left channel if it is a hidden stereo-linked right channel (0 B)."
  (declare (type fixnum idx))
  (let* ((clamped (max 0 (min (1- eng:+max-tracks+) idx)))
         (tracks (s:session-tracks sess)))
    (if (%track-hidden-r-p tracks clamped) (1- clamped) clamped)))

(defun %consolidated-track-count (sess)
  "Return total number of non-hidden tracks across the 36-channel rig (0 B)."
  (let ((tracks (s:session-tracks sess))
        (cnt 0))
    (declare (type fixnum cnt))
    (dotimes (i eng:+max-tracks+ cnt)
      (unless (%track-hidden-r-p tracks i)
        (incf cnt)))))

(defun %consolidated-nth-track (sess n)
  "Return the raw track index (0..35) of the N-th consolidated (non-hidden) strip, or -1 if out of range (0 B)."
  (declare (type fixnum n))
  (when (>= n 0)
    (let ((tracks (s:session-tracks sess))
          (cur 0))
      (declare (type fixnum cur))
      (dotimes (i eng:+max-tracks+ -1)
        (unless (%track-hidden-r-p tracks i)
          (when (= cur n)
            (return i))
          (incf cur))))))

(defun %track->consolidated-index (sess raw-idx)
  "Map raw track index RAW-IDX (0..35) to its consolidated strip index (0 B)."
  (declare (type fixnum raw-idx))
  (let* ((target (%normalize-track-index sess raw-idx))
         (tracks (s:session-tracks sess))
         (cur 0))
    (declare (type fixnum target cur))
    (dotimes (i target cur)
      (unless (%track-hidden-r-p tracks i)
        (incf cur)))))

(defun %current-list-length (sess)
  "Return total consolidated track count for the current view (:ACTIVE visible count or full rig consolidated count) (0 B)."
  (if (eq (s:session-layer sess) :active)
      (s:visible-strip-count sess)
      (%consolidated-track-count sess)))

(defun %clamp-bank-first (ctrl sess)
  "Ensure BANK-FIRST-TRACK points to at least one track when consolidated count shrinks (0 B)."
  (let* ((total (%current-list-length sess))
         (cur (midi-controller-bank-first-track ctrl)))
    (declare (type fixnum total cur))
    (cond
      ((<= total 0) (setf (midi-controller-bank-first-track ctrl) 0))
      ((< cur 0) (setf (midi-controller-bank-first-track ctrl) 0))
      ((>= cur total)
       (setf (midi-controller-bank-first-track ctrl) (* 8 (floor (1- total) 8))))
      (t cur))))

(defun %roto-track-display-name (tr)
  "Format track name for Roto-Control's 13-char OLED, appending \" ST\" for stereo-linked pairs."
  (let ((nm (s:track-state-name tr)))
    (if (s:track-state-stereo-head-p tr)
        (let ((base (if (> (length nm) 10) (subseq nm 0 10) nm)))
          (concatenate 'string base " ST"))
        nm)))

(defun %slot->track-index (ctrl sess slot)
  "Map Roto/MIDI 0..7 SLOT to DEFTAPE 0..35 track index via continuous stereo-consolidated banks (0 B)."
  (declare (type fixnum slot))
  (let ((pos (+ (midi-controller-bank-first-track ctrl) slot)))
    (declare (type fixnum pos))
    (if (eq (s:session-layer sess) :active)
        (let ((vc (s:visible-strip-count sess))
              (vis (s:visible-strip-indices sess)))
          (if (and (>= pos 0) (< pos vc)) (aref vis pos) -1))
        (%consolidated-nth-track sess pos))))

(defun %track-color-scheme (tr)
  (cond
    ((s:track-state-armed-p tr) +col-armed+)
    ((= (s:track-state-source-kind tr) eng:+src-pw-app+) +col-pw+)
    ((= (s:track-state-source-kind tr) eng:+src-hw-adat+) +col-adat+)
    (t +col-analog+)))

(declaim (inline %float->u14 %pan->u14 %u14->float))

(defun %float->u14 (v)
  (declare (type single-float v))
  (let ((clamped (max 0.0f0 (min 1.0f0 v))))
    (max 0 (min 16383 (the fixnum (round (* clamped 16383.0f0)))))))

(defun %pan->u14 (pan)
  (declare (type single-float pan))
  (%float->u14 (* 0.5f0 (+ 1.0f0 (max -1.0f0 (min 1.0f0 pan))))))

(defun %u14->float (v14)
  (declare (type fixnum v14))
  (/ (float (max 0 (min 16383 v14)) 1.0f0) 16383.0f0))

(defun %format-pan-ascii (pan)
  (let ((pct (round (* pan 50.0f0))))
    (cond ((= pct 0) "C")
          ((minusp pct) (format nil "L~d" (- pct)))
          (t (format nil "R~d" pct)))))

(defun %format-send-ascii (sess bus val)
  (let ((nm (s:aux-bus-name (s:session-aux-bus sess bus))))
    (format nil "~a ~d%" (subseq nm 0 (min 7 (length nm))) (round (* val 100.0f0)))))

(defun %aux-roto-color (b)
  (symbol-value (aref *aux-roto-colors* (max 0 (min 7 b)))))

;;; ---------------------------------------------------------------------------
;;; Push Full Bank Details / Motorized Positions / LEDs / VU Meters to Roto
;;; ---------------------------------------------------------------------------

(defun %push-roto-bank-details (ctrl sess)
  "Send NUM_TRACKS + 8 stereo-consolidated bank slots + TRACK_DETAILS_END (Cubase 4.0+ RGB slot mode or Ableton fallback)."
  (when (midi-controller-roto-connected-p ctrl)
    (%clamp-bank-first ctrl sess)
    (let ((am (midi-controller-all-tracks-mode ctrl))
          (cubase-p (%mc-cubase-mode-p ctrl))
          (snames (%mc-shadow-names ctrl))
          (scols (%mc-shadow-colors ctrl))
          (stracks (%mc-shadow-slot-tracks ctrl))
          (sstereo (%mc-shadow-slot-stereo ctrl)))
      (cond
        ;; Cubase 4.0+ mode: fixed 8 bank slots (0..7), SET_TRACK_DETAILS (0A 11) + 24-bit SET_TRACK_COLOUR (0A 13)
        (cubase-p
         (%tx-roto-sysex ctrl +grp-general+ +cmd-num-tracks+ 0 8)
         (if (= am 1)
             (progn
               (dotimes (b 7)
                 (let* ((ab (s:session-aux-bus sess b))
                        (nm (s:aux-bus-name ab))
                        (col (%aux-roto-color b)))
                   (%tx-roto-set-track-details ctrl b nm 0 nil)
                   (%tx-roto-set-track-colour ctrl b col)
                   (setf (aref snames b) nm (aref scols b) col
                         (aref stracks b) -1 (aref sstereo b) 0)))
               (%tx-roto-set-track-details ctrl 7 "MASTER" 0 nil)
               (%tx-roto-set-track-colour ctrl 7 +col-master+)
               (setf (aref snames 7) "MASTER" (aref scols 7) +col-master+
                     (aref stracks 7) -1 (aref sstereo 7) 0)
               (%tx-roto-sysex ctrl +grp-general+ +cmd-track-details-end+))
             (progn
               (dotimes (slot 8)
                 (let ((ti (%slot->track-index ctrl sess slot)))
                   (if (>= ti 0)
                       (let* ((tr (svref (s:session-tracks sess) ti))
                              (nm (s:track-state-name tr))
                              (st-p (s:track-state-stereo-head-p tr))
                              (disp (%roto-track-display-name tr))
                              (col (%track-color-scheme tr)))
                         (%tx-roto-set-track-details ctrl slot disp 0 nil)
                         (%tx-roto-set-track-colour ctrl slot col)
                         (setf (aref snames slot) nm
                               (aref scols slot) col
                               (aref stracks slot) ti
                               (aref sstereo slot) (if st-p 1 0)))
                       (progn
                         (%tx-roto-reset-track-details ctrl slot)
                         (setf (aref snames slot) nil
                               (aref scols slot) -1
                               (aref stracks slot) -1
                               (aref sstereo slot) 0)))))
               (%tx-roto-sysex ctrl +grp-general+ +cmd-track-details-end+)
               (when (midi-controller-focus-mode-p ctrl)
                 (let* ((sel-idx (%normalize-track-index sess (s:session-selected-track sess)))
                        (sel-tr (svref (s:session-tracks sess) sel-idx))
                        (sel-slot (or (loop for s below 8
                                            when (= (aref stracks s) sel-idx) return s)
                                      0)))
                   (%tx-roto-daw-select-focus ctrl sel-slot
                                              (%roto-track-display-name sel-tr)
                                              (%track-color-scheme sel-tr)))))))
        ;; Ableton (< 4.0.0) fallback
        ((= am 1)
         (%tx-roto-sysex ctrl +grp-general+ +cmd-num-tracks+ 0 8)
         (%tx-roto-sysex ctrl +grp-general+ +cmd-first-track+ 0 0)
         (dotimes (b 7)
           (let* ((ab (s:session-aux-bus sess b))
                  (nm (s:aux-bus-name ab))
                  (col (%aux-roto-color b)))
             (%tx-roto-track-details ctrl b nm col nil)
             (setf (aref snames b) nm (aref scols b) col
                   (aref stracks b) -1 (aref sstereo b) 0)))
         (%tx-roto-track-details ctrl 7 "MASTER" +col-master+ nil)
         (setf (aref snames 7) "MASTER" (aref scols 7) +col-master+
               (aref stracks 7) -1 (aref sstereo 7) 0)
         (%tx-roto-sysex ctrl +grp-general+ +cmd-track-details-end+)
         (%tx-roto-daw-select-track ctrl 7 "MASTER" +col-master+ nil))
        (t
         (let* ((first-tr (midi-controller-bank-first-track ctrl))
                (total (max 1 (%current-list-length sess)))
                (sel-idx (%normalize-track-index sess (s:session-selected-track sess)))
                (sel-cidx (%track->consolidated-index sess sel-idx))
                (sel-tr (svref (s:session-tracks sess) sel-idx)))
           (%tx-roto-sysex ctrl +grp-general+ +cmd-num-tracks+
                           (logand (ash total -7) #x7F) (logand total #x7F))
           (%tx-roto-sysex ctrl +grp-general+ +cmd-first-track+
                           (logand (ash first-tr -7) #x7F) (logand first-tr #x7F))
           (dotimes (slot 8)
             (let ((ti (%slot->track-index ctrl sess slot)))
               (if (>= ti 0)
                   (let* ((tr (svref (s:session-tracks sess) ti))
                          (nm (s:track-state-name tr))
                          (st-p (s:track-state-stereo-head-p tr))
                          (disp (%roto-track-display-name tr))
                          (col (%track-color-scheme tr)))
                     ;; Always pass grouped-p=NIL: GT=1 means an Ableton Folder Group (non-armable!), not stereo.
                     (%tx-roto-track-details ctrl (+ first-tr slot) disp col nil)
                     (setf (aref snames slot) nm
                           (aref scols slot) col
                           (aref stracks slot) ti
                           (aref sstereo slot) (if st-p 1 0)))
                   (setf (aref snames slot) nil
                         (aref scols slot) -1
                         (aref stracks slot) -1
                         (aref sstereo slot) 0))))
           (%tx-roto-sysex ctrl +grp-general+ +cmd-track-details-end+)
           (%tx-roto-daw-select-track ctrl sel-cidx (%roto-track-display-name sel-tr)
                                      (%track-color-scheme sel-tr) nil))))
      ;; Re-assert knobs, LEDs & VU meters cleanly after TRACK_DETAILS_END finishes draining
      (fill (%mc-shadow-knobs ctrl) -1)
      (fill (%mc-shadow-leds ctrl) -1)
      (fill (%mc-shadow-meters ctrl) -1)
      (fill (%mc-shadow-vu-states ctrl) -1)
      (setf (%mc-shadow-bank-first ctrl) (midi-controller-bank-first-track ctrl)
            (%mc-shadow-layer ctrl) (s:session-layer sess)))))

(defun %slot-target-u14 (ctrl sess slot)
  "Compute desired 14-bit knob value [0..16383] for Roto SLOT in current mode, or -1 if unused."
  (cond
    ((midi-controller-focus-mode-p ctrl)
     (let* ((ti (max 0 (min (1- eng:+max-tracks+) (s:session-selected-track sess))))
            (tr (svref (s:session-tracks sess) ti)))
       (case slot
         (0 (%float->u14 (s:track-state-gain tr)))
         (1 (%pan->u14 (s:track-state-pan tr)))
         (otherwise
          (let ((bus (- slot 2)))
            (if (<= 0 bus (1- eng:+aux-bus-count+))
                (%float->u14 (s:track-aux-send tr bus))
                -1))))))
    ((= (midi-controller-all-tracks-mode ctrl) 1)
     (if (< slot 7)
         (%float->u14 (/ (the single-float (s:aux-bus-gain (s:session-aux-bus sess slot))) 1.5f0))
         (%float->u14 (s:session-master-gain sess))))
    (t
     (let ((ti (%slot->track-index ctrl sess slot)))
       (if (< ti 0)
           -1
           (let ((tr (svref (s:session-tracks sess) ti)))
             (case (midi-controller-knob-mode ctrl)
               (:level (%float->u14 (s:track-state-gain tr)))
               (:pan   (%pan->u14 (s:track-state-pan tr)))
               (:send  (%float->u14 (s:track-aux-send tr (midi-controller-send-index ctrl))))
               (otherwise -1))))))))

(defun %slot-target-led (ctrl sess slot)
  "Compute desired RGB button LED (1=on, 0=off) for Roto SLOT in current switch mode."
  (cond
    ((midi-controller-focus-mode-p ctrl)
     (let* ((ti (max 0 (min (1- eng:+max-tracks+) (s:session-selected-track sess))))
            (tr (svref (s:session-tracks sess) ti)))
       (case slot
         (0 (if (s:track-state-mute-p tr) 1 0))
         (1 (if (s:track-state-solo-p tr) 1 0))
         (2 (if (s:track-state-armed-p tr) 1 0))
         (3 (if (s:track-state-mon-p tr) 1 0))
         (otherwise 0))))
    ((= (midi-controller-all-tracks-mode ctrl) 1)
     (if (< slot 7)
         (if (s:aux-bus-pre-p (s:session-aux-bus sess slot)) 1 0)
         (if (s:session-master-dim-p sess) 1 0)))
    (t
     (let ((ti (%slot->track-index ctrl sess slot)))
       (if (< ti 0)
           0
           (let ((tr (svref (s:session-tracks sess) ti)))
             (case (midi-controller-switch-mode ctrl)
               (:mute (if (s:track-state-mute-p tr) 1 0))
               (:solo (if (s:track-state-solo-p tr) 1 0))
               (:arm  (if (s:track-state-armed-p tr) 1 0))
               (:mon  (if (s:track-state-mon-p tr) 1 0))
               (otherwise 0))))))))

(defun %push-slot-value-string (ctrl sess slot)
  "Send live ASCII value string to Roto OLED for touched/moved SLOT."
  (when (midi-controller-roto-connected-p ctrl)
    (let ((txt
            (cond
              ((midi-controller-focus-mode-p ctrl)
               (let* ((ti (max 0 (min (1- eng:+max-tracks+) (s:session-selected-track sess))))
                      (tr (svref (s:session-tracks sess) ti)))
                 (case slot
                   (0 (s:track-state-db-text tr))
                   (1 (%format-pan-ascii (s:track-state-pan tr)))
                   (otherwise
                    (let ((bus (- slot 2)))
                      (when (<= 0 bus (1- eng:+aux-bus-count+))
                        (%format-send-ascii sess bus (s:track-aux-send tr bus))))))))
              ((= (midi-controller-all-tracks-mode ctrl) 1)
               (if (< slot 7)
                   (let ((ab (s:session-aux-bus sess slot)))
                     (format nil "~a ~a"
                             (subseq (s:aux-bus-name ab) 0 (min 6 (length (s:aux-bus-name ab))))
                             (s:aux-bus-gain-text ab)))
                   (s:session-master-db-text sess)))
              (t
               (let ((ti (%slot->track-index ctrl sess slot)))
                 (when (>= ti 0)
                   (let ((tr (svref (s:session-tracks sess) ti)))
                     (case (midi-controller-knob-mode ctrl)
                       (:level (s:track-state-db-text tr))
                       (:pan   (%format-pan-ascii (s:track-state-pan tr)))
                       (:send  (%format-send-ascii sess (midi-controller-send-index ctrl)
                                                   (s:track-aux-send tr (midi-controller-send-index ctrl))))
                       (otherwise nil)))))))))
      (when txt
        (%tx-roto-show-value ctrl nil slot txt)))))

;;; ---------------------------------------------------------------------------
;;; Incoming Roto-Control SysEx & CC Handlers
;;; ---------------------------------------------------------------------------

(defun %handle-roto-sysex (ctrl sess)
  "Dispatch a complete Roto-Control SysEx frame sitting in (%MC-SYSEX-BUF CTRL)."
  (let ((buf (%mc-sysex-buf ctrl))
        (len (%mc-sysex-len ctrl)))
    (when (and (>= len 7)
               (= (aref buf 0) #xF0)
               (= (aref buf 1) +mi-sysex-1+)
               (= (aref buf 2) +mi-sysex-2+)
               (= (aref buf 3) +mi-sysex-3+)
               (= (aref buf 4) +roto-dev-id+))
      (let ((grp (aref buf 5))
            (cmd (aref buf 6)))
        (cond
          ;; GENERAL (0x0A)
          ((= grp +grp-general+)
           (cond
             ((= cmd +cmd-ping-daw+)
              ;; Query Roto firmware version first so fw >= 4.0.0 connects in Cubase mode (unlocks INPUT MON on SEL!)
              (if (plusp (%mc-fw-major ctrl))
                  (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-daw-ping-resp+
                                            (if (%mc-cubase-mode-p ctrl) +daw-type-cubase+ +daw-type-ableton+))
                  (progn
                    (setf (%mc-ping-pending-p ctrl) t)
                    (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-req-fw-version+)))
              nil)
             ((and (= cmd +cmd-roto-fw-version+) (>= len 10))
              (let ((maj (aref buf 7))
                    (min (aref buf 8))
                    (pat (aref buf 9)))
                (setf (%mc-fw-major ctrl) maj
                      (%mc-fw-minor ctrl) min
                      (%mc-fw-patch ctrl) pat
                      (%mc-cubase-mode-p ctrl) (>= maj 4))
                (when (%mc-ping-pending-p ctrl)
                  (setf (%mc-ping-pending-p ctrl) nil)
                  (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-daw-ping-resp+
                                            (if (%mc-cubase-mode-p ctrl) +daw-type-cubase+ +daw-type-ableton+)))
                nil))
             ((= cmd +cmd-roto-daw-connected+)
              (%flush-tx-queue ctrl)
              (let ((cur-layer (s:session-layer sess)))
                (setf (midi-controller-roto-connected-p ctrl) t
                      (%mc-plugin-mode-p ctrl) nil
                      (midi-controller-bank-first-track ctrl)
                      (if (eq cur-layer :active)
                          0
                          (%track->consolidated-index sess (%layer->first-track cur-layer)))))
              (%reset-shadows ctrl)
              (%tx-roto-sysex ctrl +grp-mixer+ +mix-vu-points+ 87 113)
              ;; In Cubase 4.0+ mode, place the motorized 0 dB haptic detent at DEFTAPE unity (gain 0.75 = 12287)
              (when (%mc-cubase-mode-p ctrl)
                (%tx-roto-sysex ctrl +grp-mixer+ +mix-vol-0db-pos+
                                (logand (ash 12287 -7) #x7F) (logand 12287 #x7F)))
              (%update-status-text ctrl sess)
              (sync-midi-controller ctrl sess :force t)
              t)
             ((and (= cmd +cmd-set-first-track+) (>= len 9))
              (let* ((ft (logior (ash (aref buf 7) 7) (aref buf 8)))
                     (total (%current-list-length sess))
                     (max-first (if (> total 0) (* 8 (floor (1- total) 8)) 0))
                     (nxt (max 0 (min max-first (* 8 (floor ft 8))))))
                (%flush-tx-queue ctrl)
                (setf (midi-controller-bank-first-track ctrl) nxt)
                (when (and (= (midi-controller-all-tracks-mode ctrl) 0)
                           (not (eq (s:session-layer sess) :active)))
                  (let ((first-ti (%slot->track-index ctrl sess 0)))
                    (when (>= first-ti 0)
                      (setf (s:session-layer sess) (%first-track->layer first-ti))
                      (s:refresh-cached-counts sess))))
                (%reset-shadows ctrl)
                (sync-midi-controller ctrl sess :force t)
                t))
             ((or (= cmd +cmd-page-left+) (= cmd +cmd-page-right+))
              (let* ((cur (midi-controller-bank-first-track ctrl))
                     (total (%current-list-length sess))
                     (nxt (if (= cmd +cmd-page-left+)
                              (max 0 (- cur 8))
                              (if (< (+ cur 8) total) (+ cur 8) cur))))
                (%flush-tx-queue ctrl)
                (setf (midi-controller-bank-first-track ctrl) nxt)
                (unless (eq (s:session-layer sess) :active)
                  (let ((first-ti (%slot->track-index ctrl sess 0)))
                    (when (>= first-ti 0)
                      (setf (s:session-layer sess) (%first-track->layer first-ti))
                      (s:refresh-cached-counts sess))))
                (%reset-shadows ctrl)
                ;; Preserve our consolidated bank offset instead of snapping back to layer start
                (setf (%mc-shadow-layer ctrl) (s:session-layer sess))
                (sync-midi-controller ctrl sess :force t)
                t))
             ((and (= cmd +cmd-roto-select-track+) (>= len 9))
              (let* ((raw (logior (ash (aref buf 7) 7) (aref buf 8)))
                     (ti (cond
                           ((%mc-cubase-mode-p ctrl)
                            (%slot->track-index ctrl sess raw))
                           ((eq (s:session-layer sess) :active)
                            (let ((vc (s:visible-strip-count sess))
                                  (vis (s:visible-strip-indices sess)))
                              (if (and (>= raw 0) (< raw vc)) (aref vis raw) -1)))
                           (t (%consolidated-nth-track sess raw)))))
                (when (<= 0 ti (1- eng:+max-tracks+))
                  (setf (s:session-selected-track sess) ti)
                  (%reset-shadows ctrl)
                  (setf (%mc-shadow-layer ctrl) (s:session-layer sess))
                  (sync-midi-controller ctrl sess :force t)
                  t)))
             ((= cmd +cmd-req-transport+)
              (%tx-roto-transport ctrl sess)
              nil)))

          ;; PLUGIN (0x0B): DEFTAPE has no VSTs; report status clearly so user knows to press MIX
          ((= grp +grp-plugin+)
           (when (= cmd #x01)
             (%flush-tx-queue ctrl)
             (setf (%mc-plugin-mode-p ctrl) t)
             (%update-status-text ctrl sess)
             (%tx-roto-sysex ctrl +grp-plugin+ #x02 0) ; NUM_DEVICES = 0
             (%tx-roto-sysex ctrl +grp-plugin+ #x06)   ; PLUGIN_DETAILS_END
             t))

          ;; MIXER (0x0C)
          ((= grp +grp-mixer+)
           (cond
             ((and (= cmd +mix-set-all-tracks+) (>= len 11))
              (let ((am (aref buf 7))
                    (km (aref buf 8))
                    (sm (aref buf 9))
                    (si (if (>= len 12) (aref buf 10) 0)))
                (%flush-tx-queue ctrl)
                (setf (%mc-plugin-mode-p ctrl) nil
                      (midi-controller-focus-mode-p ctrl) nil
                      (midi-controller-all-tracks-mode ctrl) am
                      (midi-controller-knob-mode ctrl) (case km (0 :level) (1 :pan) (2 :send) (otherwise :level))
                      (midi-controller-switch-mode ctrl) (case sm (0 :mute) (1 :solo) (2 :arm) (3 :mon) (4 :solo) (otherwise :mute))
                      (midi-controller-send-index ctrl) (max 0 (min (1- eng:+aux-bus-count+) si)))
                (%update-status-text ctrl sess)
                (%reset-shadows ctrl)
                (sync-midi-controller ctrl sess :force t)
                t))
             ((= cmd +mix-set-track-focus+)
              (%flush-tx-queue ctrl)
              (setf (%mc-plugin-mode-p ctrl) nil
                    (midi-controller-focus-mode-p ctrl) t)
              (%update-status-text ctrl sess)
              (%reset-shadows ctrl)
              (sync-midi-controller ctrl sess :force t)
              t)
             ((and (= cmd +mix-set-all-mode+) (>= len 8))
              (%flush-tx-queue ctrl)
              (setf (%mc-plugin-mode-p ctrl) nil
                    (midi-controller-all-tracks-mode ctrl) (aref buf 7))
              (%update-status-text ctrl sess)
              (%reset-shadows ctrl)
              (sync-midi-controller ctrl sess :force t)
              t)
             ((= cmd +mix-refresh+)
              (%flush-tx-queue ctrl)
              (%reset-shadows ctrl)
              (sync-midi-controller ctrl sess :force t)
              t)
             ((= cmd +mix-req-send-names+)
              (%tx-roto-send-names ctrl sess)
              nil))))))))

(defun %apply-roto-knob (ctrl sess slot v14)
  "Apply 14-bit Roto knob move on SLOT to DEFTAPE session and suppress motor echo."
  (let* ((now (get-internal-real-time))
         (sup (+ now (floor internal-time-units-per-second 5))) ; 200ms echo suppress
         (val (%u14->float v14)))
    (setf (aref (%mc-rx-suppress-until ctrl) slot) sup
          (aref (%mc-shadow-knobs ctrl) slot) v14)
    (cond
      ((midi-controller-focus-mode-p ctrl)
       (let ((ti (max 0 (min (1- eng:+max-tracks+) (s:session-selected-track sess)))))
         (case slot
           (0 (s:set-track-gain sess ti val))
           (1 (s:set-track-pan sess ti (- (* 2.0f0 val) 1.0f0)))
           (otherwise
            (let ((bus (- slot 2)))
              (when (<= 0 bus (1- eng:+aux-bus-count+))
                (s:set-track-aux-send sess ti bus val)))))))
      ((= (midi-controller-all-tracks-mode ctrl) 1)
       (if (< slot 7)
           (s:set-aux-gain sess slot (* val 1.5f0))
           (s:set-master-gain sess val)))
      (t
       (let ((ti (%slot->track-index ctrl sess slot)))
         (when (>= ti 0)
           (case (midi-controller-knob-mode ctrl)
             (:level (s:set-track-gain sess ti val))
             (:pan   (s:set-track-pan sess ti (- (* 2.0f0 val) 1.0f0)))
             (:send  (s:set-track-aux-send sess ti (midi-controller-send-index ctrl) val)))))))
    (%push-slot-value-string ctrl sess slot)
    t))

(defun %apply-roto-switch (ctrl sess slot val)
  "Apply Roto Mix Mode RGB button press/release on SLOT (re-sends LED on release)."
  (if (zerop val)
      ;; Roto clears button LED locally on release -> immediately re-assert latched LED state!
      (let ((led (%slot-target-led ctrl sess slot)))
        (%tx-cc ctrl +roto-cc-status+ (+ +roto-switch-0+ slot) (if (= led 1) 127 0))
        (setf (aref (%mc-shadow-leds ctrl) slot) led)
        nil)
      (progn
        (cond
          ((midi-controller-focus-mode-p ctrl)
           (let ((ti (max 0 (min (1- eng:+max-tracks+) (s:session-selected-track sess)))))
             (case slot
               (0 (s:toggle-track-mute sess ti))
               (1 (s:toggle-track-solo sess ti))
               (2 (s:toggle-track-armed sess ti))
               (3 (s:toggle-track-monitor sess ti)))))
          ((= (midi-controller-all-tracks-mode ctrl) 1)
           (if (< slot 7)
               (s:toggle-aux-pre sess slot)
               (s:toggle-master-dim sess)))
          (t
           (let ((ti (%slot->track-index ctrl sess slot)))
             (when (>= ti 0)
               (case (midi-controller-switch-mode ctrl)
                 (:mute (s:toggle-track-mute sess ti))
                 (:solo (s:toggle-track-solo sess ti))
                 (:arm  (s:toggle-track-armed sess ti))
                 (:mon  (s:toggle-track-monitor sess ti)))))))
        (let ((led (%slot-target-led ctrl sess slot)))
          (%tx-cc ctrl +roto-cc-status+ (+ +roto-switch-0+ slot) (if (= led 1) 127 0))
          (setf (aref (%mc-shadow-leds ctrl) slot) led))
        t)))

(defun %apply-roto-transport (ctrl sess idx val)
  "Handle Roto Transport switch CC 28..35 (only act on press > 0)."
  (when (plusp val)
    (case idx
      (0 (s:toggle-play sess))
      (1 (s:stop-transport sess))
      (2 (s:toggle-record sess))
      (3 (s:return-to-zero sess))
      (4 (s:rewind-jump sess 5))
      (5 (s:forward-jump sess 5))
      (6 (s:goto-memo sess 1))
      (7 (s:goto-memo sess 2)))
    (%tx-roto-transport ctrl sess)
    t))

(defun %handle-generic-cc (ctrl sess ch cc val)
  "Handle generic Layer-1 MIDI CC bindings (any controller or Roto in MIDI Mode)."
  (let ((changed nil))
    (dolist (entry (midi-controller-cc-map ctrl) changed)
      (when (and (= (getf entry :ch) ch) (= (getf entry :cc) cc))
        (let* ((param (getf entry :param))
               (slot (getf entry :slot))
               (ti (if slot (%slot->track-index ctrl sess slot) -1))
               (norm (/ (float val 1.0f0) 127.0f0)))
          (case param
            (:gain (when (>= ti 0) (s:set-track-gain sess ti norm) (setf changed t)))
            (:pan  (when (>= ti 0) (s:set-track-pan sess ti (- (* 2.0f0 norm) 1.0f0)) (setf changed t)))
            (:trim (when (>= ti 0) (s:set-track-trim sess ti norm) (setf changed t)))
            (:aux1 (when (>= ti 0) (s:set-track-aux-send sess ti 0 norm) (setf changed t)))
            (:aux2 (when (>= ti 0) (s:set-track-aux-send sess ti 1 norm) (setf changed t)))
            (:arm  (when (and (>= ti 0) (>= val 64)) (s:toggle-track-armed sess ti) (setf changed t)))
            (:mute (when (and (>= ti 0) (>= val 64)) (s:toggle-track-mute sess ti) (setf changed t)))
            (:solo (when (and (>= ti 0) (>= val 64)) (s:toggle-track-solo sess ti) (setf changed t)))
            (:mon  (when (and (>= ti 0) (>= val 64)) (s:toggle-track-monitor sess ti) (setf changed t)))
            (:play (when (>= val 64) (s:toggle-play sess) (setf changed t)))
            (:stop (when (>= val 64) (s:stop-transport sess) (setf changed t)))
            (:rec  (when (>= val 64) (s:toggle-record sess) (setf changed t)))
            (:rtz  (when (>= val 64) (s:return-to-zero sess) (setf changed t)))
            (:master-gain (s:set-master-gain sess norm) (setf changed t))
            (:bank-prev
             (when (>= val 64)
               (let ((nxt (max 0 (- (midi-controller-bank-first-track ctrl) 8))))
                 (setf (midi-controller-bank-first-track ctrl) nxt)
                 (unless (eq (s:session-layer sess) :active)
                   (let ((first-ti (%slot->track-index ctrl sess 0)))
                     (when (>= first-ti 0)
                       (setf (s:session-layer sess) (%first-track->layer first-ti))
                       (s:refresh-cached-counts sess))))
                 (setf (%mc-shadow-layer ctrl) (s:session-layer sess))
                 (setf changed t))))
            (:bank-next
             (when (>= val 64)
               (let* ((cur (midi-controller-bank-first-track ctrl))
                      (total (%current-list-length sess))
                      (nxt (if (< (+ cur 8) total) (+ cur 8) cur)))
                 (setf (midi-controller-bank-first-track ctrl) nxt)
                 (unless (eq (s:session-layer sess) :active)
                   (let ((first-ti (%slot->track-index ctrl sess 0)))
                     (when (>= first-ti 0)
                       (setf (s:session-layer sess) (%first-track->layer first-ti))
                       (s:refresh-cached-counts sess))))
                 (setf (%mc-shadow-layer ctrl) (s:session-layer sess))
                 (setf changed t))))))))))

(defun %handle-cc-message (ctrl sess ch cc val)
  "Route incoming MIDI CC either to Roto-Control Mix Mode (Ch 16) or generic CC map."
  (if (and (= ch 15) (or (midi-controller-roto-connected-p ctrl) (%mc-is-roto-p ctrl)))
      (cond
        ;; 14-bit Knob MSB (CC 12..19)
        ((<= +roto-knob-msb-0+ cc (+ +roto-knob-msb-0+ 7))
         (let ((slot (- cc +roto-knob-msb-0+)))
           (setf (aref (%mc-rx-msb ctrl) slot) val
                 (sbit (%mc-rx-has-msb ctrl) slot) 1)
           nil))
        ;; 14-bit Knob LSB (CC 44..51) -> combine with MSB and apply
        ((<= +roto-knob-lsb-0+ cc (+ +roto-knob-lsb-0+ 7))
         (let* ((slot (- cc +roto-knob-lsb-0+))
                (msb (aref (%mc-rx-msb ctrl) slot))
                (v14 (logior (ash msb 7) val)))
           (%apply-roto-knob ctrl sess slot v14)))
        ;; Mix Mode RGB switches (CC 20..27)
        ((<= +roto-switch-0+ cc (+ +roto-switch-0+ 7))
         (%apply-roto-switch ctrl sess (- cc +roto-switch-0+) val))
        ;; Transport switches (CC 28..35)
        ((<= +roto-transport-0+ cc (+ +roto-transport-0+ 7))
         (%apply-roto-transport ctrl sess (- cc +roto-transport-0+) val))
        ;; Capacitive knob touch (CC 52..59)
        ((<= +roto-touch-0+ cc (+ +roto-touch-0+ 7))
         (let ((slot (- cc +roto-touch-0+))
               (on-p (plusp val)))
           (setf (sbit (%mc-touched ctrl) slot) (if on-p 1 0))
           (when on-p (%push-slot-value-string ctrl sess slot))
           nil))
        (t nil))
      (%handle-generic-cc ctrl sess ch cc val)))

;;; ---------------------------------------------------------------------------
;;; MIDI 1.0 Byte Stream Parser (Zero-Alloc, SysEx + Running Status)
;;; ---------------------------------------------------------------------------

(defun feed-midi-bytes (ctrl sess bytes &optional (count (length bytes)))
  "Parse COUNT raw MIDI bytes from BYTES into CTRL and apply to SESS. Returns T if session state changed."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type fixnum count))
  (let ((changed nil)
        (sbuf (%mc-sysex-buf ctrl)))
    (dotimes (i count changed)
      (let ((b (aref bytes i)))
        (cond
          ;; Real-time messages (0xF8..0xFF): ignore without disturbing SysEx or running status
          ((>= b #xF8) nil)
          ;; Start of SysEx
          ((= b #xF0)
           (setf (%mc-in-sysex-p ctrl) t
                 (%mc-sysex-len ctrl) 1
                 (aref sbuf 0) #xF0))
          ;; End of SysEx
          ((= b #xF7)
           (when (%mc-in-sysex-p ctrl)
             (let ((slen (%mc-sysex-len ctrl)))
               (when (< slen 256)
                 (setf (aref sbuf slen) #xF7
                       (%mc-sysex-len ctrl) (1+ slen))))
             (setf (%mc-in-sysex-p ctrl) nil)
             (when (%handle-roto-sysex ctrl sess)
               (setf changed t))))
          ;; Inside SysEx payload
          ((%mc-in-sysex-p ctrl)
           (if (>= b #x80)
               ;; Aborted SysEx by another status byte
               (setf (%mc-in-sysex-p ctrl) nil
                     (%mc-running-status ctrl) b
                     (%mc-data-byte-0 ctrl) -1)
               (let ((slen (%mc-sysex-len ctrl)))
                 (when (< slen 255)
                   (setf (aref sbuf slen) b
                         (%mc-sysex-len ctrl) (1+ slen))))))
          ;; Status byte
          ((>= b #x80)
           (setf (%mc-running-status ctrl) b
                 (%mc-data-byte-0 ctrl) -1))
          ;; Data byte
          (t
           (let* ((st (%mc-running-status ctrl))
                  (hi (logand st #xF0)))
             (cond
               ((= hi #xB0) ; Control Change (2 data bytes)
                (let ((d0 (%mc-data-byte-0 ctrl)))
                  (if (< d0 0)
                      (setf (%mc-data-byte-0 ctrl) b)
                      (progn
                        (setf (%mc-data-byte-0 ctrl) -1)
                        (when (%handle-cc-message ctrl sess (logand st #x0F) d0 b)
                          (setf changed t))))))
               ((or (= hi #x80) (= hi #x90) (= hi #xA0) (= hi #xE0))
                ;; Other 2-byte channel messages: consume cleanly
                (if (< (%mc-data-byte-0 ctrl) 0)
                    (setf (%mc-data-byte-0 ctrl) b)
                    (setf (%mc-data-byte-0 ctrl) -1)))
               ((or (= hi #xC0) (= hi #xD0))
                ;; 1-byte channel messages: consume cleanly
                (setf (%mc-data-byte-0 ctrl) -1))))))))))

;;; ---------------------------------------------------------------------------
;;; Bidirectional Sync & Frame Poller (Strict 0 B Steady-State Idle)
;;; ---------------------------------------------------------------------------

(defun sync-midi-controller (ctrl sess &key force)
  "Push any changed DEFTAPE state (sends, bank, names, transport, VU states, then motorized knobs, LEDs, VU rings)
to Roto-Control. Defers raw CC updates until queued SysEx setup frames finish draining. Allocates 0 B when unchanged."
  (unless (and ctrl sess (midi-controller-roto-connected-p ctrl))
    (return-from sync-midi-controller nil))
  (let* ((now (get-internal-real-time))
         (sknobs (%mc-shadow-knobs ctrl))
         (sleds (%mc-shadow-leds ctrl))
         (snames (%mc-shadow-names ctrl))
         (scols (%mc-shadow-colors ctrl))
         (svu (%mc-shadow-vu-states ctrl))
         (smeters (%mc-shadow-meters ctrl))
         (sup (%mc-rx-suppress-until ctrl))
         (touched (%mc-touched ctrl))
         (aux-dirty force))
    ;; 1) Sync all 8 Aux send names first (0 B eq check!) so Roto knows send names before bank details
    (let ((saux (%mc-shadow-aux-names ctrl)))
      (dotimes (b eng:+aux-bus-count+)
        (let ((nm (s:aux-bus-name (s:session-aux-bus sess b))))
          (unless (eq nm (svref saux b))
            (setf (svref saux b) nm
                  aux-dirty t))))
      (when aux-dirty
        (%tx-roto-sysex ctrl +grp-mixer+ +mix-num-sends+ eng:+aux-bus-count+)
        (%tx-roto-send-names ctrl sess)))

    ;; 2) Sync bank/layer switch or stereo-link consolidation shift (full push)
    ;;    OR in-place single-slot track name/arm-color update (0A 11)!
    (let* ((cur-layer (s:session-layer sess))
           (layer-changed (not (eq cur-layer (%mc-shadow-layer ctrl))))
           (bank-dirty (or force
                           layer-changed
                           (and aux-dirty (= (midi-controller-all-tracks-mode ctrl) 1)))))
      (when (and layer-changed (not force))
        (setf (midi-controller-bank-first-track ctrl)
              (if (eq cur-layer :active)
                  0
                  (%track->consolidated-index sess (%layer->first-track cur-layer)))))
      (%clamp-bank-first ctrl sess)
      (when (/= (midi-controller-bank-first-track ctrl) (%mc-shadow-bank-first ctrl))
        (setf bank-dirty t))
      (cond
        (bank-dirty
         (%push-roto-bank-details ctrl sess))
        ((= (midi-controller-all-tracks-mode ctrl) 0)
         (let ((stracks (%mc-shadow-slot-tracks ctrl))
               (sstereo (%mc-shadow-slot-stereo ctrl))
               (topology-changed nil))
           ;; First check if ANY slot shifted track index or toggled stereo-link (0 B!)
           (dotimes (slot 8)
             (let* ((ti (%slot->track-index ctrl sess slot))
                    (st-bit (if (and (>= ti 0) (s:track-state-stereo-head-p (svref (s:session-tracks sess) ti))) 1 0)))
               (when (or (/= ti (aref stracks slot))
                         (/= st-bit (aref sstereo slot)))
                 (setf topology-changed t)
                 (return))))
           (if topology-changed
               (%push-roto-bank-details ctrl sess)
               (let ((first-tr (midi-controller-bank-first-track ctrl))
                     (cubase-p (%mc-cubase-mode-p ctrl)))
                 (dotimes (slot 8)
                   (let ((ti (aref stracks slot)))
                     (when (>= ti 0)
                       (let* ((tr (svref (s:session-tracks sess) ti))
                              (nm (s:track-state-name tr))
                              (col (%track-color-scheme tr)))
                         (when (or (not (eq nm (aref snames slot)))
                                   (/= col (aref scols slot)))
                           (let ((disp (%roto-track-display-name tr)))
                             (setf (aref snames slot) nm
                                   (aref scols slot) col)
                             (if cubase-p
                                 (progn
                                   (%tx-roto-set-track-details ctrl slot disp 0 nil)
                                   (%tx-roto-set-track-colour ctrl slot col))
                                 (%tx-roto-set-track-details ctrl (+ first-tr slot) disp col nil))))))))))))))

    ;; 3) Sync Transport LEDs (SysEx)
    (let* ((e (s:session-engine sess))
           (tbits (logior (if (and e (eng:engine-playing-p e)) 1 0)
                          (if (and e (eng:engine-recording-p e)) 2 0))))
      (when (or force (/= tbits (%mc-shadow-transport ctrl)))
        (setf (%mc-shadow-transport ctrl) tbits)
        (%tx-roto-transport ctrl sess)))

    ;; 4) Sync VU meter active states (SysEx — grey out muted tracks)
    (when (and (not (midi-controller-focus-mode-p ctrl))
               (= (midi-controller-all-tracks-mode ctrl) 0))
      (let ((vu-dirty nil))
        (dotimes (slot 8)
          (let* ((ti (%slot->track-index ctrl sess slot))
                 (en (if (and (>= ti 0) (not (s:track-state-mute-p (svref (s:session-tracks sess) ti)))) 1 0)))
            (when (or force (/= en (aref svu slot)))
              (setf (aref svu slot) en
                    vu-dirty t))))
        (when vu-dirty
          (%tx-roto-sysex ctrl +grp-mixer+ +mix-vu-states+
                          (aref svu 0) (aref svu 1) (aref svu 2) (aref svu 3)
                          (aref svu 4) (aref svu 5) (aref svu 6) (aref svu 7)))))

    ;; 5) Never interleave raw CCs ahead of queued SysEx setup frames (TRACK_DETAILS / TRACK_DETAILS_END)!
    ;; Shadow caches for knobs/LEDs/meters remain dirty (-1) and flush immediately once the queue empties.
    (when (midi-controller-tx-pending-p ctrl)
      (return-from sync-midi-controller nil))

    ;; 6) Sync motorized 14-bit knob positions (skipping touched / suppressed knobs!)
    (dotimes (slot 8)
      (let ((target (%slot-target-u14 ctrl sess slot)))
        (when (and (>= target 0)
                   (zerop (sbit touched slot))
                   (>= now (aref sup slot))
                   (or force (/= target (aref sknobs slot))))
          (setf (aref sknobs slot) target)
          (%tx-cc14 ctrl (+ +roto-knob-msb-0+ slot) target))))

    ;; 7) Sync RGB button LEDs (Mute / Solo / Rec Arm / Master switches)
    (dotimes (slot 8)
      (let ((led (%slot-target-led ctrl sess slot)))
        (when (or force (/= led (aref sleds slot)))
          (setf (aref sleds slot) led)
          (%tx-cc ctrl +roto-cc-status+ (+ +roto-switch-0+ slot) (if (= led 1) 127 0)))))

    ;; 8) Stream live VU meter rings at ~25 Hz (ONLY when meter byte actually changed -> 0 B idle!)
    (let ((min-dt (floor internal-time-units-per-second 25)))
      (when (>= (- now (%mc-last-meter-tick ctrl)) min-dt)
        (setf (%mc-last-meter-tick ctrl) now)
        (dotimes (slot 8)
          (let ((pl 0.0f0) (pr 0.0f0))
            (declare (type single-float pl pr))
            (cond
              ((= (midi-controller-all-tracks-mode ctrl) 1)
               (if (< slot 7)
                   (let ((ab (s:session-aux-bus sess slot)))
                     (setf pl (the single-float (s:aux-bus-peak-l ab))
                           pr (the single-float (s:aux-bus-peak-r ab))))
                   (setf pl (the single-float (s:session-master-peak-l sess))
                         pr (the single-float (s:session-master-peak-r sess)))))
              (t
               (let ((ti (%slot->track-index ctrl sess slot)))
                 (when (>= ti 0)
                   (let ((tr (svref (s:session-tracks sess) ti)))
                     (setf pl (the single-float (s:track-state-peak tr))
                           pr (if (and (s:track-state-stereo-head-p tr) (< (1+ ti) eng:+max-tracks+))
                                  (the single-float (s:track-state-peak (svref (s:session-tracks sess) (1+ ti))))
                                  pl)))))))
            (let ((ml (max 0 (min 127 (the fixnum (round (* (min 1.0f0 pl) 127.0f0))))))
                  (mr (max 0 (min 127 (the fixnum (round (* (min 1.0f0 pr) 127.0f0))))))
                  (idx (* slot 2)))
              (when (/= ml (aref smeters idx))
                (setf (aref smeters idx) ml)
                (%tx-cc ctrl +roto-cc-status+ (+ +roto-meter-0+ idx) ml))
              (when (/= mr (aref smeters (1+ idx)))
                (setf (aref smeters (1+ idx)) mr)
                (%tx-cc ctrl +roto-cc-status+ (+ +roto-meter-0+ idx 1) mr)))))))))

(defun %try-auto-reconnect (ctrl sess now)
  "Periodically rediscover and open Roto-Control when disconnected (0 B between 2s intervals)."
  (when (and (< (%mc-fd ctrl) 0)
             (%mc-auto-reconnect-p ctrl)
             (null (%mc-tx-hook ctrl))
             (>= (- now (%mc-last-retry-tick ctrl)) (* 2 internal-time-units-per-second)))
    (setf (%mc-last-retry-tick ctrl) now)
    (let ((path (discover-roto-control-path)))
      (if path
          (multiple-value-bind (new-fd err) (%open-rawmidi-fd path)
            (if (>= new-fd 0)
                (progn
                  (setf (%mc-fd ctrl) new-fd
                        (midi-controller-device-path ctrl) path
                        (%mc-is-roto-p ctrl) t
                        (%mc-last-open-errno ctrl) 0
                        (midi-controller-roto-connected-p ctrl) nil
                        (%mc-plugin-mode-p ctrl) nil
                        (%mc-last-ping-tick ctrl) now)
                  (%flush-tx-queue ctrl)
                  (%reset-parser ctrl)
                  (%reset-shadows ctrl)
                  (%drain-rx-fd ctrl)
                  (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-daw-started+)
                  (%update-status-text ctrl sess)
                  t)
                (progn
                  (setf (midi-controller-device-path ctrl) path
                        (%mc-is-roto-p ctrl) t
                        (%mc-last-open-errno ctrl) err)
                  (%update-status-text ctrl sess))))
          (progn
            (setf (%mc-last-open-errno ctrl) 0)
            (%update-status-text ctrl sess))))))

(defun poll-midi-controller (ctrl sess)
  "Nonblocking per-frame ALSA RawMIDI RX poll + dead-fd recovery + hot-plug reconnect + Roto sync (0 B idle).
Returns T if DEFTAPE session state changed and UI should repaint."
  (unless (and ctrl sess)
    (return-from poll-midi-controller nil))
  (let ((changed nil)
        (now (get-internal-real-time)))
    ;; Auto-rediscover Roto-Control every 2s if fd is closed (e.g. after power cycle or EBUSY)
    (when (< (%mc-fd ctrl) 0)
      (when (%try-auto-reconnect ctrl sess now)
        (setf changed t)))
    (let ((fd (%mc-fd ctrl)))
      ;; Auto-upgrade an existing 0.3.4 Ableton connection to Cubase 4.0+ negotiation on live Tier 2 hot-load
      (when (and (>= fd 0)
                 (%mc-is-roto-p ctrl)
                 (midi-controller-roto-connected-p ctrl)
                 (zerop (%mc-fw-major ctrl))
                 (not (%mc-ping-pending-p ctrl)))
        (setf (midi-controller-roto-connected-p ctrl) nil
              (%mc-last-ping-tick ctrl) now)
        (%flush-tx-queue ctrl)
        (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-daw-started+))
      ;; Periodic DAW_STARTED nudge every 2s until Roto-Control connects in MIX mode
      (when (and (>= fd 0) (%mc-is-roto-p ctrl) (not (midi-controller-roto-connected-p ctrl)))
        (when (>= (- now (%mc-last-ping-tick ctrl)) (* 2 internal-time-units-per-second))
          (setf (%mc-last-ping-tick ctrl) now)
          (%tx-roto-sysex-immediate ctrl +grp-general+ +cmd-daw-started+)))
      ;; Nonblocking read loop (0 B when EAGAIN via sb-unix:unix-read; detects ENODEV/EIO/EBADF)
      (when (>= fd 0)
        (let ((buf (%mc-rx-buf ctrl)))
          (loop
            (multiple-value-bind (n err)
                (sb-sys:with-pinned-objects (buf)
                  (sb-unix:unix-read fd (sb-sys:vector-sap buf) 512))
              (cond
                ((and n (plusp (the fixnum n)))
                 (when (feed-midi-bytes ctrl sess buf (the fixnum n))
                   (setf changed t)))
                ((and (null n) (%fatal-io-errno-p err))
                 (%handle-fd-disconnect ctrl sess)
                 (setf changed t)
                 (return))
                (t (return))))))))
    (%drain-tx-queue ctrl sess)
    (sync-midi-controller ctrl sess)
    changed))
