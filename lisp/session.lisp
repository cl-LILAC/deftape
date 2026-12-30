;;;; DEFTAPE S-expression reel session model, 36-channel Portastudio state & persistence.

(in-package #:deftape.session)

(defparameter *default-track-names*
  #("Analog 01" "Analog 02" "Analog 03" "Analog 04"
    "Analog 05" "Analog 06" "Analog 07" "Analog 08"
    "Analog 09" "Analog 10" "Analog 11" "Analog 12"
    "Analog 13" "Analog 14" "Analog 15" "Analog 16"
    "ADAT 01" "ADAT 02" "ADAT 03" "ADAT 04"
    "ADAT 05" "ADAT 06" "ADAT 07" "ADAT 08"
    "ADAT 09" "ADAT 10" "ADAT 11" "ADAT 12"
    "ADAT 13" "ADAT 14" "ADAT 15" "ADAT 16"
    "PW App 1" "PW App 2" "PW App 3" "PW App 4"))

(defparameter *legacy-demo-track-names*
  #("Eurorack Main" "Eurorack R" "Kick / Trig" "Acid Bass"
    "West Pluck" "Mod Perc" "Clouds Verb" "Clouds R"))

(defconstant +wave-buckets+ 160)

(defclass track-wave ()
  ((track-idx :initarg :track-idx :initform 0 :accessor track-wave-track-idx)
   (frames    :initarg :frames    :initform 0 :accessor track-wave-frames)
   (mins      :initarg :mins
              :initform (make-array +wave-buckets+ :element-type 'single-float :initial-element 0.0f0)
              :accessor track-wave-mins)
   (maxs      :initarg :maxs
              :initform (make-array +wave-buckets+ :element-type 'single-float :initial-element 0.0f0)
              :accessor track-wave-maxs))
  (:documentation "Cached min/max peak waveform envelope for a recorded take channel."))

(defun make-track-wave (&rest args)
  "Construct a TRACK-WAVE instance."
  (apply #'make-instance 'track-wave args))

(defparameter *default-aux-bus-specs*
  #(("OCTA A/B" 2 t nil)
    ("OCTA C/D" 4 t nil)
    ("REVERB"   6 t nil)
    ("AUX 4"   -1 t nil)
    ("AUX 5"   -1 t nil)
    ("AUX 6"   -1 t nil)
    ("AUX 7"   -1 t nil)
    ("AUX 8"   -1 t nil)))

(defclass aux-bus-state ()
  ((index        :initarg :index        :initform 0        :accessor aux-bus-index)
   (name         :initarg :name         :initform "AUX"    :accessor aux-bus-name)
   (gain         :initarg :gain         :initform 1.0f0    :accessor aux-bus-gain)
   (pre-p        :initarg :pre-p        :initform t        :accessor aux-bus-pre-p)
   (mono-p       :initarg :mono-p       :initform nil      :accessor aux-bus-mono-p)
   (out-pair     :initarg :out-pair     :initform -1       :accessor aux-bus-out-pair)
   (return-track :initarg :return-track :initform -1       :accessor aux-bus-return-track)
   (peak-l       :initarg :peak-l       :initform 0.0f0    :accessor aux-bus-peak-l)
   (peak-r       :initarg :peak-r       :initform 0.0f0    :accessor aux-bus-peak-r)
   ;; Cached ASCII labels for 0 B steady-state UI paint
   (route-text   :initarg :route-text   :initform "AUX OFF" :accessor aux-bus-route-text)
   (pill-text    :initarg :pill-text    :initform "AUX OFF" :accessor aux-bus-pill-text)
   (target-text  :initarg :target-text  :initform "OFF"     :accessor aux-bus-target-text)
   (return-text  :initarg :return-text  :initform "RET:--"  :accessor aux-bus-return-text)
   (gain-text    :initarg :gain-text    :initform "100%"    :accessor aux-bus-gain-text))
  (:documentation "Configurable hardware Aux Send bus (Stereo pair or Mono jack, Pre/Post, optional Return track guard)."))

(defun make-aux-bus-state (&rest args)
  "Construct an AUX-BUS-STATE instance."
  (apply #'make-instance 'aux-bus-state args))

(defun make-default-aux-buses ()
  "Construct the default 8 hardware Aux Send bus vector (OCTA A/B 3-4, OCTA C/D 5-6, REVERB 7-8, AUX 4..8 OFF)."
  (let ((vec (make-array eng:+aux-bus-count+)))
    (dotimes (b eng:+aux-bus-count+ vec)
      (destructuring-bind (nm pair pre mono) (aref *default-aux-bus-specs* b)
        (let ((short-tag (case b (0 "A/B") (1 "C/D") (2 "REV") (otherwise nm))))
          (setf (svref vec b)
                (make-aux-bus-state
                 :index b :name nm :out-pair pair :pre-p pre :mono-p mono
                 :target-text (if (and (integerp pair) (>= pair 0))
                                  (format nil "Out ~d-~d" (1+ pair) (+ pair 2))
                                  "OFF")
                 :route-text (if (and (integerp pair) (>= pair 0))
                                 (format nil "~a ~d-~d PRE" short-tag (1+ pair) (+ pair 2))
                                 (format nil "~a OFF" short-tag))
                 :pill-text (if (and (integerp pair) (>= pair 0))
                                (format nil "~a ~d-~d" short-tag (1+ pair) (+ pair 2))
                                (format nil "~a OFF" short-tag)))))))))

(defclass track-state ()
  ((index          :initarg :index          :initform 0           :accessor track-state-index)
   (name           :initarg :name           :initform ""          :accessor track-state-name)
   (source-label   :initarg :source-label   :initform "Unpatched" :accessor track-state-source-label)
   (source-kind    :initarg :source-kind    :initform 0           :accessor track-state-source-kind)
   (source-node-id :initarg :source-node-id :initform 0           :accessor track-state-source-node-id)
   (source-port-id :initarg :source-port-id :initform 0           :accessor track-state-source-port-id)
   (patched-p      :initarg :patched-p      :initform nil         :accessor track-state-patched-p)
   (armed-p        :initarg :armed-p        :initform nil         :accessor track-state-armed-p)
   (mon-p          :initarg :mon-p          :initform nil         :accessor track-state-mon-p)
   (mute-p         :initarg :mute-p         :initform nil         :accessor track-state-mute-p)
   (solo-p         :initarg :solo-p         :initform nil         :accessor track-state-solo-p)
   (stereo-head-p  :initarg :stereo-head-p  :initform nil         :accessor track-state-stereo-head-p)
   (gain           :initarg :gain           :initform 0.75f0      :accessor track-state-gain)
   (trim           :initarg :trim           :initform 0.50f0      :accessor track-state-trim)
   (pan            :initarg :pan            :initform 0.0f0       :accessor track-state-pan)
   (aux1-send      :initarg :aux1-send      :initform 0.0f0       :accessor track-state-aux1-send)
   (aux2-send      :initarg :aux2-send      :initform 0.0f0       :accessor track-state-aux2-send)
   (aux-sends      :initarg :aux-sends
                   :initform (make-array eng:+aux-bus-count+ :element-type 'single-float :initial-element 0.0f0)
                   :accessor track-state-aux-sends)
   (aux-send-texts :initarg :aux-send-texts
                   :initform (make-array eng:+aux-bus-count+ :initial-element "--")
                   :accessor track-state-aux-send-texts)
   ;; Live telemetry (updated in place without allocating)
   (peak           :initarg :peak           :initform 0.0f0       :accessor track-state-peak)
   (peak-hold      :initarg :peak-hold      :initform 0.0f0       :accessor track-state-peak-hold)
   (clipped-p      :initarg :clipped-p      :initform nil         :accessor track-state-clipped-p)
   ;; Pre-cached strings for 0 B steady-state UI paint
   (num-text       :initarg :num-text       :initform "01"        :accessor track-state-num-text)
   (stereo-num-text :initarg :stereo-num-text :initform "01-02"   :accessor track-state-stereo-num-text)
   (db-text        :initarg :db-text        :initform "0.0 dB"    :accessor track-state-db-text))
  (:documentation "Per-channel strip state and live metering telemetry for one of 36 DEFTAPE tracks."))

(defun track-aux-send (tr bus)
  "Return single-float send level [0..1] from track TR to Aux bus BUS (0..7), hot-reload safe."
  (declare (type fixnum bus))
  (let ((vec (track-state-aux-sends tr)))
    (if (and vec (< bus (length vec)))
        (aref (the (simple-array single-float (*)) vec) bus)
        (cond ((= bus 0) (the single-float (track-state-aux1-send tr)))
              ((= bus 1) (the single-float (track-state-aux2-send tr)))
              (t 0.0f0)))))

(defun track-aux-send-text (tr bus)
  "Return cached ASCII percentage label for track TR's send to Aux bus BUS (0 B read)."
  (let ((vec (track-state-aux-send-texts tr)))
    (if (and vec (<= 0 bus (1- (length vec))))
        (svref vec bus)
        "--")))

(defun make-track-state (&rest args)
  "Construct a TRACK-STATE instance."
  (apply #'make-instance 'track-state args))

(defclass take-entry ()
  ((id        :initarg :id        :initform 1          :accessor take-entry-id)
   (label     :initarg :label     :initform "Take 1"   :accessor take-entry-label)
   (starred-p :initarg :starred-p :initform nil        :accessor take-entry-starred-p)
   (dir-name  :initarg :dir-name  :initform "take-001" :accessor take-entry-dir-name))
  (:documentation "Metadata for one full-take directory inside a DEFTAPE reel."))

(defun make-take-entry (&rest args)
  "Construct a TAKE-ENTRY instance."
  (apply #'make-instance 'take-entry args))

(defclass pw-source ()
  ((node-id   :initarg :node-id   :initform 0  :accessor pw-source-node-id)
   (port-id   :initarg :port-id   :initform 0  :accessor pw-source-port-id)
   (kind      :initarg :kind      :initform 0  :accessor pw-source-kind)
   (label     :initarg :label     :initform "" :accessor pw-source-label)
   (port-name :initarg :port-name :initform "" :accessor pw-source-port-name))
  (:documentation "Discovered PipeWire capture source port."))

(defun make-pw-source (&rest args)
  "Construct a PW-SOURCE instance."
  (apply #'make-instance 'pw-source args))

(defclass pw-sink ()
  ((node-id :initarg :node-id :initform 0  :accessor pw-sink-node-id)
   (label   :initarg :label   :initform "" :accessor pw-sink-label))
  (:documentation "Discovered PipeWire master playback sink."))

(defun make-pw-sink (&rest args)
  "Construct a PW-SINK instance."
  (apply #'make-instance 'pw-sink args))

(defclass reel-session ()
  ((root-dir          :initarg :root-dir          :initform nil            :accessor session-root-dir)
   (reel-name         :initarg :reel-name         :initform "default-reel" :accessor session-reel-name)
   (engine            :initarg :engine            :initform nil            :accessor session-engine)
   (tracks            :initarg :tracks            :initform (make-array eng:+max-tracks+) :accessor session-tracks)
   (takes             :initarg :takes             :initform nil            :accessor session-takes)
   (active-take-id    :initarg :active-take-id    :initform 1              :accessor session-active-take-id)
   (layer             :initarg :layer             :initform :active        :accessor session-layer)
   (density           :initarg :density           :initform :wide          :accessor session-density)
   (skin              :initarg :skin              :initform :slate         :accessor session-skin)
   (master-gain       :initarg :master-gain       :initform 0.75f0         :accessor session-master-gain)
   (master-dim-p      :initarg :master-dim-p      :initform nil            :accessor session-master-dim-p)
   (master-mono-p     :initarg :master-mono-p     :initform nil            :accessor session-master-mono-p)
   (master-peak-l     :initarg :master-peak-l     :initform 0.0f0          :accessor session-master-peak-l)
   (master-peak-r     :initarg :master-peak-r     :initform 0.0f0          :accessor session-master-peak-r)
   ;; 8 Configurable Stereo/Mono Aux Send Buses (plus aux1/aux2 compatibility mirrors)
   (aux-buses         :initarg :aux-buses         :initform (make-default-aux-buses) :accessor session-aux-buses)
   (aux1-name         :initarg :aux1-name         :initform "OCTA A/B"     :accessor session-aux1-name)
   (aux2-name         :initarg :aux2-name         :initform "OCTA C/D"     :accessor session-aux2-name)
   (aux1-gain         :initarg :aux1-gain         :initform 1.0f0          :accessor session-aux1-gain)
   (aux2-gain         :initarg :aux2-gain         :initform 1.0f0          :accessor session-aux2-gain)
   (aux1-pre-p        :initarg :aux1-pre-p        :initform t              :accessor session-aux1-pre-p)
   (aux2-pre-p        :initarg :aux2-pre-p        :initform t              :accessor session-aux2-pre-p)
   (aux1-out-pair     :initarg :aux1-out-pair     :initform 2              :accessor session-aux1-out-pair)
   (aux2-out-pair     :initarg :aux2-out-pair     :initform 4              :accessor session-aux2-out-pair)
   (aux1-peak-l       :initarg :aux1-peak-l       :initform 0.0f0          :accessor session-aux1-peak-l)
   (aux1-peak-r       :initarg :aux1-peak-r       :initform 0.0f0          :accessor session-aux1-peak-r)
   (aux2-peak-l       :initarg :aux2-peak-l       :initform 0.0f0          :accessor session-aux2-peak-l)
   (aux2-peak-r       :initarg :aux2-peak-r       :initform 0.0f0          :accessor session-aux2-peak-r)
   (aux1-route-text   :initarg :aux1-route-text   :initform "A/B 3-4 PRE"    :accessor session-aux1-route-text)
   (aux2-route-text   :initarg :aux2-route-text   :initform "C/D 5-6 PRE"    :accessor session-aux2-route-text)
   (selected-track    :initarg :selected-track    :initform 0              :accessor session-selected-track)
   (midi-ctrl         :initarg :midi-ctrl         :initform nil            :accessor session-midi-ctrl)
   (roto-status-text  :initarg :roto-status-text  :initform "ROTO: IDLE"   :accessor session-roto-status-text)
   (tuner             :initarg :tuner             :initform nil            :accessor %session-tuner-slot)
   (memo-1            :initarg :memo-1            :initform 0              :accessor session-memo-1)
   (memo-2            :initarg :memo-2            :initform 0              :accessor session-memo-2)
   (reel-angle        :initarg :reel-angle        :initform 0.0f0          :accessor session-reel-angle)
   (head-engage       :initarg :head-engage       :initform 0.0f0          :accessor session-head-engage)
   (take-length-frames :initarg :take-length-frames :initform 0            :accessor session-take-length-frames)
   (waveform-open-p   :initarg :waveform-open-p   :initform nil            :accessor session-waveform-open-p)
   (take-peaks        :initarg :take-peaks        :initform nil            :accessor session-take-peaks)
   (take-peaks-frames :initarg :take-peaks-frames :initform 0              :accessor session-take-peaks-frames)
   (take-peaks-dirty-p :initarg :take-peaks-dirty-p :initform t            :accessor session-take-peaks-dirty-p)
   (flash-track       :initarg :flash-track       :initform -1             :accessor session-flash-track)
   (flash-until       :initarg :flash-until       :initform 0              :accessor session-flash-until)
   (pw-sources        :initarg :pw-sources        :initform nil            :accessor session-pw-sources)
   (pw-sinks          :initarg :pw-sinks          :initform nil            :accessor session-pw-sinks)
   (sink-index        :initarg :sink-index        :initform 0              :accessor session-sink-index)
   ;; Cached UI strings & dirty trackers (0 B steady-state idle)
   (last-vfd-tenths   :initarg :last-vfd-tenths   :initform -1             :accessor session-last-vfd-tenths)
   (vfd-text          :initarg :vfd-text          :initform (make-string 10 :initial-element #\0) :accessor session-vfd-text)
   (last-armed-count  :initarg :last-armed-count  :initform -1             :accessor session-last-armed-count)
   (armed-text        :initarg :armed-text        :initform "0 ARMED"      :accessor session-armed-text)
   (last-active-count :initarg :last-active-count :initform -1             :accessor session-last-active-count)
   (active-layer-text :initarg :active-layer-text :initform "ACTIVE (0)"   :accessor session-active-layer-text)
   (rate-text         :initarg :rate-text         :initform "STOP | 0 B idle" :accessor session-rate-text)
   (last-rec-state    :initarg :last-rec-state    :initform -1             :accessor session-last-rec-state)
   (last-play-state   :initarg :last-play-state   :initform -1             :accessor session-last-play-state)
   (last-mbps-cents   :initarg :last-mbps-cents   :initform -1             :accessor session-last-mbps-cents)
   (last-catalog-gen  :initarg :last-catalog-gen  :initform 0              :accessor session-last-catalog-gen)
   (master-db-text    :initarg :master-db-text    :initform "+0.0 dB"      :accessor session-master-db-text)
   (status-line       :initarg :status-line       :initform "Initializing..." :accessor session-status-line)
   (sink-line         :initarg :sink-line         :initform "Output: Default" :accessor session-sink-line)
   (toast-text        :initarg :toast-text        :initform ""             :accessor session-toast-text)
   (toast-until       :initarg :toast-until       :initform 0              :accessor session-toast-until)
   ;; Reusable visible-strip index buffer (0 B per paint)
   (vis-indices       :initarg :vis-indices
                      :initform (make-array eng:+max-tracks+ :element-type 'fixnum :initial-element 0)
                      :accessor session-vis-indices)
   (vis-count         :initarg :vis-count         :initform 0              :accessor session-vis-count))
  (:documentation "Complete DEFTAPE Portastudio 3240 reel session model (CLOS for live hot-reload safety)."))

(defun make-reel-session (&rest args)
  "Construct a REEL-SESSION instance."
  (apply #'make-instance 'reel-session args))

;;; ---------------------------------------------------------------------------
;;; Formatting Helpers (Cached / Zero-Alloc on Steady-State)
;;; ---------------------------------------------------------------------------

(defun gain-to-db-string (gain)
  "Format fader GAIN [0..1] (0.75 = 0.0 dB) into a short dB string."
  (if (<= gain 0.01f0)
      "-inf dB"
      (let ((db (* (- gain 0.75f0) 48.0f0)))
        (format nil "~:[~;+~]~,1f dB" (>= db 0.0f0) db))))

(defun frames-to-vfd-into (frames sample-rate buf)
  "Write HH:MM:SS.T into pre-allocated 10-char string BUF without allocating."
  (declare (type (unsigned-byte 64) frames)
           (type fixnum sample-rate)
           (type simple-string buf))
  (let* ((sr (max 1 sample-rate))
         (tenths (floor (* frames 10) sr))
         (t-dig (mod tenths 10))
         (total-sec (floor tenths 10))
         (sec (mod total-sec 60))
         (total-min (floor total-sec 60))
         (min (mod total-min 60))
         (hr (mod (floor total-min 60) 100)))
    (setf (schar buf 0) (code-char (+ 48 (floor hr 10)))
          (schar buf 1) (code-char (+ 48 (mod hr 10)))
          (schar buf 2) #\:
          (schar buf 3) (code-char (+ 48 (floor min 10)))
          (schar buf 4) (code-char (+ 48 (mod min 10)))
          (schar buf 5) #\:
          (schar buf 6) (code-char (+ 48 (floor sec 10)))
          (schar buf 7) (code-char (+ 48 (mod sec 10)))
          (schar buf 8) #\.
          (schar buf 9) (code-char (+ 48 t-dig)))
    buf))

(defun set-toast (sess text &optional (duration-sec 2.5))
  "Show a temporary status toast on SESS."
  (setf (session-toast-text sess) text
        (session-toast-until sess)
        (+ (get-internal-real-time)
           (round (* duration-sec internal-time-units-per-second))))
  text)

(defun refresh-cached-counts (sess)
  "Recompute visible-strip buffer and cached count strings when topology changes."
  (let ((tracks (session-tracks sess))
        (vis (session-vis-indices sess))
        (vcount 0)
        (armed 0)
        (active 0)
        (layer (session-layer sess))
        (compact (eq (session-density sess) :compact)))
    (dotimes (i eng:+max-tracks+)
      (let* ((tr (svref tracks i))
             (is-r (and (> i 0) (track-state-stereo-head-p (svref tracks (1- i))))))
        (when (or (track-state-patched-p tr) (track-state-armed-p tr))
          (incf active))
        (when (and (not is-r) (track-state-armed-p tr))
          (incf armed (if (track-state-stereo-head-p tr) 2 1)))))
    (flet ((push-idx (i)
             (when (< vcount eng:+max-tracks+)
               (setf (aref vis vcount) i)
               (incf vcount))))
      (if (eq layer :active)
          (progn
            (dotimes (i eng:+max-tracks+)
              (let ((is-r (and (> i 0) (track-state-stereo-head-p (svref tracks (1- i))))))
                (unless is-r
                  (let* ((tr (svref tracks i))
                         (mate (and (track-state-stereo-head-p tr)
                                    (< (1+ i) eng:+max-tracks+)
                                    (svref tracks (1+ i)))))
                    (when (or (track-state-patched-p tr)
                              (track-state-armed-p tr)
                              (and mate (or (track-state-patched-p mate)
                                            (track-state-armed-p mate))))
                      (push-idx i))))))
            (when (zerop vcount)
              (dotimes (i 8) (push-idx i))))
          (multiple-value-bind (start end)
              (case layer
                (:b1 (values 0 (if compact 16 8)))
                (:b2 (values 8 16))
                (:b3 (values 16 (if compact 32 24)))
                (:b4 (values 24 32))
                (:pw (values 32 36))
                (otherwise (values 0 8)))
            (loop for i from start below end
                  for is-r = (and (> i 0) (track-state-stereo-head-p (svref tracks (1- i))))
                  unless is-r do (push-idx i)))))
    (setf (session-vis-count sess) vcount)
    (when (/= armed (session-last-armed-count sess))
      (setf (session-last-armed-count sess) armed
            (session-armed-text sess) (format nil "~d CH ARMED" armed)))
    (when (/= active (session-last-active-count sess))
      (setf (session-last-active-count sess) active
            (session-active-layer-text sess) (format nil "ACTIVE (~d)" active)))))

;;; ---------------------------------------------------------------------------
;;; Track / Engine Synchronization
;;; ---------------------------------------------------------------------------

(defun session-aux-bus (sess bus)
  "Return AUX-BUS-STATE for BUS (0..7) in SESS, lazily initializing on live hot-reload."
  (let ((vec (session-aux-buses sess)))
    (unless (and vec (= (length vec) eng:+aux-bus-count+))
      (setf vec (make-default-aux-buses)
            (session-aux-buses sess) vec)
      (%refresh-aux-labels sess))
    (svref vec (max 0 (min (1- eng:+aux-bus-count+) bus)))))

(defun push-track-to-engine (sess idx)
  "Sync Lisp track IDX parameters down to the C RT engine atomics."
  (let ((e (session-engine sess))
        (tr (svref (session-tracks sess) idx)))
    (when e
      (eng:engine-set-track-gain e idx (track-state-gain tr))
      (eng:engine-set-track-trim e idx (track-state-trim tr))
      (eng:engine-set-track-pan e idx (track-state-pan tr))
      (eng:engine-set-track-armed e idx (track-state-armed-p tr))
      (eng:engine-set-track-monitor e idx (track-state-mon-p tr))
      (eng:engine-set-track-mute e idx (track-state-mute-p tr))
      (eng:engine-set-track-solo e idx (track-state-solo-p tr))
      (eng:engine-set-track-stereo-head e idx (track-state-stereo-head-p tr))
      (dotimes (b eng:+aux-bus-count+)
        (eng:engine-set-track-aux-send e idx b (track-aux-send tr b))))))

(defun aux-out-target-label (pair mono-p)
  "Format crisp ASCII hardware output label for AF16Rig AUX index PAIR (0-based, -1 = OFF)."
  (cond
    ((or (null pair) (< pair 0)) "OFF")
    ((>= pair 16)
     (let ((a (- pair 15)))
       (if mono-p
           (format nil "ADAT ~d" a)
           (format nil "ADAT ~d-~d" a (1+ a)))))
    (mono-p
     (format nil "Out ~d" (1+ pair)))
    (t
     (format nil "Out ~d-~d" (1+ pair) (+ pair 2)))))

(defun aux-out-pair-label (bus pair pre-p &optional mono-p custom-name)
  "Format cached ASCII route label for Aux bus BUS and start AUX index."
  (let* ((tag (or custom-name
                  (case bus (0 "A/B") (1 "C/D") (2 "REV") (otherwise (format nil "A~d" (1+ bus))))))
         (mode (if pre-p "PRE" "PST")))
    (cond
      ((or (null pair) (< pair 0))
       (format nil "~a OFF" tag))
      ((>= pair 16)
       (let ((a (- pair 15)))
         (if mono-p
             (format nil "~a AD~d ~a" tag a mode)
             (format nil "~a AD~d-~d ~a" tag a (1+ a) mode))))
      (mono-p
       (format nil "~a ~d(M) ~a" tag (1+ pair) mode))
      (t
       (format nil "~a ~d-~d ~a" tag (1+ pair) (+ pair 2) mode)))))

(defun aux-bus-pill-label (bus pair mono-p custom-name)
  "Format compact 7-9 char ASCII pill label for Master bay bus summary (e.g. A/B 3-4, REV 7-8)."
  (let ((tag (or custom-name
                 (case bus (0 "A/B") (1 "C/D") (2 "REV") (otherwise (format nil "A~d" (1+ bus)))))))
    (cond
      ((or (null pair) (< pair 0)) (format nil "~a OFF" tag))
      ((>= pair 16)
       (let ((a (- pair 15)))
         (if mono-p (format nil "~a A~d" tag a) (format nil "~a A~d-~d" tag a (1+ a)))))
      (mono-p (format nil "~a ~dM" tag (1+ pair)))
      (t (format nil "~a ~d-~d" tag (1+ pair) (+ pair 2))))))

(defun %format-send-pct (v)
  (if (<= v 0.005f0) "--" (format nil "~d%" (round (* v 100.0f0)))))

(defun %refresh-aux-labels (sess)
  (let ((buses (session-aux-buses sess))
        (tracks (session-tracks sess)))
    (when (and buses (= (length buses) eng:+aux-bus-count+))
      (dotimes (b eng:+aux-bus-count+)
        (let* ((ab (svref buses b))
               (rt (aux-bus-return-track ab))
               (short-tag (case b
                            (0 (if (string= (aux-bus-name ab) "OCTA A/B") "A/B" (aux-bus-name ab)))
                            (1 (if (string= (aux-bus-name ab) "OCTA C/D") "C/D" (aux-bus-name ab)))
                            (2 (if (string= (aux-bus-name ab) "REVERB")   "REV" (aux-bus-name ab)))
                            (otherwise (aux-bus-name ab)))))
          (setf (aux-bus-target-text ab) (aux-out-target-label (aux-bus-out-pair ab) (aux-bus-mono-p ab))
                (aux-bus-route-text ab)  (aux-out-pair-label b (aux-bus-out-pair ab) (aux-bus-pre-p ab)
                                                             (aux-bus-mono-p ab) short-tag)
                (aux-bus-pill-text ab)   (aux-bus-pill-label b (aux-bus-out-pair ab) (aux-bus-mono-p ab) short-tag)
                (aux-bus-gain-text ab)   (format nil "~d%" (round (* (aux-bus-gain ab) 100.0f0)))
                (aux-bus-return-text ab)
                (if (and (integerp rt) (<= 0 rt (1- eng:+max-tracks+)) tracks (svref tracks rt))
                    (let ((tr (svref tracks rt)))
                      (format nil "R:~a" (if (track-state-stereo-head-p tr)
                                             (track-state-stereo-num-text tr)
                                             (track-state-num-text tr))))
                    "RET:--"))))
      ;; Keep aux1/aux2 compatibility slots mirrored with Bus 0 & Bus 1
      (let ((b0 (svref buses 0))
            (b1 (svref buses 1)))
        (setf (session-aux1-name sess)       (aux-bus-name b0)
              (session-aux1-gain sess)       (aux-bus-gain b0)
              (session-aux1-pre-p sess)      (aux-bus-pre-p b0)
              (session-aux1-out-pair sess)   (aux-bus-out-pair b0)
              (session-aux1-route-text sess) (aux-bus-route-text b0)
              (session-aux2-name sess)       (aux-bus-name b1)
              (session-aux2-gain sess)       (aux-bus-gain b1)
              (session-aux2-pre-p sess)      (aux-bus-pre-p b1)
              (session-aux2-out-pair sess)   (aux-bus-out-pair b1)
              (session-aux2-route-text sess) (aux-bus-route-text b1))))))

(defun sync-all-to-engine (sess)
  "Sync all track, 8 aux bus, and master parameters from SESS to its native C engine."
  (let ((e (session-engine sess)))
    (%refresh-aux-labels sess)
    (when e
      (dotimes (i eng:+max-tracks+)
        (push-track-to-engine sess i))
      (eng:engine-set-master-gain e (session-master-gain sess))
      (eng:engine-set-master-dim e (session-master-dim-p sess))
      (eng:engine-set-master-mono e (session-master-mono-p sess))
      (dotimes (b eng:+aux-bus-count+)
        (let ((ab (session-aux-bus sess b)))
          (eng:engine-set-aux-gain e b (aux-bus-gain ab))
          (eng:engine-set-aux-pre e b (aux-bus-pre-p ab))
          (eng:engine-set-aux-mono e b (aux-bus-mono-p ab))
          (eng:engine-set-aux-return-track e b (aux-bus-return-track ab))
          (eng:engine-set-aux-out-pair e b (aux-bus-out-pair ab)))))))

(defun refresh-pw-catalog (sess)
  "Refresh cached PipeWire sources, sinks, track source labels, and status line."
  (let ((e (session-engine sess)))
    (when e
      (setf (session-pw-sources sess)
            (loop for p in (eng:engine-list-pw-sources e)
                  collect (make-pw-source :node-id (getf p :node-id)
                                          :port-id (getf p :port-id)
                                          :kind (getf p :kind)
                                          :label (getf p :label)
                                          :port-name (getf p :port-name)))
            (session-pw-sinks sess)
            (loop for p in (eng:engine-list-pw-sinks e)
                  collect (make-pw-sink :node-id (getf p :node-id)
                                        :label (getf p :label)))
            (session-status-line sess) (eng:engine-status-text e)
            (session-sink-line sess) (format nil "OUT: ~a" (eng:engine-active-sink-label e)))
      (let ((tsrcs (eng:engine-all-track-sources e)))
        (dotimes (i eng:+max-tracks+)
          (let ((tr (svref (session-tracks sess) i))
                (entry (svref tsrcs i)))
            (setf (track-state-source-kind tr) (car entry)
                  (track-state-source-label tr) (cdr entry))))))))

;;; ---------------------------------------------------------------------------
;;; S-Expression reel.lisp Persistence
;;; ---------------------------------------------------------------------------

(defun reel-file-path (root-dir)
  (merge-pathnames "reel.lisp" (uiop:ensure-directory-pathname root-dir)))

(defun take-directory (sess take)
  (merge-pathnames (format nil "takes/~a/" (take-entry-dir-name take))
                   (uiop:ensure-directory-pathname (session-root-dir sess))))

(defun active-take (sess)
  "Return the active TAKE-ENTRY in SESS."
  (or (find (session-active-take-id sess) (session-takes sess) :key #'take-entry-id)
      (first (session-takes sess))))

(defun save-reel (sess)
  "Persist SESS as a clean, human-readable S-expression in reel.lisp."
  (unless (session-root-dir sess)
    (return-from save-reel nil))
  (let ((path (reel-file-path (session-root-dir sess))))
    (ensure-directories-exist path)
    (let ((form
            `(:deftape-reel
              :version 1
              :name ,(session-reel-name sess)
              :active-take ,(session-active-take-id sess)
              :layer ,(session-layer sess)
              :density ,(session-density sess)
              :skin ,(session-skin sess)
              :master-gain ,(session-master-gain sess)
              :master-dim ,(session-master-dim-p sess)
              :master-mono ,(session-master-mono-p sess)
              :aux-buses ,(loop for b below eng:+aux-bus-count+
                                for ab = (session-aux-bus sess b)
                                collect (list :index b
                                              :name (aux-bus-name ab)
                                              :gain (aux-bus-gain ab)
                                              :pre (aux-bus-pre-p ab)
                                              :mono (aux-bus-mono-p ab)
                                              :out-pair (aux-bus-out-pair ab)
                                              :return-track (aux-bus-return-track ab)))
              :memo-1 ,(session-memo-1 sess)
              :memo-2 ,(session-memo-2 sess)
              :takes ,(loop for tk in (session-takes sess)
                            collect (list :id (take-entry-id tk)
                                          :label (take-entry-label tk)
                                          :starred (take-entry-starred-p tk)
                                          :dir (take-entry-dir-name tk)))
              :tracks ,(loop for i below eng:+max-tracks+
                             for tr = (svref (session-tracks sess) i)
                             collect (list :index i
                                           :name (track-state-name tr)
                                           :patched (track-state-patched-p tr)
                                           :armed (track-state-armed-p tr)
                                           :mon (track-state-mon-p tr)
                                           :mute (track-state-mute-p tr)
                                           :solo (track-state-solo-p tr)
                                           :stereo-head (track-state-stereo-head-p tr)
                                           :gain (track-state-gain tr)
                                           :trim (track-state-trim tr)
                                           :pan (track-state-pan tr)
                                           :aux-sends (loop for b below eng:+aux-bus-count+
                                                            collect (track-aux-send tr b)))))))
      (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
        (with-standard-io-syntax
          (let ((*print-readably* nil)
                (*print-pretty* t)
                (*print-case* :downcase))
            (format out ";;;; DEFTAPE Reel Session (S-expression format)~%")
            (prin1 form out)
            (terpri out)))))
    path))

(defun load-reel-into (sess path)
  "Load a saved reel.lisp file into SESS if present."
  (when (probe-file path)
    (let ((data (with-standard-io-syntax
                  (let ((*read-eval* nil))
                    (with-open-file (in path :direction :input)
                      (read in nil nil))))))
      (when (and (consp data) (eq (car data) :deftape-reel))
        (let ((pl (cdr data)))
          (when (stringp (getf pl :name))
            (setf (session-reel-name sess) (getf pl :name)))
          (when (integerp (getf pl :active-take))
            (setf (session-active-take-id sess) (getf pl :active-take)))
          (when (member (getf pl :layer) '(:active :b1 :b2 :b3 :b4 :pw))
            (setf (session-layer sess) (getf pl :layer)))
          (when (member (getf pl :density) '(:wide :compact))
            (setf (session-density sess) (getf pl :density)))
          (when (member (getf pl :skin) '(:slate :motif))
            (setf (session-skin sess) (getf pl :skin)))
          (when (numberp (getf pl :master-gain))
            (setf (session-master-gain sess) (coerce (getf pl :master-gain) 'single-float)
                  (session-master-db-text sess) (gain-to-db-string (session-master-gain sess))))
          (setf (session-master-dim-p sess) (not (null (getf pl :master-dim)))
                (session-master-mono-p sess) (not (null (getf pl :master-mono))))
          ;; Load 8 configurable Aux buses (with backward compatibility for v0.2 :aux1-*/:aux2-*)
          (let ((aux-list (getf pl :aux-buses)))
            (if (listp aux-list)
                (dolist (ap aux-list)
                  (let ((bi (getf ap :index)))
                    (when (and (integerp bi) (<= 0 bi (1- eng:+aux-bus-count+)))
                      (let ((ab (session-aux-bus sess bi)))
                        (when (stringp (getf ap :name))
                          (setf (aux-bus-name ab) (getf ap :name)))
                        (when (numberp (getf ap :gain))
                          (setf (aux-bus-gain ab) (coerce (getf ap :gain) 'single-float)))
                        (when (member :pre ap)
                          (setf (aux-bus-pre-p ab) (not (null (getf ap :pre)))))
                        (when (member :mono ap)
                          (setf (aux-bus-mono-p ab) (not (null (getf ap :mono)))))
                        (when (integerp (getf ap :out-pair))
                          (setf (aux-bus-out-pair ab) (getf ap :out-pair)))
                        (when (integerp (getf ap :return-track))
                          (setf (aux-bus-return-track ab) (getf ap :return-track)))))))
                ;; Legacy v0.2 fallback
                (let ((b0 (session-aux-bus sess 0))
                      (b1 (session-aux-bus sess 1)))
                  (when (numberp (getf pl :aux1-gain))
                    (setf (aux-bus-gain b0) (coerce (getf pl :aux1-gain) 'single-float)))
                  (when (numberp (getf pl :aux2-gain))
                    (setf (aux-bus-gain b1) (coerce (getf pl :aux2-gain) 'single-float)))
                  (when (member :aux1-pre pl)
                    (setf (aux-bus-pre-p b0) (not (null (getf pl :aux1-pre)))))
                  (when (member :aux2-pre pl)
                    (setf (aux-bus-pre-p b1) (not (null (getf pl :aux2-pre)))))
                  (when (integerp (getf pl :aux1-out-pair))
                    (setf (aux-bus-out-pair b0) (getf pl :aux1-out-pair)))
                  (when (integerp (getf pl :aux2-out-pair))
                    (setf (aux-bus-out-pair b1) (getf pl :aux2-out-pair))))))
          (%refresh-aux-labels sess)
          (when (integerp (getf pl :memo-1))
            (setf (session-memo-1 sess) (max 0 (getf pl :memo-1))))
          (when (integerp (getf pl :memo-2))
            (setf (session-memo-2 sess) (max 0 (getf pl :memo-2))))
          (let ((takes (getf pl :takes)))
            (when (and (listp takes) (plusp (length takes)))
              (setf (session-takes sess)
                    (loop for tk in takes
                          collect (make-take-entry
                                   :id (or (getf tk :id) 1)
                                   :label (or (getf tk :label) "Take 1")
                                   :starred-p (not (null (getf tk :starred)))
                                   :dir-name (or (getf tk :dir) "take-001"))))))
          (dolist (tp (getf pl :tracks))
            (let ((idx (getf tp :index)))
              (when (and (integerp idx) (<= 0 idx (1- eng:+max-tracks+)))
                (let ((tr (svref (session-tracks sess) idx)))
                  (when (stringp (getf tp :name))
                    (let ((nm (getf tp :name)))
                      ;; Migrate untouched early demo placeholder names to clean Analog 01..08 defaults
                      (setf (track-state-name tr)
                            (if (and (< idx (length *legacy-demo-track-names*))
                                     (string= nm (aref *legacy-demo-track-names* idx)))
                                (aref *default-track-names* idx)
                                nm))))
                  (setf (track-state-patched-p tr) (not (null (getf tp :patched)))
                        (track-state-armed-p tr) (not (null (getf tp :armed)))
                        (track-state-mon-p tr) (not (null (getf tp :mon)))
                        (track-state-mute-p tr) (not (null (getf tp :mute)))
                        (track-state-solo-p tr) (not (null (getf tp :solo)))
                        (track-state-stereo-head-p tr) (not (null (getf tp :stereo-head))))
                  (when (numberp (getf tp :gain))
                    (setf (track-state-gain tr) (coerce (getf tp :gain) 'single-float)
                          (track-state-db-text tr) (gain-to-db-string (track-state-gain tr))))
                  (when (numberp (getf tp :trim))
                    (setf (track-state-trim tr) (coerce (getf tp :trim) 'single-float)))
                  (when (numberp (getf tp :pan))
                    (setf (track-state-pan tr) (coerce (getf tp :pan) 'single-float)))
                  (let ((sends (getf tp :aux-sends))
                        (svec (track-state-aux-sends tr))
                        (tvec (track-state-aux-send-texts tr)))
                    (if (listp sends)
                        (loop for v in sends
                              for b from 0 below eng:+aux-bus-count+
                              when (numberp v) do
                                (let ((fv (max 0.0f0 (min 1.0f0 (coerce v 'single-float)))))
                                  (setf (aref svec b) fv
                                        (svref tvec b) (%format-send-pct fv))
                                  (when (= b 0) (setf (track-state-aux1-send tr) fv))
                                  (when (= b 1) (setf (track-state-aux2-send tr) fv))))
                        (progn
                          (when (numberp (getf tp :aux1))
                            (let ((fv (max 0.0f0 (min 1.0f0 (coerce (getf tp :aux1) 'single-float)))))
                              (setf (aref svec 0) fv (svref tvec 0) (%format-send-pct fv)
                                    (track-state-aux1-send tr) fv)))
                          (when (numberp (getf tp :aux2))
                            (let ((fv (max 0.0f0 (min 1.0f0 (coerce (getf tp :aux2) 'single-float)))))
                              (setf (aref svec 1) fv (svref tvec 1) (%format-send-pct fv)
                                    (track-state-aux2-send tr) fv))))))))))
          (%refresh-aux-labels sess))))))

(defun default-reel-directory ()
  (let ((env (sb-ext:posix-getenv "DEFTAPE_DATA")))
    (if (and env (plusp (length env)))
        (uiop:ensure-directory-pathname env)
        (merge-pathnames "deftape/default-reel/" (uiop:xdg-data-home)))))

(defun make-headless-reel (&optional (name "self-check"))
  "Create an engine-free REEL-SESSION for headless Tier 2 worker self-checks (no PipeWire or disk writes)."
  (let ((sess (make-reel-session :root-dir nil :reel-name name :status-line "Headless self-check")))
    (dotimes (i eng:+max-tracks+)
      (setf (svref (session-tracks sess) i)
            (make-track-state
             :index i
             :name (aref *default-track-names* i)
             :patched-p (or (< i 8) (= i 32) (= i 33))
             :armed-p (< i 4)
             :mon-p nil
             :stereo-head-p (or (= i 0) (= i 6) (= i 32))
             :gain 0.75f0
             :trim 0.50f0
             :pan 0.0f0
             :num-text (format nil "~2,'0d" (1+ i))
             :stereo-num-text (format nil "~2,'0d-~2,'0d" (1+ i) (+ i 2))
             :db-text "+0.0 dB")))
    (setf (session-takes sess)
          (list (make-take-entry :id 1 :label "Take 1" :starred-p nil :dir-name "take-001"))
          (session-active-take-id sess) 1
          (session-take-peaks-dirty-p sess) nil)
    (frames-to-vfd-into 0 eng:+sample-rate+ (session-vfd-text sess))
    (%refresh-aux-labels sess)
    (refresh-cached-counts sess)
    sess))

(defun open-reel (&key directory (pipewire t) (name "default-reel"))
  "Create or load a DEFTAPE reel session and start its C RT engine."
  (let* ((dir (uiop:ensure-directory-pathname (or directory (default-reel-directory))))
         (sess (make-reel-session :root-dir dir :reel-name name)))
    ;; Initialize 36 track structs with sensible Eurorack + 16Rig defaults
    (dotimes (i eng:+max-tracks+)
      (setf (svref (session-tracks sess) i)
            (make-track-state
             :index i
             :name (aref *default-track-names* i)
             :patched-p (or (< i 8) (= i 32) (= i 33))
             :armed-p (< i 4)
             :mon-p nil ; Safe default: hardware MON off
             :stereo-head-p (or (= i 0) (= i 6) (= i 32))
             :gain 0.75f0
             :trim 0.50f0
             :pan 0.0f0
             :num-text (format nil "~2,'0d" (1+ i))
             :stereo-num-text (format nil "~2,'0d-~2,'0d" (1+ i) (+ i 2))
             :db-text "0.0 dB")))
    (setf (session-takes sess)
          (list (make-take-entry :id 1 :label "Take 1" :starred-p nil :dir-name "take-001")))
    (setf (session-active-take-id sess) 1)

    (load-reel-into sess (reel-file-path dir))
    (setf (session-engine sess) (eng:engine-create :pipewire pipewire))
    (refresh-pw-catalog sess)
    (sync-all-to-engine sess)
    (let ((tk-dir (take-directory sess (active-take sess))))
      (ensure-directories-exist tk-dir)
      (eng:engine-set-take-dir (session-engine sess) tk-dir))
    (refresh-cached-counts sess)
    sess))

(defun close-reel (sess)
  "Save reel.lisp and cleanly shut down the native C engine."
  (when sess
    (ignore-errors (tuner-close sess))
    (ignore-errors (save-reel sess))
    (when (session-engine sess)
      (eng:engine-destroy (session-engine sess))
      (setf (session-engine sess) nil))))

;;; ---------------------------------------------------------------------------
;;; Live Telemetry Polling (Zero Allocation in Steady-State Idle)
;;; ---------------------------------------------------------------------------

(defun poll-telemetry (sess)
  "Pull atomic peak/clip/position telemetry from C engine. Returns T if visual state changed."
  (let ((e (session-engine sess)))
    (unless e (return-from poll-telemetry nil))
    (let* ((tracks (session-tracks sess))
           (cgen (eng:engine-catalog-gen e))
           (playing (eng:engine-playing-p e))
           (recording (eng:engine-recording-p e))
           (pos (eng:engine-position-frames e))
           (sr (max 1 (eng:engine-sample-rate e)))
           (tenths (floor (* pos 10) sr))
           (changed nil))
      (when (/= cgen (session-last-catalog-gen sess))
        (setf (session-last-catalog-gen sess) cgen)
        (refresh-pw-catalog sess)
        (refresh-cached-counts sess)
        (setf changed t))
      (when (/= tenths (session-last-vfd-tenths sess))
        (setf (session-last-vfd-tenths sess) tenths)
        (frames-to-vfd-into pos sr (session-vfd-text sess))
        (setf changed t))
      (when (or playing recording)
        (incf (session-reel-angle sess) (if recording 0.08f0 0.06f0))
        (when (> (session-reel-angle sess) 6.283185f0)
          (decf (session-reel-angle sess) 6.283185f0))
        (setf changed t))
      ;; Smoothly animate mechanical 3-head bridge & pinch roller engagement (0..1)
      (let* ((target-eng (if (or playing recording) 1.0f0 0.0f0))
             (cur-eng (session-head-engage sess))
             (diff (- target-eng cur-eng)))
        (when (> (abs diff) 0.005f0)
          (let ((step (if (> diff 0.0f0) 0.18f0 -0.18f0)))
            (setf (session-head-engage sess)
                  (if (< (abs diff) (abs step)) target-eng (+ cur-eng step)))
            (setf changed t))))
      (let ((tlen (eng:engine-take-length-frames e)))
        (when (/= tlen (session-take-length-frames sess))
          (setf (session-take-length-frames sess) tlen
                (session-take-peaks-dirty-p sess) t
                changed t)))
      (let* ((pflag (if playing 1 0))
             (rflag (if recording 1 0))
             (mbps-c (if recording (round (* (eng:engine-disk-write-mbps e) 100.0d0)) 0)))
        (when (or (/= pflag (session-last-play-state sess))
                  (/= rflag (session-last-rec-state sess))
                  (/= mbps-c (session-last-mbps-cents sess)))
          (setf (session-last-play-state sess) pflag
                (session-last-rec-state sess) rflag
                (session-last-mbps-cents sess) mbps-c
                (session-rate-text sess)
                (cond
                  (recording (format nil "REC DISK ~,2f MB/s" (/ mbps-c 100.0f0)))
                  (playing "PLAY | 0 xruns")
                  (t "STOP | 0 B idle")))
          (setf changed t)))
      (dotimes (i eng:+max-tracks+)
        (let* ((tr (svref tracks i))
               (pk (eng:engine-track-peak e i))
               (cl (eng:engine-track-clipped-p e i))
               (old-pk (track-state-peak tr))
               (old-hold (track-state-peak-hold tr)))
          (when (or (> (abs (- pk old-pk)) 0.004f0)
                    (not (eq cl (track-state-clipped-p tr))))
            (setf (track-state-peak tr) pk
                  (track-state-clipped-p tr) cl
                  changed t))
          (if (> pk old-hold)
              (setf (track-state-peak-hold tr) pk changed t)
              (when (> old-hold 0.005f0)
                (setf (track-state-peak-hold tr) (max pk (- old-hold 0.015f0))
                      changed t)))))
      (let ((ml (eng:engine-master-peak-l e))
            (mr (eng:engine-master-peak-r e)))
        (when (or (> (abs (- ml (session-master-peak-l sess))) 0.004f0)
                  (> (abs (- mr (session-master-peak-r sess))) 0.004f0))
          (setf (session-master-peak-l sess) ml
                (session-master-peak-r sess) mr
                changed t)))
      (let ((buses (session-aux-buses sess)))
        (when (and buses (= (length buses) eng:+aux-bus-count+))
          (dotimes (b eng:+aux-bus-count+)
            (let ((ab (svref buses b))
                  (al (eng:engine-aux-peak-l e b))
                  (ar (eng:engine-aux-peak-r e b)))
              (when (or (> (abs (- al (the single-float (aux-bus-peak-l ab)))) 0.004f0)
                        (> (abs (- ar (the single-float (aux-bus-peak-r ab)))) 0.004f0))
                (setf (aux-bus-peak-l ab) al
                      (aux-bus-peak-r ab) ar
                      changed t)
                (when (= b 0)
                  (setf (session-aux1-peak-l sess) al (session-aux1-peak-r sess) ar))
                (when (= b 1)
                  (setf (session-aux2-peak-l sess) al (session-aux2-peak-r sess) ar)))))))
      (when (and (>= (session-flash-track sess) 0)
                 (> (get-internal-real-time) (session-flash-until sess)))
        (setf (session-flash-track sess) -1
              changed t))
      (when (and (session-tuner-open-p sess) (poll-tuner sess))
        (setf changed t))
      changed)))

(defun session-moving-p (sess)
  "Return T when SESS needs high-rate UI animation (playing, recording, head motion, flashing, live meters, or open tuner)."
  (let ((e (session-engine sess)))
    (and e
         (or (session-tuner-open-p sess)
             (eng:engine-playing-p e)
             (eng:engine-recording-p e)
             (let ((he (session-head-engage sess)))
               (and (> he 0.005f0) (< he 0.995f0)))
             (>= (session-flash-track sess) 0)
             (> (session-master-peak-l sess) 0.01f0)
             (> (session-master-peak-r sess) 0.01f0)
             (loop for i below eng:+max-tracks+
                   thereis (> (track-state-peak (svref (session-tracks sess) i)) 0.01f0))))))

;;; ---------------------------------------------------------------------------
;;; Take WAV Waveform Peak Scanner (Pure SBCL IEEE-754 Float32, Cached)
;;; ---------------------------------------------------------------------------

(defun invalidate-take-peaks (sess)
  (setf (session-take-peaks-dirty-p sess) t))

(defun u32-le (buf off)
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)
          (ash (aref buf (+ off 2)) 16)
          (ash (aref buf (+ off 3)) 24)))

(defun u32->ieee-f32 (bits)
  (declare (type (unsigned-byte 32) bits))
  (let ((signed (if (logbitp 31 bits) (- bits #x100000000) bits)))
    (sb-kernel:make-single-float signed)))

(defun scan-wav-peaks (path track-idx)
  "Scan a mono 32-bit float IEEE WAV file into a TRACK-WAVE peak envelope, or NIL if absent/empty."
  (when (probe-file path)
    (with-open-file (in path :direction :input :element-type '(unsigned-byte 8)
                             :if-does-not-exist nil)
      (when in
        (let ((fsize (file-length in)))
          (when (and fsize (> fsize 44))
            (let* ((data-bytes (- fsize 44))
                   (frames (floor data-bytes 4)))
              (when (plusp frames)
                (file-position in 44)
                (let* ((tw (make-track-wave :track-idx track-idx :frames frames))
                       (mins (track-wave-mins tw))
                       (maxs (track-wave-maxs tw))
                       (buf (make-array 16384 :element-type '(unsigned-byte 8)))
                       (frames-seen 0))
                  (dotimes (b +wave-buckets+)
                    (setf (aref mins b) 0.0f0 (aref maxs b) 0.0f0))
                  (loop
                    (let ((n (read-sequence buf in)))
                      (when (< n 4) (return))
                      (let ((nsamp (floor n 4)))
                        (dotimes (k nsamp)
                          (let* ((s (u32->ieee-f32 (u32-le buf (* k 4))))
                                 (clamped (max -1.0f0 (min 1.0f0 s)))
                                 (b (min (1- +wave-buckets+)
                                         (floor (* (+ frames-seen k) +wave-buckets+) frames))))
                            (when (< clamped (aref mins b)) (setf (aref mins b) clamped))
                            (when (> clamped (aref maxs b)) (setf (aref maxs b) clamped))))
                        (incf frames-seen nsamp))))
                  tw)))))))))

(defun ensure-take-peaks (sess)
  "Return cached list of TRACK-WAVE structs for the active take, scanning WAVs when dirty."
  (when (session-take-peaks-dirty-p sess)
    (let* ((tk (active-take sess))
           (dir (and tk (take-directory sess tk)))
           (waves nil)
           (max-frames 0))
      (when (and dir (probe-file dir))
        (dotimes (i eng:+max-tracks+)
          (let* ((wav (merge-pathnames (format nil "ch~2,'0d.wav" (1+ i)) dir))
                 (tw (ignore-errors (scan-wav-peaks wav i))))
            (when tw
              (when (> (track-wave-frames tw) max-frames)
                (setf max-frames (track-wave-frames tw)))
              (push tw waves)))))
      (setf (session-take-peaks sess) (nreverse waves)
            (session-take-peaks-frames sess) max-frames
            (session-take-peaks-dirty-p sess) nil)))
  (session-take-peaks sess))

;;; ---------------------------------------------------------------------------
;;; User Actions
;;; ---------------------------------------------------------------------------

(defun select-take (sess take-id)
  "Switch active take reel to TAKE-ID and seek to 0."
  (let ((tk (find take-id (session-takes sess) :key #'take-entry-id)))
    (when tk
      (let ((e (session-engine sess)))
        (when e (eng:engine-stop e))
        (setf (session-active-take-id sess) take-id
              (session-take-peaks-dirty-p sess) t)
        (let ((dir (take-directory sess tk)))
          (ensure-directories-exist dir)
          (when e
            (eng:engine-set-take-dir e dir)
            (eng:engine-seek e 0))))
      (poll-telemetry sess)
      (set-toast sess (format nil "Switched to ~a" (take-entry-label tk)))
      (save-reel sess))))

(defun create-new-take (sess)
  "Create a fresh full-take slot and switch to it at 00:00:00.0."
  (let* ((next-id (1+ (reduce #'max (session-takes sess) :key #'take-entry-id :initial-value 0)))
         (tk (make-take-entry :id next-id
                              :label (format nil "Take ~d" next-id)
                              :starred-p nil
                              :dir-name (format nil "take-~3,'0d" next-id))))
    (setf (session-takes sess) (append (session-takes sess) (list tk)))
    (select-take sess next-id)
    (set-toast sess (format nil "Created ~a (rewound to 00:00:00.0)" (take-entry-label tk)))
    tk))

(defun toggle-star-take (sess)
  "Star or unstar the active take."
  (let ((tk (active-take sess)))
    (when tk
      (setf (take-entry-starred-p tk) (not (take-entry-starred-p tk)))
      (save-reel sess))))

(defun toggle-play (sess)
  "Toggle playback; stopping while recording also commits the take."
  (let ((e (session-engine sess)))
    (when e
      (if (eng:engine-playing-p e)
          (progn
            (eng:engine-stop e)
            (invalidate-take-peaks sess))
          (eng:engine-play e))
      (poll-telemetry sess))))

(defun stop-transport (sess)
  "Stop playback and recording."
  (let ((e (session-engine sess)))
    (when e
      (let ((was-rec (eng:engine-recording-p e)))
        (eng:engine-stop e)
        (when was-rec (invalidate-take-peaks sess)))
      (poll-telemetry sess))))

(defun toggle-record (sess)
  "Toggle recording on all armed tracks."
  (let ((e (session-engine sess)))
    (when e
      (if (eng:engine-recording-p e)
          (progn
            (eng:engine-record-stop e)
            (invalidate-take-peaks sess)
            (poll-telemetry sess)
            (set-toast sess "Punch-out: take WAVs updated"))
          (progn
            (when (zerop (armed-channel-count sess))
              (setf (track-state-armed-p (svref (session-tracks sess) 0)) t
                    (track-state-patched-p (svref (session-tracks sess) 0)) t)
              (push-track-to-engine sess 0)
              (refresh-cached-counts sess))
            (eng:engine-record-start e)
            (poll-telemetry sess)
            (set-toast sess (format nil "Recording ~d ch -> ~a"
                                    (armed-channel-count sess)
                                    (take-entry-dir-name (active-take sess)))))))))

(defun seek-to-frame (sess frame &optional toast-msg)
  "Seek transport cleanly to FRAME, updating VFD counter and reel angle immediately."
  (let ((e (session-engine sess)))
    (when e
      (let* ((sr (max 1 (eng:engine-sample-rate e)))
             (old-pos (eng:engine-position-frames e))
             (target (max 0 (truncate frame)))
             (delta-sec (/ (float (- target old-pos) 1.0f0) (float sr 1.0f0))))
        (eng:engine-seek e target)
        ;; Immediately reflect new counter & spin reels visually even when stopped
        (setf (session-last-vfd-tenths sess) (floor (* target 10) sr))
        (frames-to-vfd-into target sr (session-vfd-text sess))
        (let ((spin (max -1.8f0 (min 1.8f0 (* delta-sec 0.45f0)))))
          (setf (session-reel-angle sess)
                (mod (+ (session-reel-angle sess) spin 6.2831855f0) 6.2831855f0)))
        (when toast-msg
          (set-toast sess toast-msg))))))

(defun return-to-zero (sess)
  "Seek tape counter to 00:00:00.0."
  (seek-to-frame sess 0 "RTZ -> 00:00:00.0"))

(defun rewind-jump (sess &optional (seconds 5))
  "Rewind transport by SECONDS."
  (let ((e (session-engine sess)))
    (when e
      (let* ((sr (max 1 (eng:engine-sample-rate e)))
             (pos (eng:engine-position-frames e))
             (delta (* seconds sr))
             (target (if (> pos delta) (- pos delta) 0)))
        (seek-to-frame sess target)
        (set-toast sess (format nil "REW -~ds -> ~a" seconds (session-vfd-text sess)))))))

(defun forward-jump (sess &optional (seconds 5))
  "Fast-forward transport by SECONDS."
  (let ((e (session-engine sess)))
    (when e
      (let* ((sr (max 1 (eng:engine-sample-rate e)))
             (pos (eng:engine-position-frames e))
             (target (+ pos (* seconds sr))))
        (seek-to-frame sess target)
        (set-toast sess (format nil "FF +~ds -> ~a" seconds (session-vfd-text sess)))))))

(defun store-memo (sess slot)
  "Store current tape frame into MEMO 1 or MEMO 2."
  (let ((e (session-engine sess)))
    (when e
      (let ((pos (eng:engine-position-frames e)))
        (if (= slot 1)
            (setf (session-memo-1 sess) pos)
            (setf (session-memo-2 sess) pos))
        (set-toast sess (format nil "Stored MEMO ~d (~a)" slot (session-vfd-text sess)))
        (save-reel sess)))))

(defun goto-memo (sess slot)
  "Locate transport to MEMO 1 or MEMO 2."
  (let ((pos (if (= slot 1) (session-memo-1 sess) (session-memo-2 sess))))
    (seek-to-frame sess pos)
    (set-toast sess (format nil "Located MEMO ~d -> ~a" slot (session-vfd-text sess)))))

(defun rename-track (sess idx new-name)
  "Rename track IDX to NEW-NAME (falls back to hardware default if blank) and save reel."
  (when (<= 0 idx (1- eng:+max-tracks+))
    (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or new-name "")))
           (final (if (plusp (length trimmed))
                      (subseq trimmed 0 (min 24 (length trimmed)))
                      (aref *default-track-names* idx)))
           (tr (svref (session-tracks sess) idx)))
      (setf (track-state-name tr) final)
      (set-toast sess (format nil "Ch ~2,'0d renamed to ~a" (1+ idx) final))
      (save-reel sess))))

(defun patch-track-to-source (sess idx src)
  "Directly patch track IDX (and its stereo mate if next source is R pair) to PW-SOURCE SRC."
  (let ((e (session-engine sess))
        (tr (svref (session-tracks sess) idx)))
    (when (and e src)
      (eng:engine-patch-track-port e idx (pw-source-node-id src) (pw-source-port-id src))
      (setf (track-state-patched-p tr) t
            (track-state-source-label tr) (pw-source-label src)
            (track-state-source-kind tr) (pw-source-kind src)
            (track-state-source-node-id tr) (pw-source-node-id src)
            (track-state-source-port-id tr) (pw-source-port-id src))
      ;; If stereo-linked, auto-patch the right mate to the next port on the same node if available
      (when (and (track-state-stereo-head-p tr) (< (1+ idx) eng:+max-tracks+))
        (let* ((srcs (session-pw-sources sess))
               (pos (position src srcs :test #'eq))
               (next (and pos (< (1+ pos) (length srcs)) (nth (1+ pos) srcs))))
          (when (and next (= (pw-source-node-id next) (pw-source-node-id src)))
            (let ((mate (svref (session-tracks sess) (1+ idx))))
              (eng:engine-patch-track-port e (1+ idx) (pw-source-node-id next) (pw-source-port-id next))
              (setf (track-state-patched-p mate) t
                    (track-state-source-label mate) (pw-source-label next)
                    (track-state-source-kind mate) (pw-source-kind next)
                    (track-state-source-node-id mate) (pw-source-node-id next)
                    (track-state-source-port-id mate) (pw-source-port-id next))))))
      (refresh-cached-counts sess)
      (set-toast sess (format nil "Ch ~2,'0d -> ~a" (1+ idx) (pw-source-label src))))))

(defun unpatch-track (sess idx)
  "Disconnect PipeWire input link(s) on track IDX (and stereo mate if linked)."
  (let ((e (session-engine sess))
        (tr (svref (session-tracks sess) idx)))
    (when e
      (eng:engine-unpatch-track e idx)
      (setf (track-state-source-label tr) "Unpatched"
            (track-state-source-kind tr) eng:+src-none+
            (track-state-source-node-id tr) 0
            (track-state-source-port-id tr) 0)
      (when (and (track-state-stereo-head-p tr) (< (1+ idx) eng:+max-tracks+))
        (let ((mate (svref (session-tracks sess) (1+ idx))))
          (eng:engine-unpatch-track e (1+ idx))
          (setf (track-state-source-label mate) "Unpatched"
                (track-state-source-kind mate) eng:+src-none+
                (track-state-source-node-id mate) 0
                (track-state-source-port-id mate) 0)))
      (refresh-cached-counts sess)
      (set-toast sess (format nil "Ch ~2,'0d unpatched" (1+ idx))))))

(defun set-track-gain (sess idx val)
  (let* ((v (max 0.0f0 (min 1.0f0 (coerce val 'single-float))))
         (tr (svref (session-tracks sess) idx)))
    (setf (track-state-gain tr) v
          (track-state-db-text tr) (gain-to-db-string v))
    (push-track-to-engine sess idx)))

(defun set-track-trim (sess idx val)
  (let* ((v (max 0.0f0 (min 1.0f0 (coerce val 'single-float))))
         (tr (svref (session-tracks sess) idx)))
    (setf (track-state-trim tr) v)
    (push-track-to-engine sess idx)))

(defun set-track-pan (sess idx val)
  (let* ((v (max -1.0f0 (min 1.0f0 (coerce val 'single-float))))
         (tr (svref (session-tracks sess) idx)))
    (setf (track-state-pan tr) v)
    (push-track-to-engine sess idx)))

(defun track-return-guard-p (sess track-idx bus)
  "Return T if TRACK-IDX (or its stereo head) is tagged as Aux bus BUS's hardware return track."
  (when (and (<= 0 track-idx (1- eng:+max-tracks+)) (<= 0 bus (1- eng:+aux-bus-count+)))
    (let* ((ab (session-aux-bus sess bus))
           (rt (aux-bus-return-track ab)))
      (and (integerp rt) (>= rt 0)
           (or (= rt track-idx)
               (and (> track-idx 0)
                    (track-state-stereo-head-p (svref (session-tracks sess) (1- track-idx)))
                    (= rt (1- track-idx))))))))

(defun %set-track-send-slot! (tr bus v)
  (let ((svec (track-state-aux-sends tr))
        (tvec (track-state-aux-send-texts tr)))
    (unless (and svec (= (length svec) eng:+aux-bus-count+))
      (setf svec (make-array eng:+aux-bus-count+ :element-type 'single-float :initial-element 0.0f0)
            (track-state-aux-sends tr) svec))
    (unless (and tvec (= (length tvec) eng:+aux-bus-count+))
      (setf tvec (make-array eng:+aux-bus-count+ :initial-element "--")
            (track-state-aux-send-texts tr) tvec))
    (setf (aref (the (simple-array single-float (*)) svec) bus) v
          (svref tvec bus) (%format-send-pct v))
    (when (= bus 0) (setf (track-state-aux1-send tr) v))
    (when (= bus 1) (setf (track-state-aux2-send tr) v))))

(defun set-track-aux-send (sess idx bus val)
  "Set track IDX's send level [0..1] to Aux bus BUS (0..7), enforcing feedback guard."
  (when (and (<= 0 idx (1- eng:+max-tracks+)) (<= 0 bus (1- eng:+aux-bus-count+)))
    (when (track-return-guard-p sess idx bus)
      (set-toast sess (format nil "Feedback guard: Ch ~2,'0d is ~a return!" (1+ idx) (aux-bus-name (session-aux-bus sess bus))))
      (return-from set-track-aux-send nil))
    (let* ((v (max 0.0f0 (min 1.0f0 (coerce val 'single-float))))
           (tracks (session-tracks sess))
           (tr (svref tracks idx)))
      (%set-track-send-slot! tr bus v)
      (when (and (track-state-stereo-head-p tr) (< (1+ idx) eng:+max-tracks+))
        (%set-track-send-slot! (svref tracks (1+ idx)) bus v))
      (when (session-engine sess)
        (eng:engine-set-track-aux-send (session-engine sess) idx bus v)))))

(defun clear-track-aux-sends (sess idx)
  "Zero all 8 Aux sends on track IDX."
  (dotimes (b eng:+aux-bus-count+)
    (unless (track-return-guard-p sess idx b)
      (set-track-aux-send sess idx b 0.0f0)))
  (save-reel sess))

(defun set-aux-gain (sess bus val)
  "Set Aux bus BUS (0..7) master output gain [0..1.5]."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let ((v (max 0.0f0 (min 1.5f0 (coerce val 'single-float))))
          (ab (session-aux-bus sess bus)))
      (setf (aux-bus-gain ab) v)
      (%refresh-aux-labels sess)
      (when (session-engine sess)
        (eng:engine-set-aux-gain (session-engine sess) bus v)))))

(defun rename-aux-bus (sess bus new-name)
  "Rename Aux bus BUS (0..7) and persist to reel.lisp (auto-syncs to Roto-Control OLEDs)."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let* ((clean (string-trim '(#\Space #\Tab #\Newline #\Return) (or new-name "")))
           (final (if (plusp (length clean))
                      (subseq clean 0 (min 12 (length clean)))
                      (format nil "AUX ~d" (1+ bus))))
           (ab (session-aux-bus sess bus)))
      (setf (aux-bus-name ab) final)
      (%refresh-aux-labels sess)
      (set-toast sess (format nil "Bus ~d renamed to ~a" (1+ bus) final))
      (save-reel sess))))

(defun toggle-aux-pre (sess bus)
  "Toggle pre-fader vs post-fader mode on Aux bus BUS (0..7)."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let* ((ab (session-aux-bus sess bus))
           (pre (setf (aux-bus-pre-p ab) (not (aux-bus-pre-p ab)))))
      (%refresh-aux-labels sess)
      (when (session-engine sess)
        (eng:engine-set-aux-pre (session-engine sess) bus pre))
      (set-toast sess (format nil "~a -> ~a" (aux-bus-name ab) (if pre "PRE-FADER" "POST-FADER")))
      (save-reel sess))))

(defun toggle-aux-mono (sess bus)
  "Toggle Stereo pair vs Mono single-jack mode on Aux bus BUS (0..7)."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let* ((ab (session-aux-bus sess bus))
           (mono (setf (aux-bus-mono-p ab) (not (aux-bus-mono-p ab)))))
      ;; Snap odd jack index to even when returning to stereo pair
      (when (and (not mono) (>= (aux-bus-out-pair ab) 0) (oddp (aux-bus-out-pair ab)))
        (setf (aux-bus-out-pair ab) (max 2 (1- (aux-bus-out-pair ab)))))
      (%refresh-aux-labels sess)
      (when (session-engine sess)
        (eng:engine-set-aux-mono (session-engine sess) bus mono)
        (eng:engine-set-aux-out-pair (session-engine sess) bus (aux-bus-out-pair ab)))
      (set-toast sess (format nil "~a -> ~a (~a)"
                              (aux-bus-name ab)
                              (if mono "MONO" "STEREO")
                              (aux-bus-target-text ab)))
      (save-reel sess))))

(defparameter *aux-stereo-out-choices* #(2 4 6 8 10 12 14 16 18 20 22 24 26 28 30 -1))
(defparameter *aux-mono-out-choices*   #(2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 -1))

(defun set-aux-out-pair (sess bus pair)
  "Explicitly route Aux bus BUS (0..7) to AF16Rig AUX index PAIR (-1 = OFF)."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let ((ab (session-aux-bus sess bus)))
      (setf (aux-bus-out-pair ab) pair)
      (%refresh-aux-labels sess)
      (when (session-engine sess)
        (eng:engine-set-aux-out-pair (session-engine sess) bus pair))
      (set-toast sess (format nil "~a -> AF16Rig ~a" (aux-bus-name ab) (aux-bus-target-text ab)))
      (save-reel sess))))

(defun cycle-aux-out-pair (sess bus &optional (delta 1))
  "Cycle Aux bus BUS hardware output on AF16Rig (Stereo pairs or Mono jacks, plus ADAT & OFF)."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let* ((ab (session-aux-bus sess bus))
           (choices (if (aux-bus-mono-p ab) *aux-mono-out-choices* *aux-stereo-out-choices*))
           (cur (aux-bus-out-pair ab))
           (pos (or (position cur choices) (1- (length choices))))
           (nxt (aref choices (mod (+ pos delta) (length choices)))))
      (set-aux-out-pair sess bus nxt))))

(defun set-aux-return-track (sess bus track-idx)
  "Assign hardware return track TRACK-IDX (-1 clears) to Aux bus BUS for feedback-loop protection."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let* ((ab (session-aux-bus sess bus))
           (clean (if (and (integerp track-idx) (<= 0 track-idx (1- eng:+max-tracks+))) track-idx -1)))
      (setf (aux-bus-return-track ab) clean)
      ;; Zero any existing send on that return track so activating guard immediately cuts loops
      (when (>= clean 0)
        (let ((tr (svref (session-tracks sess) clean)))
          (%set-track-send-slot! tr bus 0.0f0)
          (when (and (track-state-stereo-head-p tr) (< (1+ clean) eng:+max-tracks+))
            (%set-track-send-slot! (svref (session-tracks sess) (1+ clean)) bus 0.0f0))
          (when (session-engine sess)
            (eng:engine-set-track-aux-send (session-engine sess) clean bus 0.0f0))))
      (%refresh-aux-labels sess)
      (when (session-engine sess)
        (eng:engine-set-aux-return-track (session-engine sess) bus clean))
      (set-toast sess (if (>= clean 0)
                          (format nil "~a return guard -> Ch ~2,'0d (~a)"
                                  (aux-bus-name ab) (1+ clean) (track-state-name (svref (session-tracks sess) clean)))
                          (format nil "~a return guard cleared" (aux-bus-name ab))))
      (save-reel sess))))

(defun cycle-aux-return-track (sess bus &optional (delta 1))
  "Cycle Aux bus BUS return-track assignment across -- and all non-slave channels."
  (when (<= 0 bus (1- eng:+aux-bus-count+))
    (let* ((tracks (session-tracks sess))
           (opts (cons -1 (loop for i below eng:+max-tracks+
                                unless (and (> i 0) (track-state-stereo-head-p (svref tracks (1- i))))
                                  collect i)))
           (cur (aux-bus-return-track (session-aux-bus sess bus)))
           (pos (or (position cur opts) 0))
           (nxt (nth (mod (+ pos delta) (length opts)) opts)))
      (set-aux-return-track sess bus nxt))))

(defun toggle-track-armed (sess idx)
  (let ((tr (svref (session-tracks sess) idx)))
    (setf (track-state-armed-p tr) (not (track-state-armed-p tr)))
    (when (track-state-armed-p tr)
      (setf (track-state-patched-p tr) t))
    (push-track-to-engine sess idx)
    (refresh-cached-counts sess)))

(defun toggle-track-monitor (sess idx)
  (let ((tr (svref (session-tracks sess) idx)))
    (setf (track-state-mon-p tr) (not (track-state-mon-p tr)))
    (push-track-to-engine sess idx)))

(defun toggle-track-mute (sess idx)
  (let ((tr (svref (session-tracks sess) idx)))
    (setf (track-state-mute-p tr) (not (track-state-mute-p tr)))
    (push-track-to-engine sess idx)))

(defun toggle-track-solo (sess idx)
  (let ((tr (svref (session-tracks sess) idx)))
    (setf (track-state-solo-p tr) (not (track-state-solo-p tr)))
    (push-track-to-engine sess idx)))

(defun toggle-stereo-link (sess idx)
  "Toggle stereo-link on even channel IDX (pairing IDX and IDX+1 onto one strip)."
  (when (and (evenp idx) (< (1+ idx) eng:+max-tracks+))
    (let ((tr (svref (session-tracks sess) idx))
          (mate (svref (session-tracks sess) (1+ idx))))
      (setf (track-state-stereo-head-p tr) (not (track-state-stereo-head-p tr)))
      (when (track-state-stereo-head-p tr)
        (setf (track-state-patched-p mate) (track-state-patched-p tr))
        (when (= (session-selected-track sess) (1+ idx))
          (setf (session-selected-track sess) idx))
        (dotimes (b eng:+aux-bus-count+)
          (%set-track-send-slot! mate b (track-aux-send tr b))))
      (push-track-to-engine sess idx)
      (refresh-cached-counts sess)
      (set-toast sess (if (track-state-stereo-head-p tr)
                          (format nil "Stereo-linked Ch ~2,'0d-~2,'0d" (1+ idx) (+ idx 2))
                          (format nil "Unlinked Ch ~2,'0d & ~2,'0d" (1+ idx) (+ idx 2)))))))

(defun cycle-track-source (sess idx)
  "Cycle TRACK IDX through discovered live PipeWire capture sources."
  (let ((srcs (session-pw-sources sess))
        (tr (svref (session-tracks sess) idx))
        (e (session-engine sess)))
    (when (and e srcs)
      (let* ((pos (position (track-state-source-label tr) srcs :key #'pw-source-label :test #'string=))
             (next (nth (mod (if pos (1+ pos) 0) (length srcs)) srcs)))
        (eng:engine-patch-track-port e idx (pw-source-node-id next) (pw-source-port-id next))
        (setf (track-state-patched-p tr) t
              (track-state-source-label tr) (pw-source-label next)
              (track-state-source-kind tr) (pw-source-kind next)
              (track-state-source-node-id tr) (pw-source-node-id next)
              (track-state-source-port-id tr) (pw-source-port-id next))
        (refresh-cached-counts sess)
        (set-toast sess (format nil "Ch ~2,'0d -> ~a" (1+ idx) (pw-source-label next)))))))

(defun set-master-gain (sess val)
  (let ((v (max 0.0f0 (min 1.0f0 (coerce val 'single-float)))))
    (setf (session-master-gain sess) v
          (session-master-db-text sess) (gain-to-db-string v))
    (when (session-engine sess)
      (eng:engine-set-master-gain (session-engine sess) v))))

(defun toggle-master-dim (sess)
  (setf (session-master-dim-p sess) (not (session-master-dim-p sess)))
  (when (session-engine sess)
    (eng:engine-set-master-dim (session-engine sess) (session-master-dim-p sess))))

(defun toggle-master-mono (sess)
  (setf (session-master-mono-p sess) (not (session-master-mono-p sess)))
  (when (session-engine sess)
    (eng:engine-set-master-mono (session-engine sess) (session-master-mono-p sess))))

(defun cycle-output-sink (sess)
  "Cycle master stereo output among discovered PipeWire sinks."
  (let ((sinks (session-pw-sinks sess))
        (e (session-engine sess)))
    (when (and e sinks)
      (let* ((next-i (mod (1+ (session-sink-index sess)) (length sinks)))
             (sink (nth next-i sinks)))
        (setf (session-sink-index sess) next-i)
        (eng:engine-set-output-sink e (pw-sink-node-id sink))
        (refresh-pw-catalog sess)
        (set-toast sess (format nil "Output -> ~a" (pw-sink-label sink)))))))

(defun rescan-rig (sess)
  "Trigger an asynchronous PipeWire rig rescan (never blocks UI thread)."
  (let ((e (session-engine sess)))
    (when e
      (eng:engine-request-rescan e)
      (set-toast sess "Rescanning PipeWire rig..."))))

(defun restart-engine (sess)
  "Bounce the out-of-process deftape-engined service and re-sync session state."
  (let ((old (session-engine sess)))
    (setf (session-engine sess) (eng:engine-restart old)
          (session-last-catalog-gen sess) -1)
    (sync-all-to-engine sess)
    (let ((tk-dir (take-directory sess (active-take sess))))
      (ensure-directories-exist tk-dir)
      (eng:engine-set-take-dir (session-engine sess) tk-dir))
    (refresh-pw-catalog sess)
    (refresh-cached-counts sess)
    (set-toast sess (format nil "Restarted deftape-engined (PID ~d)"
                            (eng:engine-daemon-pid (session-engine sess))))))

(defun arm-visible-tracks (sess)
  "Arm all strips currently visible in the active layer."
  (let ((vis (session-vis-indices sess)))
    (dotimes (k (session-vis-count sess))
      (let* ((idx (aref vis k))
             (tr (svref (session-tracks sess) idx)))
        (setf (track-state-armed-p tr) t
              (track-state-patched-p tr) t)
        (push-track-to-engine sess idx)))
    (refresh-cached-counts sess)))

(defun disarm-all-tracks (sess)
  "Disarm every track and punch out of recording."
  (when (session-engine sess)
    (eng:engine-record-stop (session-engine sess)))
  (dotimes (i eng:+max-tracks+)
    (setf (track-state-armed-p (svref (session-tracks sess) i)) nil)
    (push-track-to-engine sess i))
  (refresh-cached-counts sess))

(defun clear-all-clips (sess)
  "Clear all clip latches in engine and session."
  (when (session-engine sess)
    (eng:engine-clear-all-clips (session-engine sess)))
  (dotimes (i eng:+max-tracks+)
    (setf (track-state-clipped-p (svref (session-tracks sess) i)) nil)))

(defun jump-to-channel (sess ch-idx)
  "Jump fader bank to CH-IDX (0..35), clear its clip latch if set, and highlight it."
  (when (<= 0 ch-idx (1- eng:+max-tracks+))
    (let* ((tracks (session-tracks sess))
           (tr (svref tracks ch-idx))
           (head (if (and (> ch-idx 0) (track-state-stereo-head-p (svref tracks (1- ch-idx))))
                     (1- ch-idx)
                     ch-idx)))
      (when (track-state-clipped-p tr)
        (when (session-engine sess)
          (eng:engine-clear-track-clip (session-engine sess) ch-idx))
        (setf (track-state-clipped-p tr) nil))
      (setf (session-layer sess)
            (cond ((< ch-idx 8) :b1)
                  ((< ch-idx 16) :b2)
                  ((< ch-idx 24) :b3)
                  ((< ch-idx 32) :b4)
                  (t :pw))
            (session-flash-track sess) head
            (session-flash-until sess)
            (+ (get-internal-real-time) (round (* 0.85 internal-time-units-per-second))))
      (refresh-cached-counts sess)
      (set-toast sess (format nil "Jumped to Ch ~2,'0d (~a)" (1+ ch-idx) (track-state-name tr))))))

;;; ---------------------------------------------------------------------------
;;; Queries (0 B Allocation)
;;; ---------------------------------------------------------------------------

(defun visible-strip-indices (sess) (session-vis-indices sess))
(defun visible-strip-count (sess) (session-vis-count sess))

(defun channel-visible-p (sess ch-idx)
  "Return T if physical channel CH-IDX is currently displayed on the faders."
  (let ((vis (session-vis-indices sess))
        (cnt (session-vis-count sess))
        (tracks (session-tracks sess)))
    (dotimes (k cnt nil)
      (let ((h (aref vis k)))
        (when (or (= h ch-idx)
                  (and (track-state-stereo-head-p (svref tracks h))
                       (= (1+ h) ch-idx)))
          (return t))))))

(defun armed-channel-count (sess)
  (let ((n 0) (tracks (session-tracks sess)))
    (dotimes (i eng:+max-tracks+ n)
      (let ((is-r (and (> i 0) (track-state-stereo-head-p (svref tracks (1- i))))))
        (when (and (not is-r) (track-state-armed-p (svref tracks i)))
          (incf n (if (track-state-stereo-head-p (svref tracks i)) 2 1)))))))

(defun active-channel-count (sess)
  (let ((n 0) (tracks (session-tracks sess)))
    (dotimes (i eng:+max-tracks+ n)
      (let ((tr (svref tracks i)))
        (when (or (track-state-patched-p tr) (track-state-armed-p tr))
          (incf n))))))

(defun clip-count (sess)
  (let ((n 0) (tracks (session-tracks sess)))
    (dotimes (i eng:+max-tracks+ n)
      (when (track-state-clipped-p (svref tracks i))
        (incf n)))))

;;; ---------------------------------------------------------------------------
;;; Studio Eurorack Tuner State, Pitch Math & Zero-Alloc SHM Sync
;;; ---------------------------------------------------------------------------

(defparameter *tuner-note-names*
  #("C" "C#" "D" "D#" "E" "F" "F#" "G" "G#" "A" "A#" "B"))

(defclass tuner-state ()
  ((open-p        :initform nil    :accessor tuner-open-p)
   (view-mode     :initform :rack  :accessor tuner-view-mode)      ; :rack | :multi | :desk
   (tracks        :initform (make-array eng:+tuner-slots+ :element-type 'fixnum
                                        :initial-contents '(0 1 2 3))
                  :reader tuner-tracks)
   (focus-slot    :initform 0      :accessor tuner-focus-slot)     ; 0..3
   (a4-hz         :initform 440.0f0 :accessor tuner-a4-hz)         ; 430..450
   (tol-cents     :initform 2.0f0  :accessor tuner-tol-cents)      ; 1.0 | 2.0 | 5.0
   (ref-mode      :initform :abs   :accessor tuner-ref-mode)       ; :abs | :rel (relative to slot 0)
   (interval-st   :initform 0.0f0  :accessor tuner-interval-st)    ; 0, -12, +7, +12, +0.07 (+7c)
   (audition-p    :initform nil    :accessor tuner-audition-p)
   (ref-sine-p    :initform nil    :accessor tuner-ref-sine-p)
   (auto-follow-p :initform nil    :accessor tuner-auto-follow-p)
   (last-ref-hz   :initform 440.0f0 :accessor %tuner-last-ref-hz)
   (last-seq      :initform 0      :accessor %tuner-last-seq)
   (last-tick     :initform 0      :accessor %tuner-last-tick)
   (strobe-coarse :initform 0.0f0  :accessor tuner-strobe-coarse)
   (strobe-fine   :initform 0.0f0  :accessor tuner-strobe-fine)
   ;; Per-slot live telemetry arrays (0 B steady-state!)
   (slot-hz       :initform (make-array eng:+tuner-slots+ :element-type 'single-float :initial-element 0.0f0)
                  :reader %tuner-slot-hz-vec)
   (slot-conf     :initform (make-array eng:+tuner-slots+ :element-type 'single-float :initial-element 0.0f0)
                  :reader %tuner-slot-conf-vec)
   (slot-rms      :initform (make-array eng:+tuner-slots+ :element-type 'single-float :initial-element 0.0f0)
                  :reader %tuner-slot-rms-vec)
   (slot-cents    :initform (make-array eng:+tuner-slots+ :element-type 'single-float :initial-element 0.0f0)
                  :reader %tuner-slot-cents-vec)
   (slot-midi     :initform (make-array eng:+tuner-slots+ :element-type 'fixnum :initial-element -1)
                  :reader %tuner-slot-midi-vec)
   (slot-target   :initform (make-array eng:+tuner-slots+ :element-type 'single-float :initial-element 440.0f0)
                  :reader %tuner-slot-target-vec)
   (scope-buf     :initform (make-array eng:+tuner-scope-len+ :element-type 'single-float :initial-element 0.0f0)
                  :reader tuner-scope-buf))
  (:documentation "State for DEFTAPE's Studio Eurorack Tuner (dual-band VFD strobe, 4-osc strip, relative/interval tuning)."))

(defun session-tuner (sess)
  "Return SESS's TUNER-STATE, lazily initializing on live Tier 2 hot-reload."
  (or (%session-tuner-slot sess)
      (setf (%session-tuner-slot sess) (make-instance 'tuner-state))))

(defun session-tuner-open-p (sess)
  "Return T when SESS's Studio Eurorack Tuner is currently open (0 B)."
  (let ((ts (and sess (%session-tuner-slot sess))))
    (and ts (tuner-open-p ts))))

(defun tuner-slot-hz (ts slot)
  "Return the detected frequency in Hz for tuner SLOT (0..3), or 0.0 when unpitched."
  (aref (%tuner-slot-hz-vec ts) slot))
(defun tuner-slot-conf (ts slot)
  "Return the YIN pitch confidence [0..1] for tuner SLOT (0..3)."
  (aref (%tuner-slot-conf-vec ts) slot))
(defun tuner-slot-rms (ts slot)
  "Return the pre-fader input RMS level for tuner SLOT (0..3)."
  (aref (%tuner-slot-rms-vec ts) slot))
(defun tuner-slot-cents (ts slot)
  "Return the signed cents deviation from target pitch for tuner SLOT (0..3)."
  (aref (%tuner-slot-cents-vec ts) slot))
(defun tuner-slot-midi (ts slot)
  "Return the nearest MIDI note number (0..127) for tuner SLOT (0..3), or -1 if unpitched."
  (aref (%tuner-slot-midi-vec ts) slot))
(defun tuner-slot-target-hz (ts slot)
  "Return the target reference frequency in Hz for tuner SLOT (0..3)."
  (aref (%tuner-slot-target-vec ts) slot))

(defun tuner-slot-locked-p (ts slot)
  "Return T when SLOT has a pitched signal locked within TUNER-TOL-CENTS."
  (and (>= (tuner-slot-midi ts slot) 0)
       (<= (abs (tuner-slot-cents ts slot)) (tuner-tol-cents ts))))

(defun tuner-note-name (midi)
  "Return ASCII note name + octave string for MIDI note integer (e.g. 60 -> \"C4\"), or \"--\"."
  (if (and (integerp midi) (<= 0 midi 127))
      (let* ((pc (mod midi 12))
             (oct (- (floor midi 12) 1)))
        (format nil "~a~d" (svref *tuner-note-names* pc) oct))
      "--"))

(defun tuner-compute-readout (hz a4-hz &key (ref-hz 0.0f0) (interval-st 0.0f0))
  "Compute (VALUES nearest-midi cents-error target-hz) for HZ given A4-HZ, optional REF-HZ (>0 for relative mode) and INTERVAL-ST."
  (declare (type single-float hz a4-hz ref-hz interval-st))
  (if (<= hz 15.0f0)
      (values -1 0.0f0 a4-hz)
      (let* ((a4 (max 400.0f0 (min 480.0f0 a4-hz)))
             (raw-midi (the single-float
                            (+ 69.0f0 (* 12.0f0 (the single-float (coerce (log (/ (float hz 1.0d0) (float a4 1.0d0)) 2.0d0) 'single-float))))))
             (nearest (max 0 (min 127 (the fixnum (round raw-midi))))))
        (if (> ref-hz 15.0f0)
            (let* ((ref-midi (the single-float
                                  (+ 69.0f0 (* 12.0f0 (the single-float (coerce (log (/ (float ref-hz 1.0d0) (float a4 1.0d0)) 2.0d0) 'single-float))))))
                   (target-midi (+ ref-midi interval-st))
                   (target-hz (the single-float (coerce (* (float a4 1.0d0) (expt 2.0d0 (/ (- target-midi 69.0d0) 12.0d0))) 'single-float)))
                   (err-c (max -50.0f0 (min 50.0f0 (* 100.0f0 (- raw-midi target-midi))))))
              (values nearest err-c target-hz))
            (let* ((frac-int (- interval-st (float (round interval-st) 1.0f0)))
                   (target-midi (+ (float nearest 1.0f0) frac-int))
                   (target-hz (the single-float (coerce (* (float a4 1.0d0) (expt 2.0d0 (/ (- target-midi 69.0d0) 12.0d0))) 'single-float)))
                   (err-c (max -50.0f0 (min 50.0f0 (* 100.0f0 (- raw-midi target-midi))))))
              (values nearest err-c target-hz))))))

(declaim (inline %tuner-ui->c-slot))
(defun %tuner-ui->c-slot (focus ui-slot)
  "Map UI card slot (0..3) to C engine slot (0..3) so C slot 0 always tracks FOCUS (for scope & audition)."
  (declare (type fixnum focus ui-slot))
  (cond ((= ui-slot focus) 0)
        ((< ui-slot focus) (1+ ui-slot))
        (t ui-slot)))

(defun %push-tuner-tracks-to-engine (sess)
  (let* ((ts (session-tuner sess))
         (e (session-engine sess))
         (f (tuner-focus-slot ts))
         (tv (tuner-tracks ts)))
    (when (and e (eng:engine-tuner-supported-p e))
      (let ((c0 (aref tv f))
            (c1 -1) (c2 -1) (c3 -1)
            (k 1))
        (dotimes (u eng:+tuner-slots+)
          (unless (= u f)
            (case k
              (1 (setf c1 (aref tv u)))
              (2 (setf c2 (aref tv u)))
              (3 (setf c3 (aref tv u))))
            (incf k)))
        (eng:engine-set-tuner-tracks e c0 c1 c2 c3)))))

(defun %push-tuner-ref-to-engine (sess)
  (let* ((ts (session-tuner sess))
         (e (session-engine sess))
         (f (tuner-focus-slot ts))
         (thz (tuner-slot-target-hz ts f))
         (hz (if (and (> thz 20.0f0) (< thz 4000.0f0)) thz (tuner-a4-hz ts))))
    (when (and e (eng:engine-tuner-supported-p e))
      (setf (%tuner-last-ref-hz ts) hz)
      (eng:engine-set-tuner-ref e (tuner-ref-sine-p ts) hz))))

(defun tuner-open (sess &optional (mode nil))
  "Open the Studio Eurorack Tuner, transparently upgrading deftape-engined if running an older SHM v1 daemon."
  (let* ((ts (session-tuner sess))
         (e (session-engine sess)))
    (when (and e (not (eng:engine-tuner-supported-p e)))
      (restart-engine sess)
      (setf e (session-engine sess))
      (set-toast sess "Upgraded deftape-engined for Studio Tuner!"))
    (when mode (setf (tuner-view-mode ts) mode))
    (setf (tuner-open-p ts) t
          (%tuner-last-tick ts) (get-internal-real-time))
    ;; Seed slot 0 with currently selected track if it's not already in the 4-slot strip
    (let* ((sel (max 0 (min (1- eng:+max-tracks+) (session-selected-track sess))))
           (tv (tuner-tracks ts))
           (pos (position sel tv)))
      (if pos
          (setf (tuner-focus-slot ts) pos)
          (setf (aref tv 0) sel
                (tuner-focus-slot ts) 0)))
    (when (and e (eng:engine-tuner-supported-p e))
      (%push-tuner-tracks-to-engine sess)
      (eng:engine-set-tuner-audition e (tuner-audition-p ts))
      (%push-tuner-ref-to-engine sess)
      (eng:engine-set-tuner-enabled e t))
    ts))

(defun tuner-close (sess)
  "Close the Studio Eurorack Tuner and disable C tap, audition, and reference sine (0% idle cost)."
  (let ((ts (%session-tuner-slot sess))
        (e (session-engine sess)))
    (when ts
      (setf (tuner-open-p ts) nil
            (tuner-audition-p ts) nil
            (tuner-ref-sine-p ts) nil))
    (when (and e (eng:engine-tuner-supported-p e))
      (eng:engine-set-tuner-audition e nil)
      (eng:engine-set-tuner-ref e nil 440.0f0)
      (eng:engine-set-tuner-enabled e nil))))

(defun tuner-toggle (sess)
  "Toggle SESS's Studio Eurorack Tuner open/closed."
  (if (session-tuner-open-p sess)
      (tuner-close sess)
      (tuner-open sess)))

(defun tuner-select-slot (sess slot)
  "Focus Multi-Osc tuner SLOT (0..3) for scope, strobe, and audition."
  (let ((ts (session-tuner sess)))
    (when (<= 0 slot (1- eng:+tuner-slots+))
      (setf (tuner-focus-slot ts) slot)
      (%push-tuner-tracks-to-engine sess)
      (%push-tuner-ref-to-engine sess))))

(defun tuner-set-slot-track (sess slot track-idx)
  "Assign physical track TRACK-IDX (0..35) to tuner SLOT (0..3)."
  (let ((ts (session-tuner sess)))
    (when (and (<= 0 slot (1- eng:+tuner-slots+))
               (<= 0 track-idx (1- eng:+max-tracks+)))
      (setf (aref (tuner-tracks ts) slot) track-idx)
      (%push-tuner-tracks-to-engine sess))))

(defun tuner-cycle-slot-track (sess slot &optional (delta 1))
  "Cycle tuner SLOT (0..3) across tracks (0..35)."
  (let* ((ts (session-tuner sess))
         (cur (aref (tuner-tracks ts) slot))
         (nxt (mod (+ cur delta) eng:+max-tracks+)))
    (tuner-set-slot-track sess slot nxt)))

(defun tuner-set-audition (sess on-p)
  "Enable/disable pre-fader audition monitoring for the focused tuner channel."
  (let ((ts (session-tuner sess))
        (e (session-engine sess)))
    (setf (tuner-audition-p ts) (not (null on-p)))
    (when (and e (eng:engine-tuner-supported-p e) (tuner-open-p ts))
      (eng:engine-set-tuner-audition e (tuner-audition-p ts)))))

(defun tuner-set-ref-sine (sess on-p)
  "Enable/disable the clean Studio Tuner reference sine tone."
  (let ((ts (session-tuner sess)))
    (setf (tuner-ref-sine-p ts) (not (null on-p)))
    (%push-tuner-ref-to-engine sess)))

(defun tuner-adjust-a4 (sess delta)
  "Adjust A4 calibration reference between 430 and 450 Hz."
  (let ((ts (session-tuner sess)))
    (setf (tuner-a4-hz ts) (max 430.0f0 (min 450.0f0 (+ (tuner-a4-hz ts) (float delta 1.0f0)))))
    (%push-tuner-ref-to-engine sess)))

(defun tuner-set-ref-mode (sess mode)
  "Set tuner reference mode to :ABS (A4) or :REL (relative to slot 0)."
  (let ((ts (session-tuner sess)))
    (setf (tuner-ref-mode ts) (if (eq mode :rel) :rel :abs))))

(defun tuner-set-interval (sess st)
  "Set interval/detune offset in semitones (e.g. 0, -12, 7, 12, 0.07)."
  (let ((ts (session-tuner sess)))
    (setf (tuner-interval-st ts) (coerce st 'single-float))))

(defun tuner-set-tol (sess cents)
  "Set in-tune lock tolerance in cents (1.0, 2.0, or 5.0)."
  (let ((ts (session-tuner sess)))
    (setf (tuner-tol-cents ts) (coerce cents 'single-float))))

(defun tuner-set-view-mode (sess mode)
  "Switch tuner view mode between :RACK, :MULTI, and :DESK."
  (let ((ts (session-tuner sess)))
    (when (member mode '(:rack :multi :desk))
      (setf (tuner-view-mode ts) mode))))

(defun poll-tuner (sess)
  "Pull lock-free YIN pitch + waveform scope from SHM and advance dual-band strobe phase.
Only runs while TUNER-OPEN-P is true."
  (let ((ts (%session-tuner-slot sess))
        (e (session-engine sess)))
    (unless (and ts (tuner-open-p ts) e (eng:engine-tuner-supported-p e))
      (return-from poll-tuner nil))
    (let* ((now (get-internal-real-time))
           (prev (%tuner-last-tick ts))
           (dt (if (plusp prev)
                   (min 0.05f0 (/ (float (- now prev) 1.0f0)
                                  (float internal-time-units-per-second 1.0f0)))
                   0.016f0))
           (focus (tuner-focus-slot ts))
           (a4 (tuner-a4-hz ts))
           (rel-p (eq (tuner-ref-mode ts) :rel))
           (int-st (tuner-interval-st ts))
           (hz-v (%tuner-slot-hz-vec ts))
           (conf-v (%tuner-slot-conf-vec ts))
           (rms-v (%tuner-slot-rms-vec ts))
           (cents-v (%tuner-slot-cents-vec ts))
           (midi-v (%tuner-slot-midi-vec ts))
           (targ-v (%tuner-slot-target-vec ts))
           (scope (tuner-scope-buf ts)))
      (setf (%tuner-last-tick ts) now)
      ;; 1) Read raw Hz / conf / rms for all 4 slots (mapping focus -> C slot 0)
      (dotimes (u eng:+tuner-slots+)
        (let ((cs (%tuner-ui->c-slot focus u)))
          (setf (aref hz-v u)   (eng:engine-tuner-slot-hz e cs)
                (aref conf-v u) (eng:engine-tuner-slot-conf e cs)
                (aref rms-v u)  (eng:engine-tuner-slot-rms e cs))))
      ;; 2) Compute note / cents / target Hz (slot 0 first so relative mode uses slot 0's live Hz!)
      (let ((ref0 (aref hz-v 0)))
        (dotimes (u eng:+tuner-slots+)
          (multiple-value-bind (m c thz)
              (tuner-compute-readout (aref hz-v u) a4
                                     :ref-hz (if (and rel-p (/= u 0)) ref0 0.0f0)
                                     :interval-st (if (or (not rel-p) (/= u 0)) int-st 0.0f0))
            (setf (aref midi-v u) m
                  (aref cents-v u) c
                  (aref targ-v u) thz))))
      ;; 3) Copy 128 trigger-aligned focus waveform samples from SHM
      (dotimes (k eng:+tuner-scope-len+)
        (setf (aref scope k) (eng:engine-tuner-scope-sample e k)))
      ;; 4) Optional Auto-Follow Loudest: if focus is silent, snap to loudest live channel!
      (when (and (tuner-auto-follow-p ts) (< (aref rms-v focus) 0.004f0))
        (let ((best-tr -1) (best-pk 0.04f0) (tracks (session-tracks sess)))
          (dotimes (i eng:+max-tracks+)
            (let ((pk (track-state-peak (svref tracks i))))
              (when (> pk best-pk)
                (setf best-pk pk best-tr i))))
          (when (>= best-tr 0)
            (let ((pos (position best-tr (tuner-tracks ts))))
              (if pos
                  (unless (= pos focus) (tuner-select-slot sess pos))
                  (tuner-set-slot-track sess focus best-tr))))))
      ;; 5) Keep reference sine locked to focused target note when REF SINE is enabled
      (when (and (tuner-ref-sine-p ts) (>= (aref midi-v focus) 0))
        (let ((thz (aref targ-v focus)))
          (when (> (abs (- thz (%tuner-last-ref-hz ts))) 0.25f0)
            (%push-tuner-ref-to-engine sess))))
      ;; 6) Advance dual-band VFD strobe phase (dead still within +/- 0.20c!)
      (let* ((fc (if (>= (aref midi-v focus) 0) (aref cents-v focus) 0.0f0))
             (eff (if (< (abs fc) 0.20f0) 0.0f0 fc))
             (p1 (+ (tuner-strobe-coarse ts) (* eff dt 0.11f0)))
             (p2 (+ (tuner-strobe-fine ts)   (* eff dt 0.28f0))))
        (setf (tuner-strobe-coarse ts) (- p1 (float (floor p1) 1.0f0))
              (tuner-strobe-fine ts)   (- p2 (float (floor p2) 1.0f0))))
      (setf (%tuner-last-seq ts) (eng:engine-tuner-seq e))
      t)))
