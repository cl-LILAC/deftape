;;;; Out-of-process client for deftape-engined (Unix domain socket + 4 KB mmap telemetry).
;;;; Zero sb-alien / dlopen inside generix-desktop; 0 B steady-state idle telemetry reads.

(in-package #:deftape.engine)

(defconstant +max-tracks+ 36)
(defconstant +sample-rate+ 48000)

(defconstant +src-none+ 0)
(defconstant +src-hw-analog+ 1)
(defconstant +src-hw-adat+ 2)
(defconstant +src-hw-loopback+ 3)
(defconstant +src-pw-app+ 4)

(defconstant +shm-magic+ #x44545031)
(defconstant +shm-size+ 4096)

(defconstant +flag-pw-connected+ 1)
(defconstant +flag-playing+ 2)
(defconstant +flag-recording+ 4)

(defvar *library-path* nil
  "Path to the deftape-engined binary (name retained for launcher compatibility).")

(defstruct engine-client
  (process nil)
  (socket nil)
  (stream nil)
  (sock-path "" :type string)
  (shm-path "" :type string)
  (shm-fd -1 :type fixnum)
  (shm-sap nil)
  (shared-p nil :type boolean)
  (pipewire-p t :type boolean)
  (daemon-pid 0 :type fixnum))

(defun default-daemon-candidates ()
  (let ((cands '()))
    (when *library-path* (push *library-path* cands))
    (let ((env (sb-ext:posix-getenv "DEFTAPE_ENGINED")))
      (when (and env (plusp (length env))) (push env cands)))
    (let ((sys (ignore-errors (asdf:find-system "deftape/core" nil))))
      (when sys
        (push (namestring (merge-pathnames "build/deftape-engined"
                                           (asdf:system-source-directory sys)))
              cands)))
    (when *load-truename*
      (let ((dir (make-pathname :name nil :type nil :defaults *load-truename*)))
        (push (namestring (merge-pathnames "../build/deftape-engined" dir)) cands)))
    (push (namestring (merge-pathnames "build/deftape-engined" (uiop:getcwd))) cands)
    (nreverse cands)))

(defun load-engine-library (&optional path)
  "Locate the deftape-engined binary (verifies it exists and is executable)."
  (when path (setf *library-path* path))
  (let ((found (loop for p in (default-daemon-candidates)
                     when (probe-file p) return (namestring (truename p)))))
    (unless found
      (error "Could not locate deftape-engined (tried ~{~a~^, ~}). Run `make` first."
             (default-daemon-candidates)))
    found))

(defun runtime-dir ()
  (let* ((xdg (sb-ext:posix-getenv "XDG_RUNTIME_DIR"))
         (base (if (and xdg (plusp (length xdg)))
                   (format nil "~a/deftape/" xdg)
                   (format nil "/tmp/deftape-~d/" (sb-posix:getuid)))))
    (ensure-directories-exist base)
    base))

(defun send-cmd (eng fmt &rest args)
  "Send a single command line to deftape-engined and return the response line."
  (when (and eng (engine-client-stream eng))
    (let ((st (engine-client-stream eng)))
      (handler-case
          (progn
            (apply #'format st fmt args)
            (write-char #\Newline st)
            (finish-output st)
            (read-line st nil ""))
        (error () "")))))

(defun split-tabs (line)
  (let ((res '()) (start 0) (len (length line)))
    (loop for pos = (position #\Tab line :start start)
          do (push (subseq line start (or pos len)) res)
             (if pos (setf start (1+ pos)) (return (nreverse res))))))

(defvar *instance-counter* 0)

(defun try-attach-service (sock-path shm-path &key (shared-p t) (pipewire-p t) process)
  "Attempt to attach to an already-listening deftape-engined at SOCK-PATH/SHM-PATH.
Returns an ENGINE-CLIENT on success, or NIL if unreachable."
  (when (and (probe-file sock-path) (probe-file shm-path))
    (let ((sock nil) (stream nil) (fd -1) (sap nil))
      (handler-case
          (progn
            (setf sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
            (sb-bsd-sockets:socket-connect sock sock-path)
            (setf stream (sb-bsd-sockets:socket-make-stream
                          sock :input t :output t :external-format :utf-8 :timeout 5))
            (setf fd (sb-posix:open shm-path sb-posix:o-rdonly))
            (setf sap (sb-posix:mmap nil +shm-size+ sb-posix:prot-read sb-posix:map-shared fd 0))
            (unless (= (sb-sys:sap-ref-32 sap 0) +shm-magic+)
              (error "Invalid shm magic"))
            (let ((cli (make-engine-client :process process :socket sock :stream stream
                                           :sock-path sock-path :shm-path shm-path
                                           :shm-fd fd :shm-sap sap
                                           :shared-p shared-p :pipewire-p pipewire-p)))
              (let ((pong (send-cmd cli "PING")))
                (unless (and (stringp pong) (search "PONG" pong))
                  (error "No PONG from deftape-engined")))
              (let ((pid-resp (send-cmd cli "PID")))
                (when (and (stringp pid-resp) (>= (length pid-resp) 3))
                  (setf (engine-client-daemon-pid cli)
                        (or (parse-integer pid-resp :start 3 :junk-allowed t) 0))))
              cli))
        (error ()
          (when sap (ignore-errors (sb-posix:munmap sap +shm-size+)))
          (when (>= fd 0) (ignore-errors (sb-posix:close fd)))
          (when sock (ignore-errors (sb-bsd-sockets:socket-close sock)))
          nil)))))

(defun ensure-engine-running (sock-path shm-path &key (pipewire t) (shared t))
  "Connect to deftape-engined at SOCK-PATH/SHM-PATH, auto-starting it if not running."
  ;; Fast path: attach immediately if the shared service is already up!
  (when shared
    (let ((existing (try-attach-service sock-path shm-path :shared-p t :pipewire-p pipewire)))
      (when existing
        (return-from ensure-engine-running existing))))
  ;; Otherwise auto-start deftape-engined (detached in shared service mode, parent-bound in private mode)
  (let* ((bin (load-engine-library))
         (pid (sb-posix:getpid))
         (args (append (list "--sock" sock-path "--shm" shm-path)
                       (if shared
                           (list "--daemon")
                           (list "--parent-pid" (princ-to-string pid)))
                       (unless pipewire (list "--offline"))))
         (proc (sb-ext:run-program bin args :wait nil :input nil :output nil :error nil)))
    (loop repeat 200
          for cli = (try-attach-service sock-path shm-path
                                        :shared-p shared
                                        :pipewire-p pipewire
                                        :process (unless shared proc))
          when cli return cli
          do (sleep 0.01)
          finally (progn
                    (when proc (ignore-errors (sb-ext:process-kill proc 15)))
                    (error "deftape-engined failed to start at ~a" sock-path)))))

(defun engine-create (&key (pipewire t) (shared pipewire) sock-path shm-path)
  "Attach to or auto-start deftape-engined.
When SHARED is true (default for live PipeWire), uses the shared per-user service
socket ($XDG_RUNTIME_DIR/deftape/engined.sock) so UI reloads keep audio alive."
  (let* ((rdir (runtime-dir))
         (id (incf *instance-counter*))
         (pid (sb-posix:getpid))
         (sp (or sock-path
                 (if shared
                     (format nil "~aengined.sock" rdir)
                     (format nil "~aengine-~d-~d.sock" rdir pid id))))
         (mp (or shm-path
                 (if shared
                     (format nil "~aengined.shm" rdir)
                     (format nil "~aengine-~d-~d.shm" rdir pid id)))))
    (ensure-engine-running sp mp :pipewire pipewire :shared shared)))

(defun engine-daemon-pid (eng)
  "Return the OS PID of the connected deftape-engined process."
  (if eng (engine-client-daemon-pid eng) 0))

(defun engine-destroy (eng &key shutdown)
  "Disconnect from deftape-engined.
For private (non-shared) engines or when :SHUTDOWN T is passed, stops the daemon cleanly."
  (when eng
    (let ((stop-p (or shutdown (not (engine-client-shared-p eng)))))
      (when stop-p
        (ignore-errors (send-cmd eng "SHUTDOWN")))
      (when (engine-client-shm-sap eng)
        (ignore-errors (sb-posix:munmap (engine-client-shm-sap eng) +shm-size+))
        (setf (engine-client-shm-sap eng) nil))
      (when (>= (engine-client-shm-fd eng) 0)
        (ignore-errors (sb-posix:close (engine-client-shm-fd eng)))
        (setf (engine-client-shm-fd eng) -1))
      (when (engine-client-socket eng)
        (ignore-errors (sb-bsd-sockets:socket-close (engine-client-socket eng)))
        (setf (engine-client-socket eng) nil
              (engine-client-stream eng) nil))
      (when (engine-client-process eng)
        (ignore-errors (sb-ext:process-wait (engine-client-process eng)))
        (setf (engine-client-process eng) nil))
      (when stop-p
        (sleep 0.05)
        (ignore-errors (delete-file (engine-client-sock-path eng)))
        (ignore-errors (delete-file (engine-client-shm-path eng)))))))

(defun engine-restart (eng)
  "Explicitly shut down and restart deftape-engined, returning a fresh connected client."
  (let ((pw (if eng (engine-client-pipewire-p eng) t))
        (sh (if eng (engine-client-shared-p eng) t))
        (sp (and eng (engine-client-sock-path eng)))
        (mp (and eng (engine-client-shm-path eng))))
    (when eng
      (engine-destroy eng :shutdown t))
    (engine-create :pipewire pw :shared sh :sock-path sp :shm-path mp)))

;;; ---------------------------------------------------------------------------
;;; Lock-Free Zero-Alloc Telemetry Reads (direct mmap SAP loads)
;;; ---------------------------------------------------------------------------

(declaim (inline %shm-flags))
(defun %shm-flags (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-32 sap 12) 0)))

(defun engine-pipewire-connected-p (eng)
  (not (zerop (logand (%shm-flags eng) +flag-pw-connected+))))

(defun engine-playing-p (eng)
  (not (zerop (logand (%shm-flags eng) +flag-playing+))))

(defun engine-recording-p (eng)
  (not (zerop (logand (%shm-flags eng) +flag-recording+))))

(defun engine-sample-rate (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-32 sap 8) +sample-rate+)))

(defun engine-catalog-gen (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-32 sap 16) 0)))

(defun engine-position-frames (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-64 sap 24) 0)))

(defun engine-take-length-frames (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-64 sap 32) 0)))

(defun engine-xruns (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-64 sap 40) 0)))

(defun engine-process-callbacks (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-64 sap 48) 0)))

(defun engine-disk-write-mbps (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-double sap 56) 0.0d0)))

(defun engine-master-peak-l (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-single sap 64) 0.0f0)))

(defun engine-master-peak-r (eng)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if sap (sb-sys:sap-ref-single sap 68) 0.0f0)))

(defun engine-track-peak (eng track)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if (and sap (<= 0 track (1- +max-tracks+)))
        (sb-sys:sap-ref-single sap (+ 72 (* track 4)))
        0.0f0)))

(defun engine-track-rms (eng track)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (if (and sap (<= 0 track (1- +max-tracks+)))
        (sb-sys:sap-ref-single sap (+ 216 (* track 4)))
        0.0f0)))

(defun engine-track-clipped-p (eng track)
  (let ((sap (and eng (engine-client-shm-sap eng))))
    (and sap (<= 0 track (1- +max-tracks+))
         (not (zerop (sb-sys:sap-ref-8 sap (+ 360 track)))))))

;;; ---------------------------------------------------------------------------
;;; Control Commands (Unix Domain Socket)
;;; ---------------------------------------------------------------------------

(defun engine-wait-ready (eng &optional (timeout-ms 3000))
  (let ((resp (send-cmd eng "WAIT_READY ~d" timeout-ms)))
    (and (>= (length resp) 4) (char= (char resp 3) #\1))))

(defun engine-request-rescan (eng)
  (send-cmd eng "RESCAN")
  nil)

(defun engine-set-take-dir (eng dir)
  (send-cmd eng "SET_TAKE_DIR ~a" (namestring dir))
  0)

(defun engine-play (eng) (send-cmd eng "PLAY") 0)
(defun engine-stop (eng) (send-cmd eng "STOP") 0)
(defun engine-record-start (eng) (send-cmd eng "REC_START") 0)
(defun engine-record-stop (eng) (send-cmd eng "REC_STOP") 0)
(defun engine-seek (eng frame) (send-cmd eng "SEEK ~d" (max 0 frame)) 0)

(defun engine-set-track-gain (eng track gain)
  (send-cmd eng "GAIN ~d ~,4f" track (coerce gain 'single-float)))
(defun engine-set-track-trim (eng track trim)
  (send-cmd eng "TRIM ~d ~,4f" track (coerce trim 'single-float)))
(defun engine-set-track-pan (eng track pan)
  (send-cmd eng "PAN ~d ~,4f" track (coerce pan 'single-float)))
(defun engine-set-track-armed (eng track armed-p)
  (send-cmd eng "ARM ~d ~d" track (if armed-p 1 0)))
(defun engine-set-track-monitor (eng track mon-p)
  (send-cmd eng "MON ~d ~d" track (if mon-p 1 0)))
(defun engine-set-track-mute (eng track mute-p)
  (send-cmd eng "MUTE ~d ~d" track (if mute-p 1 0)))
(defun engine-set-track-solo (eng track solo-p)
  (send-cmd eng "SOLO ~d ~d" track (if solo-p 1 0)))
(defun engine-set-track-stereo-head (eng track stereo-p)
  (send-cmd eng "STEREO ~d ~d" track (if stereo-p 1 0)))

(defun engine-set-master-gain (eng gain)
  (send-cmd eng "MASTER_GAIN ~,4f" (coerce gain 'single-float)))
(defun engine-set-master-dim (eng dim-p)
  (send-cmd eng "MASTER_DIM ~d" (if dim-p 1 0)))
(defun engine-set-master-mono (eng mono-p)
  (send-cmd eng "MASTER_MONO ~d" (if mono-p 1 0)))

(defun engine-clear-track-clip (eng track) (send-cmd eng "CLEAR_CLIP ~d" track))
(defun engine-clear-all-clips (eng) (send-cmd eng "CLEAR_ALL_CLIPS"))
(defun engine-patch-track-port (eng track node-id port-id)
  (send-cmd eng "PATCH ~d ~d ~d" track node-id port-id) 0)
(defun engine-unpatch-track (eng track)
  (send-cmd eng "UNPATCH ~d" track) 0)
(defun engine-auto-patch-rig (eng)
  (send-cmd eng "RESCAN") 0)
(defun engine-set-output-sink (eng sink-node-id)
  (send-cmd eng "SET_SINK ~d" sink-node-id) 0)
(defun engine-test-flush-disk (eng)
  (send-cmd eng "FLUSH_DISK") nil)

(defun strip-ok-prefix (line)
  (if (and (>= (length line) 3) (string= line "OK " :end1 3))
      (subseq line 3)
      line))

(defun engine-status-text (eng)
  (strip-ok-prefix (or (send-cmd eng "STATUS") "Offline")))

(defun engine-active-sink-label (eng)
  (strip-ok-prefix (or (send-cmd eng "SINK_LABEL") "None")))

(defun engine-pw-source-count (eng)
  (length (engine-list-pw-sources eng)))

(defun engine-pw-sink-count (eng)
  (length (engine-list-pw-sinks eng)))

(defun engine-list-pw-sources (eng)
  (let* ((hdr (send-cmd eng "SOURCES"))
         (st (and eng (engine-client-stream eng)))
         (n (if (and hdr (>= (length hdr) 3) (string= hdr "OK " :end1 3))
                (or (parse-integer hdr :start 3 :junk-allowed t) 0)
                0))
         (out '()))
    (when (and st (plusp n))
      (dotimes (i n)
        (let* ((ln (read-line st nil ""))
               (parts (split-tabs ln)))
          (when (>= (length parts) 5)
            (push (list :node-id (or (parse-integer (first parts) :junk-allowed t) 0)
                        :port-id (or (parse-integer (second parts) :junk-allowed t) 0)
                        :kind (or (parse-integer (third parts) :junk-allowed t) 0)
                        :label (fourth parts)
                        :port-name (fifth parts))
                  out)))))
    (nreverse out)))

(defun engine-list-pw-sinks (eng)
  (let* ((hdr (send-cmd eng "SINKS"))
         (st (and eng (engine-client-stream eng)))
         (n (if (and hdr (>= (length hdr) 3) (string= hdr "OK " :end1 3))
                (or (parse-integer hdr :start 3 :junk-allowed t) 0)
                0))
         (out '()))
    (when (and st (plusp n))
      (dotimes (i n)
        (let* ((ln (read-line st nil ""))
               (parts (split-tabs ln)))
          (when (>= (length parts) 2)
            (push (list :node-id (or (parse-integer (first parts) :junk-allowed t) 0)
                        :label (second parts))
                  out)))))
    (nreverse out)))

(defun engine-all-track-sources (eng)
  "Fetch all 36 track (kind . label) pairs in a single Unix socket roundtrip."
  (let* ((hdr (send-cmd eng "TRACK_SOURCES"))
         (st (and eng (engine-client-stream eng)))
         (n (if (and hdr (>= (length hdr) 3) (string= hdr "OK " :end1 3))
                (or (parse-integer hdr :start 3 :junk-allowed t) 0)
                0))
         (vec (make-array +max-tracks+ :initial-element (cons 0 "Unpatched"))))
    (when (and st (plusp n))
      (dotimes (i (min n +max-tracks+))
        (let* ((ln (read-line st nil ""))
               (parts (split-tabs ln)))
          (when (>= (length parts) 2)
            (setf (svref vec i)
                  (cons (or (parse-integer (first parts) :junk-allowed t) 0)
                        (second parts)))))))
    vec))

(defun engine-track-source-label (eng track)
  (cdr (svref (engine-all-track-sources eng) track)))

(defun engine-track-source-kind (eng track)
  (car (svref (engine-all-track-sources eng) track)))
