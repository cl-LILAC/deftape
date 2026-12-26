;;;; Automated SBCL unit & 0 B steady-state allocation tests for DEFTAPE.

(require :asdf)
(asdf:load-asd (merge-pathnames "../deftape.asd" *load-truename*))
(asdf:load-system "deftape/core")

(defpackage #:deftape.tests
  (:use #:cl)
  (:local-nicknames (#:eng #:deftape.engine)
                    (#:s #:deftape.session)))

(in-package #:deftape.tests)

(defun assert-true (cond fmt &rest args)
  (unless cond
    (error "ASSERTION FAILED: ~?" fmt args)))

(defun run-all-tests ()
  (let ((dir (format nil "/tmp/deftape-lisp-test-~d/" (get-universal-time))))
    (unwind-protect
         (progn
           ;; 1. Open offline reel, verify defaults & safe hardware MON=nil
           (let ((reel (s:open-reel :directory dir :pipewire nil :name "unit-test-reel")))
             (unwind-protect
                  (progn
                    (assert-true (not (s:track-state-mon-p (svref (s:session-tracks reel) 0)))
                                 "Hardware track 0 software MON must be off by default")
                    (assert-true (s:track-state-stereo-head-p (svref (s:session-tracks reel) 0))
                                 "Track 0-1 should default to stereo-linked")
                    (assert-true (plusp (s:visible-strip-count reel))
                                 "Active layer must have visible strips")

                    ;; 2. Track controls, stereo-link toggle, new take, memos
                    (s:set-track-gain reel 2 0.50f0)
                    (s:set-track-pan reel 2 -0.4f0)
                    (s:toggle-track-armed reel 4)
                    (s:toggle-stereo-link reel 2)
                    (assert-true (s:track-state-stereo-head-p (svref (s:session-tracks reel) 2))
                                 "Track 2 should now be stereo-linked")
                    (let ((tk2 (s:create-new-take reel)))
                      (assert-true (= (s:take-entry-id tk2) 2) "Take 2 should be id 2")
                      (s:toggle-star-take reel)
                      (assert-true (s:take-entry-starred-p tk2) "Take 2 should be starred"))

                    ;; Jump to hidden channel 21 (ADAT 1)
                    (s:jump-to-channel reel 21)
                    (assert-true (eq (s:session-layer reel) :b3) "Jump to ch 21 should select :b3")
                    (assert-true (s:channel-visible-p reel 21) "Ch 21 should now be visible")

                    ;; 3. Steady-state idle 0 B allocation gate on poll-telemetry & frames-to-vfd-into
                    (s:poll-telemetry reel) ; warm up first tick
                    (let ((b0 (sb-ext:get-bytes-consed)))
                      (dotimes (k 2048)
                        (s:poll-telemetry reel))
                      (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                        (assert-true (zerop delta)
                                     "poll-telemetry allocated ~d bytes across 2048 idle polls (expected 0 B)"
                                     delta)
                        (format t "[PASS] 0 B idle allocation gate (2048 poll-telemetry calls = 0 B)~%")))

                    (let ((buf (make-string 10 :initial-element #\0)))
                      (s:frames-to-vfd-into 480000 48000 buf)
                      (assert-true (string= buf "00:00:10.0") "VFD format mismatch: ~a" buf)
                      (let ((b0 (sb-ext:get-bytes-consed)))
                        (dotimes (k 4096)
                          (s:frames-to-vfd-into 1234567 48000 buf))
                        (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                          (assert-true (zerop delta)
                                       "frames-to-vfd-into allocated ~d bytes (expected 0 B)" delta)
                          (format t "[PASS] 0 B VFD counter formatting (4096 calls = 0 B)~%"))))

                    (s:save-reel reel))
               (s:close-reel reel)))

           ;; 4. Reload reel.lisp from disk and verify exact S-expression roundtrip
           (let ((reloaded (s:open-reel :directory dir :pipewire nil)))
             (unwind-protect
                  (progn
                    (assert-true (string= (s:session-reel-name reloaded) "unit-test-reel")
                                 "Reel name roundtrip failed")
                    (assert-true (= (s:session-active-take-id reloaded) 2)
                                 "Active take roundtrip failed")
                    (assert-true (= (length (s:session-takes reloaded)) 2)
                                 "Take list roundtrip failed")
                    (assert-true (s:take-entry-starred-p (s:active-take reloaded))
                                 "Starred take roundtrip failed")
                    (assert-true (s:track-state-stereo-head-p (svref (s:session-tracks reloaded) 2))
                                 "Stereo-link roundtrip failed")
                    (assert-true (< (abs (- (s:track-state-gain (svref (s:session-tracks reloaded) 2)) 0.50f0)) 0.001f0)
                                 "Track gain roundtrip failed")
                    (format t "[PASS] S-expression reel.lisp save & reload roundtrip~%"))
               (s:close-reel reloaded)))

           ;; 5. Shared service auto-start, attach-if-running, and clean restart proof
           (let* ((sock (format nil "/tmp/deftape-svc-test-~d.sock" (get-universal-time)))
                  (shm  (format nil "/tmp/deftape-svc-test-~d.shm" (get-universal-time)))
                  (c1 (eng:engine-create :pipewire nil :shared t :sock-path sock :shm-path shm))
                  (pid1 (eng:engine-daemon-pid c1)))
             (unwind-protect
                  (progn
                    (assert-true (plusp pid1) "Auto-started service must report a positive PID")
                    ;; Second client attaches to the EXACT same running service!
                    (let ((c2 (eng:engine-create :pipewire nil :shared t :sock-path sock :shm-path shm)))
                      (unwind-protect
                           (assert-true (= (eng:engine-daemon-pid c2) pid1)
                                        "Second client should attach to running PID ~d (got ~d)"
                                        pid1 (eng:engine-daemon-pid c2))
                        ;; Disconnecting c2 does NOT stop shared service
                        (eng:engine-destroy c2)))
                    ;; Restarting bounces to a fresh daemon PID
                    (setf c1 (eng:engine-restart c1))
                    (assert-true (and (plusp (eng:engine-daemon-pid c1))
                                      (/= (eng:engine-daemon-pid c1) pid1))
                                 "engine-restart should spawn a new daemon PID")
                    (format t "[PASS] Shared service auto-start, attach (PID ~d), and restart (PID ~d)~%"
                            pid1 (eng:engine-daemon-pid c1)))
               (eng:engine-destroy c1 :shutdown t)))

           ;; 6. Dynamic C daemon build & cache proof (Tier 2 :arch :any runtime path)
           (let* ((dyn-bin (eng:ensure-built-daemon))
                  (dyn-bin2 (eng:ensure-built-daemon))
                  (eng:*library-path* dyn-bin)
                  (sock (format nil "/tmp/deftape-dyn-test-~d.sock" (get-universal-time)))
                  (shm  (format nil "/tmp/deftape-dyn-test-~d.shm" (get-universal-time)))
                  (c (eng:engine-create :pipewire nil :shared nil :sock-path sock :shm-path shm)))
             (unwind-protect
                  (progn
                    (assert-true (and (probe-file dyn-bin) (string= dyn-bin dyn-bin2))
                                 "Dynamic daemon build must produce a stable cached binary")
                    (assert-true (plusp (eng:engine-daemon-pid c))
                                 "Dynamically built deftape-engined must start and answer PID")
                    (format t "[PASS] Dynamic C daemon cache-build & startup (~a, PID ~d)~%"
                            dyn-bin (eng:engine-daemon-pid c)))
               (eng:engine-destroy c :shutdown t))))
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir)
                                  :validate t :if-does-not-exist :ignore)))
  (format t "[PASS] All DEFTAPE Lisp core tests green!~%"))

(run-all-tests)
