;;;; Automated SBCL unit & 0 B steady-state allocation tests for DEFTAPE.

(require :asdf)
(asdf:load-asd (merge-pathnames "../deftape.asd" *load-truename*))
(asdf:load-system "deftape/core")

(defpackage #:deftape.tests
  (:use #:cl)
  (:local-nicknames (#:eng #:deftape.engine)
                    (#:s #:deftape.session)
                    (#:mc #:deftape.midi)))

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

                    ;; 2. Track controls, Aux sends (Octatrack A/B & C/D), stereo-link toggle, new take, memos
                    (assert-true (= (s:session-aux1-out-pair reel) 2)
                                 "Aux 1 (OCTA A/B) should default to AUX2 (AF16Rig Outs 3-4)")
                    (assert-true (= (s:session-aux2-out-pair reel) 4)
                                 "Aux 2 (OCTA C/D) should default to AUX4 (AF16Rig Outs 5-6)")
                    (assert-true (and (s:session-aux1-pre-p reel) (s:session-aux2-pre-p reel))
                                 "Aux 1 & 2 should default to Pre-fader")
                    (assert-true (string= (s:session-aux1-route-text reel) "A/B 3-4 PRE")
                                 "Aux 1 route text mismatch: ~a" (s:session-aux1-route-text reel))
                    (assert-true (string= (s:session-aux2-route-text reel) "C/D 5-6 PRE")
                                 "Aux 2 route text mismatch: ~a" (s:session-aux2-route-text reel))

                    (s:set-track-gain reel 2 0.50f0)
                    (s:set-track-pan reel 2 -0.4f0)
                    (s:set-track-aux-send reel 2 0 0.80f0)
                    (s:set-track-aux-send reel 2 1 0.35f0)
                    (s:set-track-aux-send reel 2 2 0.65f0) ; Bus 2 = REVERB
                    (assert-true (= (s:aux-bus-out-pair (s:session-aux-bus reel 2)) 6)
                                 "Bus 2 (REVERB) should default to AUX6 (AF16Rig Outs 7-8)")
                    (assert-true (= (s:aux-bus-out-pair (s:session-aux-bus reel 3)) -1)
                                 "Bus 3 (AUX 4) should default to OFF (-1)")
                    (s:rename-aux-bus reel 2 "BIGSKY")
                    (s:toggle-aux-mono reel 3)
                    (s:set-aux-out-pair reel 3 8) ; Mono Out 9
                    (s:set-aux-return-track reel 2 6) ; Analog 07-08 = Reverb return guard
                    (assert-true (s:track-return-guard-p reel 6 2)
                                 "Track 6 should be feedback-guarded on Bus 2")
                    (assert-true (s:track-return-guard-p reel 7 2)
                                 "Stereo mate track 7 should also be feedback-guarded on Bus 2")
                    (s:set-track-aux-send reel 6 2 0.90f0) ; blocked by guard!
                    (assert-true (< (s:track-aux-send (svref (s:session-tracks reel) 6) 2) 0.001f0)
                                 "Return guard must block self-send onto Bus 2")
                    (s:toggle-aux-pre reel 1)
                    (s:cycle-aux-out-pair reel 0) ; AUX2 (Out3-4) -> AUX4 (Out5-6)
                    (assert-true (= (s:session-aux1-out-pair reel) 4) "Aux 1 cycle should advance to AUX4")
                    (assert-true (not (s:session-aux2-pre-p reel)) "Aux 2 toggle should switch to POST")
                    (s:toggle-track-armed reel 4)
                    (s:toggle-stereo-link reel 2)
                    (assert-true (s:track-state-stereo-head-p (svref (s:session-tracks reel) 2))
                                 "Track 2 should now be stereo-linked")
                    (assert-true (< (abs (- (s:track-state-aux1-send (svref (s:session-tracks reel) 3)) 0.80f0)) 0.001f0)
                                 "Stereo-linked mate should mirror aux1-send")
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
                    (assert-true (< (abs (- (s:track-state-aux1-send (svref (s:session-tracks reloaded) 2)) 0.80f0)) 0.001f0)
                                 "Track aux1-send roundtrip failed")
                    (assert-true (< (abs (- (s:track-state-aux2-send (svref (s:session-tracks reloaded) 2)) 0.35f0)) 0.001f0)
                                 "Track aux2-send roundtrip failed")
                    (assert-true (= (s:session-aux1-out-pair reloaded) 4)
                                 "Aux 1 out-pair roundtrip failed")
                    (assert-true (not (s:session-aux2-pre-p reloaded))
                                 "Aux 2 pre-fader roundtrip failed")
                    (assert-true (string= (s:aux-bus-name (s:session-aux-bus reloaded 2)) "BIGSKY")
                                 "Renamed Bus 2 roundtrip failed")
                    (assert-true (< (abs (- (s:track-aux-send (svref (s:session-tracks reloaded) 2) 2) 0.65f0)) 0.001f0)
                                 "Track Bus 2 send roundtrip failed")
                    (assert-true (and (s:aux-bus-mono-p (s:session-aux-bus reloaded 3))
                                      (= (s:aux-bus-out-pair (s:session-aux-bus reloaded 3)) 8))
                                 "Bus 3 mono out roundtrip failed")
                    (assert-true (= (s:aux-bus-return-track (s:session-aux-bus reloaded 2)) 6)
                                 "Bus 2 return-track guard roundtrip failed")
                    (format t "[PASS] S-expression reel.lisp save & reload roundtrip (incl. 8 Aux buses + guards)~%"))
               (s:close-reel reloaded)))

           ;; 4b. Roto-Control SysEx v1.6 + Generic MIDI CC + 0 B idle gate
           (let* ((reel (s:make-headless-reel "roto-test"))
                  (tx-log '())
                  (ctrl (mc:open-midi-controller
                         :auto-discover nil
                         :tx-hook (lambda (bytes) (push bytes tx-log)))))
             (labels ((u8 (&rest xs)
                        (make-array (length xs) :element-type '(unsigned-byte 8) :initial-contents xs))
                      (tx-has-sysex-p (grp cmd)
                        (some (lambda (pkt)
                                (and (>= (length pkt) 8)
                                     (= (aref pkt 0) #xF0)
                                     (= (aref pkt 1) #x00)
                                     (= (aref pkt 2) #x22)
                                     (= (aref pkt 3) #x03)
                                     (= (aref pkt 4) #x02)
                                     (= (aref pkt 5) grp)
                                     (= (aref pkt 6) cmd)))
                              tx-log))
                      (tx-has-ascii-p (needle)
                        (some (lambda (pkt)
                                (let ((s (coerce (loop for b across pkt
                                                       collect (if (<= 32 b 126) (code-char b) #\Space))
                                                 'string)))
                                  (search needle s)))
                              tx-log)))
               ;; DAW_STARTED emitted immediately on open
               (assert-true (tx-has-sysex-p #x0A #x01) "Expected DAW_STARTED (0A 01) on open")
               (setf tx-log '())

               ;; Feed PING_DAW -> expect REQUEST_ROTO_FW_VERSION (0A 0D), then feed fw 4.0.0 -> expect Cubase DAW_PING_RESP (0A 03 05)
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x02 #xF7))
               (assert-true (tx-has-sysex-p #x0A #x0D) "Expected REQUEST_ROTO_FW_VERSION (0A 0D) after PING_DAW")
               (setf tx-log '())
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x0E 4 0 0 102 52 97 97 57 53 57 #xF7))
               (assert-true (some (lambda (pkt)
                                    (and (>= (length pkt) 9)
                                         (= (aref pkt 5) #x0A)
                                         (= (aref pkt 6) #x03)
                                         (= (aref pkt 7) #x05)))
                                  tx-log)
                            "Expected Cubase DAW_PING_RESP (0A 03 05) for fw 4.0.0")
               (setf tx-log '())

               ;; Feed ROTO_DAW_CONNECTED -> expect VU points, 0dB detent, NUM_SENDS, OCTA A/B + C/D names, 0A 11 + 0A 13 RGB, END (EXACTLY ONCE!)
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x0C #xF7))
               (assert-true (mc:midi-controller-roto-connected-p ctrl) "Roto must report connected")
               (assert-true (tx-has-sysex-p #x0C #x0B) "Expected SET_MIX_VU_METER_POINTS (0C 0B)")
               (assert-true (tx-has-sysex-p #x0C #x0D) "Expected SET_MIX_VOL_0DB_POS (0C 0D) in Cubase 4.0+ mode")
               (assert-true (tx-has-sysex-p #x0C #x03) "Expected NUM_SENDS (0C 03)")
               (assert-true (tx-has-sysex-p #x0C #x08) "Expected SEND_TRACK_NAMES (0C 08)")
               (assert-true (tx-has-ascii-p "OCTA A/B") "Send names must include OCTA A/B")
               (assert-true (tx-has-ascii-p "OCTA C/D") "Send names must include OCTA C/D")
               (assert-true (tx-has-ascii-p "REVERB") "Send names must include REVERB")
               (assert-true (tx-has-sysex-p #x0A #x11) "Expected SET_TRACK_DETAILS (0A 11) in Cubase 4.0+ mode")
               (assert-true (tx-has-sysex-p #x0A #x13) "Expected 24-bit SET_TRACK_COLOUR (0A 13) in Cubase 4.0+ mode")
               (assert-true (tx-has-sysex-p #x0A #x08) "Expected TRACK_DETAILS_END (0A 08)")
               (assert-true (= 1 (count-if (lambda (pkt)
                                             (and (>= (length pkt) 8)
                                                  (= (aref pkt 5) #x0A)
                                                  (= (aref pkt 6) #x08)))
                                           tx-log))
                            "ROTO_DAW_CONNECTED must emit TRACK_DETAILS_END exactly once (no duplicate bursts)")
               (assert-true (tx-has-sysex-p #x0A #x0B) "Expected TRANSPORT_STATUS (0A 0B)")

               ;; Verify legacy fw 3.3.0 falls back cleanly to Ableton DAW_PING_RESP (0A 03 01) + GT=0 TRACK_DETAILS (0A 07)
               (let* ((leg-log '())
                      (leg-ctrl (mc:open-midi-controller :auto-discover nil
                                                         :tx-hook (lambda (bytes) (push bytes leg-log)))))
                 (setf leg-log '())
                 (mc:feed-midi-bytes leg-ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x02 #xF7))
                 (mc:feed-midi-bytes leg-ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x0E 3 3 0 48 48 48 48 48 48 48 #xF7))
                 (assert-true (some (lambda (pkt)
                                      (and (>= (length pkt) 9)
                                           (= (aref pkt 5) #x0A)
                                           (= (aref pkt 6) #x03)
                                           (= (aref pkt 7) #x01)))
                                    leg-log)
                              "Legacy fw 3.3.0 must fall back to Ableton DAW_PING_RESP (0A 03 01)")
                 (setf leg-log '())
                 (mc:feed-midi-bytes leg-ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x0C #xF7))
                 (assert-true (every (lambda (pkt)
                                       (or (< (length pkt) 25)
                                           (/= (aref pkt 5) #x0A)
                                           (/= (aref pkt 6) #x07)
                                           (zerop (aref pkt 23))))
                                     leg-log)
                              "Legacy Ableton TRACK_DETAILS must send grouped=0 (GT=0)"))

               ;; MIX_REFRESH (0C 09) emits a clean single refresh
               (setf tx-log '())
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0C #x09 #xF7))
               (assert-true (= 1 (count-if (lambda (pkt)
                                             (and (>= (length pkt) 8)
                                                  (= (aref pkt 5) #x0A)
                                                  (= (aref pkt 6) #x08)))
                                           tx-log))
                            "MIX_REFRESH must emit TRACK_DETAILS_END exactly once")

               ;; PLUGIN mode (0B 01) should cleanly report ROTO: PLUGIN (MIX) and recover on 0C 01
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0B #x01 0 #xF7))
               (assert-true (string= (s:session-roto-status-text reel) "ROTO: PLUGIN (MIX)")
                            "PLUGIN mode should report ROTO: PLUGIN (MIX)")
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0C #x01 0 0 0 0 #xF7))
               (assert-true (string= (s:session-roto-status-text reel) "ROTO: MIX")
                            "Returning to MIX mode should restore ROTO: MIX")

               ;; Switch layer to :b1 so slot 0 = track 0
               (setf (s:session-layer reel) :b1)
               (s:refresh-cached-counts reel)
               (mc:sync-midi-controller ctrl reel :force t)
               (setf tx-log '())

               ;; 14-bit motorized knob in LEVEL mode (CC 12 MSB=64, CC 44 LSB=0 -> 8192/16383 = ~0.50)
               (mc:feed-midi-bytes ctrl reel (u8 #xBF 12 64 #xBF 44 0))
               (assert-true (< (abs (- (s:track-state-gain (svref (s:session-tracks reel) 0)) 0.50f0)) 0.01f0)
                            "14-bit Roto LEVEL knob should set track 0 gain ~0.50")
               (assert-true (tx-has-sysex-p #x0A #x18) "Expected SHOW_CONTROL_VALUE OLED update")

               ;; Switch Roto to SEND 2 (REVERB) + ARM: 0C 01 00(audio) 02(send) 02(arm) 02(send2)
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0C #x01 0 2 2 2 #xF7))
               (assert-true (string= (s:session-roto-status-text reel) "ROTO: REVERB [ARM]")
                            "Expected ROTO: REVERB [ARM] status label, got ~a" (s:session-roto-status-text reel))
               (mc:feed-midi-bytes ctrl reel (u8 #xBF 12 96 #xBF 44 0))
               (assert-true (> (s:track-aux-send (svref (s:session-tracks reel) 0) 2) 0.70f0)
                            "Roto SEND 2 knob should drive track 0 REVERB send")

               ;; Switch Roto to SEND 0 (OCTA A/B) + ARM: 0C 01 00(audio) 02(send) 02(arm) 00(send0)
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0C #x01 0 2 2 0 #xF7))
               (assert-true (string= (s:session-roto-status-text reel) "ROTO: OCTA A/B [ARM]")
                            "Expected ROTO: OCTA A/B [ARM] status label, got ~a" (s:session-roto-status-text reel))
               ;; Turn knob 1 (slot 0) to max (127, 127) -> aux1-send = 1.0
               (mc:feed-midi-bytes ctrl reel (u8 #xBF 12 127 #xBF 44 127))
               (assert-true (> (s:track-state-aux1-send (svref (s:session-tracks reel) 0)) 0.99f0)
                            "Roto SEND 0 knob should drive track 0 OCTA A/B send")
               ;; Press + release RGB button 0 in ARM mode -> toggles arm, re-asserts LED, and sync uses in-place 0A 11 (NOT bank teardown 0A 08!)
               (setf tx-log '())
               (let ((was-armed (s:track-state-armed-p (svref (s:session-tracks reel) 0))))
                 (mc:feed-midi-bytes ctrl reel (u8 #xBF 20 127 #xBF 20 0))
                 (assert-true (not (eq was-armed (s:track-state-armed-p (svref (s:session-tracks reel) 0))))
                              "Roto ARM switch should toggle track 0 armed state")
                 (assert-true (>= (length tx-log) 2)
                              "Roto button release must re-assert LED state")
                 (mc:sync-midi-controller ctrl reel)
                 (assert-true (tx-has-sysex-p #x0A #x11)
                              "Arm color change must use in-place SET_TRACK_DETAILS (0A 11)")
                 (assert-true (not (tx-has-sysex-p #x0A #x08))
                              "Arm color change must NOT trigger full bank teardown TRACK_DETAILS_END (0A 08)"))

               ;; Switch Roto to MON (SM=3): toggles track software monitor
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0C #x01 0 0 3 0 #xF7))
               (assert-true (string= (s:session-roto-status-text reel) "ROTO: MIX [MON]")
                            "Expected ROTO: MIX [MON], got ~a" (s:session-roto-status-text reel))
               (let ((was-mon (s:track-state-mon-p (svref (s:session-tracks reel) 0))))
                 (mc:feed-midi-bytes ctrl reel (u8 #xBF 20 127 #xBF 20 0))
                 (assert-true (not (eq was-mon (s:track-state-mon-p (svref (s:session-tracks reel) 0))))
                              "Roto MON switch (SM=3) should toggle track 0 monitor state"))
               ;; Return to SEND 0 + ARM for touch-suppression test below
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0C #x01 0 2 2 0 #xF7))

               ;; Capacitive touch echo suppression: hold knob 0 (CC 52 = 127), change gain in GUI, sync must NOT fight hand
               (mc:feed-midi-bytes ctrl reel (u8 #xBF 52 127))
               (setf tx-log '())
               (s:set-track-aux-send reel 0 0 0.25f0)
               (mc:sync-midi-controller ctrl reel)
               (assert-true (not (some (lambda (pkt) (and (= (length pkt) 6) (= (aref pkt 0) #xBF) (= (aref pkt 1) 12)))
                                       tx-log))
                            "Touched Roto knob must suppress motorized echo back to hardware")
               ;; Release touch -> sync now updates motor
               (mc:feed-midi-bytes ctrl reel (u8 #xBF 52 0))
               (setf (aref (deftape.midi::%mc-rx-suppress-until ctrl) 0) 0)
               (mc:sync-midi-controller ctrl reel)
               (assert-true (some (lambda (pkt) (and (= (length pkt) 6) (= (aref pkt 0) #xBF) (= (aref pkt 1) 12)))
                                  tx-log)
                            "Released Roto knob should resume motorized feedback")

               ;; Bank paging RIGHT (0A 15) -> moves to :b2 (tracks 8..15)
               (mc:feed-midi-bytes ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x15 #xF7))
               (assert-true (and (= (mc:midi-controller-bank-first-track ctrl) 8)
                                 (eq (s:session-layer reel) :b2))
                            "Roto PAGE_RIGHT should advance to bank :b2 (first track 8)")

               ;; Generic Layer-1 CC on Channel 1 (CC 24 = aux1 slot 0, CC 32 = aux2 slot 0 -> track 8)
               (mc:feed-midi-bytes ctrl reel (u8 #xB0 24 127 #xB0 32 64))
               (assert-true (> (s:track-state-aux1-send (svref (s:session-tracks reel) 8)) 0.99f0)
                            "Generic CC 24 should set slot 0 (track 8) aux1-send")
               (assert-true (< (abs (- (s:track-state-aux2-send (svref (s:session-tracks reel) 8)) 0.50f0)) 0.02f0)
                            "Generic CC 32 should set slot 0 (track 8) aux2-send")

               ;; 0 B steady-state idle gate on poll-midi-controller (connected Roto, no changes!)
               (setf (deftape.midi::%mc-tx-hook ctrl) nil) ; remove test closure
               (mc:poll-midi-controller ctrl reel)         ; warm up
               (let ((b0 (sb-ext:get-bytes-consed)))
                 (dotimes (k 2048)
                   (mc:poll-midi-controller ctrl reel))
                 (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                   (assert-true (zerop delta)
                                "poll-midi-controller allocated ~d bytes across 2048 idle polls (expected 0 B)"
                                delta)
                   (format t "[PASS] Roto-Control SysEx v1.6 + Generic MIDI + 0 B idle gate (2048 polls = 0 B)~%")))

               ;; 4c. Resilience tests: O_CLOEXEC, CC deferral while SysEx drains, dead-fd EBADF recovery, ROTO: BUSY
               (multiple-value-bind (nfd nerr) (deftape.midi::%open-rawmidi-fd "/dev/null")
                 (assert-true (and (>= nfd 0) (zerop nerr)) "Expected /dev/null open to succeed")
                 (unwind-protect
                      (progn
                        (assert-true (= 1 (logand 1 (sb-posix:fcntl nfd sb-posix:f-getfd)))
                                     "RawMIDI fd MUST have FD_CLOEXEC set so child processes never inherit it")
                        ;; Attach to controller and verify SysEx queues without dropping + defers knob CCs
                        (let ((hw-ctrl (mc:make-midi-controller :fd nfd :is-roto-p t :auto-reconnect-p nil)))
                          (mc:feed-midi-bytes hw-ctrl reel (u8 #xF0 #x00 #x22 #x03 #x02 #x0A #x0C #xF7))
                          (assert-true (mc:midi-controller-tx-pending-p hw-ctrl)
                                       "Live fd ROTO_DAW_CONNECTED must pace SysEx through TX queue")
                          (assert-true (= -1 (aref (deftape.midi::%mc-shadow-knobs hw-ctrl) 0))
                                       "Knob CCs must be deferred while SysEx setup burst is still queued")
                          ;; Simulate dead fd (EBADF) by closing fd underneath and polling
                          (sb-posix:close nfd)
                          (setf nfd -1)
                          (let ((changed (mc:poll-midi-controller hw-ctrl reel)))
                            (assert-true changed "Dead fd detection must report UI change")
                            (assert-true (not (mc:midi-controller-connected-p hw-ctrl))
                                         "Dead fd must be closed & disconnected cleanly")
                            (assert-true (not (mc:midi-controller-roto-connected-p hw-ctrl))
                                         "Dead fd must clear roto-connected-p"))
                          ;; EBUSY status label check
                          (setf (deftape.midi::%mc-last-open-errno hw-ctrl) sb-posix:ebusy)
                          (assert-true (string= (mc:midi-controller-mode-label hw-ctrl reel) "ROTO: BUSY")
                                       "EBUSY must surface as ROTO: BUSY")
                          (format t "[PASS] O_CLOEXEC, TX CC-deferral, dead-fd disconnect & ROTO: BUSY resilience~%")))
                   (when (>= nfd 0) (ignore-errors (sb-posix:close nfd)))))))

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
