(asdf:defsystem "generix-pkg-deftape"
  :description "DEFTAPE Portastudio 3240 — Tape-first 36-channel multitrack workstation with PS1/PS2 3D tape bay and dynamic PipeWire engine"
  :version "0.3.2"
  :depends-on ("sb-bsd-sockets" "sb-posix" "generix/base")
  :serial t
  :components
  ((:file "lisp/packages")
   (:file "lisp/engine-client")
   (:file "lisp/session")
   (:file "lisp/midi-control")
   (:file "lisp/fonts")
   (:file "lisp/sprites")
   (:file "lisp/deck3d")
   (:file "lisp/window")
   (:static-file "c/deftape_engine.h")
   (:static-file "c/deftape_shm.h")
   (:static-file "c/deftape_engine.c")
   (:static-file "c/deftape_engined.c")
   (:static-file "assets/fonts/Michroma-Regular.ttf")
   (:static-file "assets/fonts/ChakraPetch-Bold.ttf")
   (:static-file "assets/fonts/ChakraPetch-Medium.ttf")
   (:static-file "assets/fonts/DSEG7Classic-Bold.ttf")))
