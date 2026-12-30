(asdf:defsystem "deftape"
  :description "DEFTAPE — Tape-first Common Lisp multitrack Portastudio workstation for Generix"
  :version "0.3.4"
  :depends-on ("deftape/core"))

(asdf:defsystem "deftape/core"
  :description "Out-of-process PipeWire audio engine client (socket + mmap) and S-expression reel session model"
  :depends-on ("sb-bsd-sockets" "sb-posix")
  :serial t
  :components
  ((:file "lisp/packages")
   (:file "lisp/engine-client")
   (:file "lisp/session")
   (:file "lisp/midi-control")))

(asdf:defsystem "deftape/generix"
  :description "Portastudio 3240 desktop workstation UI for Generix"
  :depends-on ("deftape/core" "generix/base")
  :serial t
  :components
  ((:file "lisp/fonts")
   (:file "lisp/sprites")
   (:file "lisp/deck3d")
   (:file "lisp/window")))
