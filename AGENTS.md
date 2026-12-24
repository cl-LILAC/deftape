# Agent Instructions (`cl-LILAC/deftape`)

DEFTAPE is a Common Lisp (SBCL) + C11 (`libpipewire-0.3`) multitrack Portastudio workstation for Generix with zero external Quicklisp/Qlot dependencies.

## Engineering Rules

1. **Work in a dedicated git worktree** based off `main` (e.g. `../deftape-wt-<slug>`). Never edit directly on `main`.
2. **Real-time audio boundary:** Keep all PipeWire callbacks, mixing, and metering strictly in `c/deftape_engine.c` with zero allocations, zero locks, and zero filesystem I/O in the RT callback. Disk recording and playback streaming run in a dedicated background thread via lock-free SPSC ring buffers.
3. **Zero external Lisp dependencies:** Pure SBCL (`sb-alien`, `sb-posix`, `sb-bsd-sockets`, `asdf`) plus Generix's UI/canvas/theme packages for the desktop client.
4. **0 B steady-state idle UI allocation:** Cache formatted strings/readouts in the Generix UI when values do not change; never allocate per paint in steady-state idle.
5. **Default monitoring safety:** Keep software `MON` off by default for AudioFuse 16Rig hardware inputs to avoid double-monitoring against hardware direct monitor mixers.
