# Agent Instructions (`cl-LILAC/deftape`)

DEFTAPE is a Common Lisp (SBCL) + C11 (`libpipewire-0.3`) multitrack Portastudio workstation for Generix with zero external Quicklisp/Qlot dependencies.

## Engineering Rules

1. **Work in a dedicated git worktree** based off `main` (e.g. `../deftape-wt-<slug>`). Never edit directly on `main`.
2. **Process-isolated real-time audio boundary:** Keep all PipeWire callbacks, mixing, and metering strictly in `c/deftape_engine.c` hosted inside the out-of-process `deftape-engined` binary (`c/deftape_engined.c`), with zero allocations, zero locks, and zero filesystem I/O in the RT callback. Generix talks to `deftape-engined` over a Unix domain socket and reads 120 Hz telemetry from a 4 KB `mmap` page — never `dlopen` audio drivers inside `generix-desktop`.
3. **Zero external Lisp dependencies:** Pure SBCL (`sb-bsd-sockets`, `sb-posix`, `asdf`) plus Generix's UI/canvas/theme packages for the desktop client.
4. **0 B steady-state idle UI allocation:** Cache formatted strings/readouts in the Generix UI when values do not change; never allocate per paint in steady-state idle.
5. **Default monitoring safety:** Keep software `MON` off by default for AudioFuse 16Rig hardware inputs to avoid double-monitoring against hardware direct monitor mixers.
