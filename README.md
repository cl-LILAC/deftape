# DEFTAPE

A tape-first Common Lisp multitrack Portastudio workstation for [Generix](https://github.com/cl-LILAC/generix), built for recording hardware Eurorack modular rigs (Arturia AudioFuse 16Rig: 16 analog + 16 ADAT + 2 loopback @ 48 kHz) alongside live PipeWire software synths (PatchCart, Thor Tracker, etc.).

## Architecture

- **Out-of-process RT Audio Engine (`c/deftape_engine.c` + `c/deftape_engined.c` → `build/deftape-engined`)**: Speaks `libpipewire-0.3` natively with zero RT-thread allocations, sample-locked capture/playback, lock-free SPSC ring buffers, and a dedicated 32-bit float IEEE WAV disk I/O thread. Isolates PipeWire RT threads and USB audio drivers from the Generix compositor process completely.
- **Common Lisp Core & Generix Portastudio 3240 UI (`lisp/`)**: Pure SBCL (`sb-bsd-sockets` control socket + 4 KB `mmap` telemetry page for `0 B` steady-state idle metering, zero external Quicklisp/Qlot dependencies, zero in-process FFI), S-expression `reel.lisp` sessions, permanent 36-channel Tape Bridge, Smart `ACTIVE`/16Rig layers, Stereo-Link L/R strips, and Tascam 424 Slate + Generix Motif skins.

## Quick Start

```sh
make            # build libdeftape_engine.so
make test       # run C + Lisp unit tests
./play-live     # load & open DEFTAPE live inside a running Generix desktop
```
