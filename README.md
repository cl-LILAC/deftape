# DEFTAPE

A tape-first Common Lisp multitrack Portastudio workstation for [Generix](https://github.com/cl-LILAC/generix), built for recording hardware Eurorack modular rigs (Arturia AudioFuse 16Rig: 16 analog + 16 ADAT + 2 loopback @ 48 kHz) alongside live PipeWire software synths (PatchCart, Thor Tracker, etc.).

## Architecture

- **Real-time C Engine (`c/deftape_engine.c` → `build/libdeftape_engine.so`)**: Speaks `libpipewire-0.3` natively with zero RT-thread allocations, sample-locked capture/playback, lock-free SPSC ring buffers, and a dedicated 32-bit float IEEE WAV disk I/O thread so SBCL GC pauses never cause xruns.
- **Common Lisp Core & Generix Portastudio 3240 UI (`lisp/`)**: Pure SBCL (`sb-alien`, zero external Quicklisp/Qlot dependencies), S-expression `reel.lisp` sessions, permanent 36-channel Tape Bridge, Smart `ACTIVE`/16Rig layers, Stereo-Link L/R strips, and Tascam 424 Slate + Generix Motif skins.

## Quick Start

```sh
make            # build libdeftape_engine.so
make test       # run C + Lisp unit tests
./play-live     # load & open DEFTAPE live inside a running Generix desktop
```
