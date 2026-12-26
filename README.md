# DEFTAPE

A tape-first Common Lisp multitrack Portastudio workstation for [Generix](https://github.com/cl-LILAC/generix). Part of [LILAC](https://github.com/cl-LILAC).

Built for recording multichannel USB and ADAT hardware interfaces (such as the Arturia AudioFuse 16Rig: 16 analog + 16 ADAT + 2 loopback at 48 kHz) alongside live PipeWire software synths and trackers, with an out-of-process real-time C audio engine and a pure-SBCL Portastudio 3240 interface.

## Core Features

- **Tape-first Portastudio workflow:** Full-take reel slots (`take-001`, `take-002`, ...) with starring, return-to-zero (`00:00:00.0`), ±5 s transport jumps, two tape memory locators, a collapsible multi-track waveform scrub drawer, and a pure-Lisp software-rendered PS1/PS2-style 3D cassette and NAB reel-to-reel transport bay (`lisp/deck3d.lisp`).
- **Permanent 36-channel Tape Bridge & Smart Layers:** Manages 36 channels across Analog 1–16, ADAT 1–16, and PipeWire app inputs 1–4. Click any channel on the top 36-channel bridge to jump directly to it, or switch between the Smart `ACTIVE` view (showing only patched/armed strips) and bank layers (`A 1-8`, `A 9-16`, `ADAT 1`, `ADAT 2`, `PW`) in Wide or Compact density.
- **Channel strips & safe hardware monitoring:** Per-strip Gain fader, Trim and Pan rotary knobs, Stereo-Link L/R pairs, inline track renaming, floating PipeWire source patcher, `ARM`, `MON`, `MUTE`, and `SOLO`. Software `MON` defaults to off on hardware inputs to avoid double-monitoring against hardware direct-monitor mixers.
- **Human-readable S-expression reels:** Sessions persist cleanly to `reel.lisp` (loaded safely with `*read-eval* nil`) alongside mono 32-bit float IEEE WAV stems (`ch01.wav`..`ch36.wav`) in each take directory.
- **Dual hardware skins & 0 B steady-state idle:** Switch between the default Tascam 424 anodized Slate skin (with bundled Michroma, Chakra Petch, and DSEG7 Classic 7-segment VFD typography) and Generix Motif. Startup pre-bakes a 2× supersampled RGBA sprite atlas so steady-state idle metering and UI painting allocate `0 B`.

## Architecture

DEFTAPE enforces a strict process boundary between real-time audio and the desktop Lisp image:

- **Out-of-process RT Audio Engine (`c/deftape_engine.c`, `c/deftape_engined.c`, `c/deftape_shm.h` → `build/libdeftape_engine.so`, `build/deftape-engined`):**
  Speaks `libpipewire-0.3` natively with zero allocations, zero locks, and zero filesystem I/O in the real-time callback. Sample-locked capture and playback run through lock-free SPSC ring buffers (~2.73 s record / ~1.36 s playback per track at 48 kHz) fed by a dedicated 32-bit float WAV disk thread. Isolates PipeWire RT threads and USB audio drivers completely from the Generix compositor. When no prebuilt binary is present, `deftape/core` compiles and caches the daemon under `~/.cache/deftape/`.
- **Pure-SBCL Core & Generix UI (`lisp/`):**
  Zero Quicklisp/Qlot dependencies and zero in-process FFI or `dlopen` inside `generix-desktop`. Talks to `deftape-engined` over a Unix domain socket (`sb-bsd-sockets`) and reads lock-free 120 Hz telemetry (transport flags, frame position, xruns, disk throughput, master/track peaks, RMS, and clip flags) from a 4 KB `mmap` page.

| System | Responsibility |
|---|---|
| `deftape/core` | Out-of-process PipeWire daemon client (`engine-client.lisp`) and S-expression reel session model (`session.lisp`) |
| `deftape/generix` | Portastudio 3240 window, bundled FreeType fonts (`fonts.lisp`), 2× sprite atlas (`sprites.lisp`), and PS1/PS2 3D tape bay (`deck3d.lisp`) |
| `generix-pkg-deftape` | Tier 2 live package definition bundling Lisp sources, C engine sources, and fonts |

## Quick Start, Build & Test

Needs SBCL, a C11 compiler (`cc`/`gcc`), `make`, and `libpipewire-0.3` development headers (`pkg-config`). Launching the desktop window requires a running Generix session.

```sh
make            # Build build/libdeftape_engine.so and build/deftape-engined
make test       # Run C engine tests (test-c) and SBCL core + 0 B idle allocation tests (test-lisp)
make test-live  # Run C engine test against a live PipeWire graph
./play-live     # Build, hot-compile, and open DEFTAPE inside a running Generix desktop
```

Reels are stored under `$XDG_DATA_HOME/deftape/default-reel/` by default; override with `DEFTAPE_DATA`. Override the daemon binary path with `DEFTAPE_ENGINED`.

## Controls

| Action | Input |
|---|---|
| Play / Stop | `Space` |
| Record punch-in / punch-out | `R` |
| Return to zero (`00:00:00.0`) | `0` |
| Rewind / Fast-forward 5 seconds | `Left` / `Right` |
| Toggle collapsible waveform drawer | `W` (drag waveform to scrub) |
| Switch mixer layer (`ACTIVE`, `A 1-8`, `A 9-16`, `ADAT 1`, `ADAT 2`, `PW`) | `1`–`6` or click layer buttons / 36-ch bridge |
| Toggle Wide / Compact strip density | `D` |
| Toggle Tascam Slate / Generix Motif skin | `M` |
| Reset fader or Trim/Pan knob to unity / center | Right-click control |
| Dismiss source patch popover or cancel track rename | `Esc` |

## Bundled Fonts & Licensing

No repository-wide `LICENSE` file is currently included in this repository. The bundled TrueType fonts under `assets/fonts/` (`Michroma`, `Chakra Petch`, and `DSEG7 Classic`) are distributed under the SIL Open Font License 1.1; see `assets/fonts/OFL-*.txt`.
