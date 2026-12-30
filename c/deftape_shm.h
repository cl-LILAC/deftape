#ifndef DEFTAPE_SHM_H
#define DEFTAPE_SHM_H

#include <stdint.h>
#include "deftape_engine.h"

/*
 * Fixed-layout 4096-byte shared-memory telemetry page written by deftape-engined
 * and read lock-free (0 B alloc) via mmap in SBCL.
 *
 * Byte offsets (all naturally aligned, little-endian x86_64/aarch64):
 *   0:   uint32_t magic              (0x44545031 = "DTP1")
 *   4:   uint32_t version            (1)
 *   8:   uint32_t sample_rate
 *   12:  uint32_t flags              (bit0=pw_conn, bit1=playing, bit2=recording, bit3=pw_ready)
 *   16:  uint32_t catalog_gen
 *   20:  uint32_t reserved0
 *   24:  uint64_t position_frames
 *   32:  uint64_t take_length_frames
 *   40:  uint64_t xruns
 *   48:  uint64_t process_callbacks
 *   56:  double   disk_write_mbps
 *   64:  float    master_peak_l
 *   68:  float    master_peak_r
 *   72:  float    track_peak[36]     (144 bytes -> ends at 216)
 *   216: float    track_rms[36]      (144 bytes -> ends at 360)
 *   360: uint8_t  track_clipped[36]  (36 bytes  -> ends at 396)
 */

#define DEFTAPE_SHM_MAGIC   0x44545031u
#define DEFTAPE_SHM_VERSION 2u
#define DEFTAPE_SHM_SIZE    4096u

#define DEFTAPE_FLAG_PW_CONNECTED (1u << 0)
#define DEFTAPE_FLAG_PLAYING      (1u << 1)
#define DEFTAPE_FLAG_RECORDING    (1u << 2)
#define DEFTAPE_FLAG_PW_READY     (1u << 3)

typedef struct {
    uint32_t magic;
    uint32_t version;
    uint32_t sample_rate;
    uint32_t flags;
    uint32_t catalog_gen;
    uint32_t reserved0;
    uint64_t position_frames;
    uint64_t take_length_frames;
    uint64_t xruns;
    uint64_t process_callbacks;
    double   disk_write_mbps;
    float    master_peak_l;
    float    master_peak_r;
    float    track_peak[DEFTAPE_MAX_TRACKS];
    float    track_rms[DEFTAPE_MAX_TRACKS];
    uint8_t  track_clipped[DEFTAPE_MAX_TRACKS];
    float    aux_peak_l[DEFTAPE_MAX_AUX_BUSES];
    float    aux_peak_r[DEFTAPE_MAX_AUX_BUSES];
    /* v2 Studio Eurorack Tuner block (offset 464..1048, fits cleanly in 4096B page) */
    uint32_t tuner_pad;
    uint32_t tuner_enabled;
    uint32_t tuner_seq;
    int32_t  tuner_tracks[DEFTAPE_TUNER_SLOTS];
    float    tuner_hz[DEFTAPE_TUNER_SLOTS];
    float    tuner_conf[DEFTAPE_TUNER_SLOTS];
    float    tuner_rms[DEFTAPE_TUNER_SLOTS];
    float    tuner_scope[DEFTAPE_TUNER_SCOPE_N];
} deftape_shm_t;

_Static_assert(sizeof(deftape_shm_t) <= DEFTAPE_SHM_SIZE, "deftape_shm_t exceeds 4096 bytes");
_Static_assert(__builtin_offsetof(deftape_shm_t, position_frames) == 24, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, disk_write_mbps) == 56, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, master_peak_l) == 64, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, track_peak) == 72, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, track_rms) == 216, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, track_clipped) == 360, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, aux_peak_l) == 396, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, aux_peak_r) == 428, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_enabled) == 464, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_seq) == 468, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_tracks) == 472, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_hz) == 488, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_conf) == 504, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_rms) == 520, "offset mismatch");
_Static_assert(__builtin_offsetof(deftape_shm_t, tuner_scope) == 536, "offset mismatch");

#endif /* DEFTAPE_SHM_H */
