#define _POSIX_C_SOURCE 200809L
#include "deftape_engine.h"

#include <errno.h>
#include <math.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

#include <pipewire/pipewire.h>
#include <pipewire/filter.h>
#include <spa/param/audio/format-utils.h>
#include <spa/pod/builder.h>
#include <spa/utils/defs.h>

/* Ring buffer sizes (power of two) */
#define REC_RING_CAP   131072u /* ~2.73s @ 48kHz per track */
#define REC_RING_MASK  (REC_RING_CAP - 1u)
#define PLAY_RING_CAP  65536u  /* ~1.36s @ 48kHz per track */
#define PLAY_RING_MASK (PLAY_RING_CAP - 1u)

#define MAX_GRAPH_NODES 256
#define MAX_GRAPH_PORTS 1024

typedef struct {
    float buf[REC_RING_CAP];
    _Atomic uint32_t wpos;
    _Atomic uint32_t rpos;
} rec_ring_t;

typedef struct {
    float buf[PLAY_RING_CAP];
    _Atomic uint32_t wpos;
    _Atomic uint32_t rpos;
} play_ring_t;

typedef struct {
    /* Atomic controls written by UI, read by RT */
    _Atomic float gain;
    _Atomic float trim;
    _Atomic float pan;
    _Atomic int armed;
    _Atomic int mon;
    _Atomic int mute;
    _Atomic int solo;
    _Atomic int stereo_head;
    _Atomic float aux_send[DEFTAPE_MAX_AUX_BUSES];

    /* Atomic telemetry written by RT, read by UI */
    _Atomic float peak;
    _Atomic float rms;
    _Atomic int clipped;

    /* Lock-free rings */
    rec_ring_t rec_ring;
    play_ring_t play_ring;

    /* Disk thread state (owned exclusively by disk thread) */
    FILE *rec_fp;
    uint64_t rec_frames_written;
    FILE *play_fp;
    uint64_t play_total_frames;
    uint64_t play_file_frame;

    /* PipeWire filter input port + current link */
    void *pw_port;
    uint32_t pw_port_id;
    struct pw_proxy *pw_link;
    uint32_t linked_src_node_id;
    uint32_t linked_src_port_id;
    int source_kind;
    char source_label[DEFTAPE_NAME_LEN];
} track_state_t;

typedef struct {
    uint32_t id;
    int is_source;
    int is_sink;
    int is_app_stream;
    int is_af16rig;
    char name[DEFTAPE_NAME_LEN];
    char desc[DEFTAPE_NAME_LEN];
    char app[DEFTAPE_NAME_LEN];
} pw_graph_node_t;

typedef struct {
    uint32_t id;
    uint32_t node_id;
    int is_output; /* PipeWire port direction "out" (capturable source) */
    int channel_idx;
    char name[DEFTAPE_NAME_LEN];
    char alias[DEFTAPE_NAME_LEN];
} pw_graph_port_t;

typedef struct {
    uint32_t node_id;
    uint32_t port_id;
    int kind;
    int sort_key;
    int is_af16rig;
    char label[DEFTAPE_NAME_LEN];
    char port_name[DEFTAPE_NAME_LEN];
} pw_source_entry_t;

typedef struct {
    uint32_t node_id;
    int is_af16rig;
    char label[DEFTAPE_NAME_LEN];
} pw_sink_entry_t;

typedef struct {
    int track_idx;
    int is_output;
    int output_ch;
} filter_port_data_t;

struct deftape_engine {
    int use_pipewire;
    _Atomic int pw_connected;
    _Atomic uint32_t sample_rate;

    /* Transport atomics */
    _Atomic int playing;
    _Atomic int recording;
    _Atomic uint64_t position_frames;
    _Atomic uint64_t take_length_frames;
    _Atomic uint64_t xruns;
    _Atomic uint64_t process_callbacks;
    _Atomic uint32_t seek_gen;
    _Atomic uint64_t seek_target_frame;
    _Atomic uint32_t take_gen;
    _Atomic double disk_write_mbps;

    /* Master controls & telemetry */
    _Atomic float master_gain;
    _Atomic int master_dim;
    _Atomic int master_mono;
    _Atomic float master_peak_l;
    _Atomic float master_peak_r;

    /* Stereo/Mono Aux Send Buses (0=OCTA A/B Out 3-4, 1=OCTA C/D Out 5-6, 2=REVERB Out 7-8, 3..7=AUX 4..8) */
    _Atomic float aux_gain[DEFTAPE_MAX_AUX_BUSES];
    _Atomic int aux_pre[DEFTAPE_MAX_AUX_BUSES];
    _Atomic int aux_mono[DEFTAPE_MAX_AUX_BUSES];
    _Atomic int aux_out_pair[DEFTAPE_MAX_AUX_BUSES];
    _Atomic int aux_return_track[DEFTAPE_MAX_AUX_BUSES];
    _Atomic float aux_peak_l[DEFTAPE_MAX_AUX_BUSES];
    _Atomic float aux_peak_r[DEFTAPE_MAX_AUX_BUSES];
    void *pw_aux_l[DEFTAPE_MAX_AUX_BUSES];
    void *pw_aux_r[DEFTAPE_MAX_AUX_BUSES];
    struct pw_proxy *pw_aux_link_l[DEFTAPE_MAX_AUX_BUSES];
    struct pw_proxy *pw_aux_link_r[DEFTAPE_MAX_AUX_BUSES];

    /* Tracks */
    track_state_t tracks[DEFTAPE_MAX_TRACKS];

    /* Take directory (protected by take_mu, never touched by RT) */
    pthread_mutex_t take_mu;
    char take_dir[512];

    /* Disk I/O thread */
    pthread_t disk_thread;
    _Atomic int disk_running;
    _Atomic int disk_flush_req;
    _Atomic int disk_flush_ack;

    /* PipeWire runtime */
    struct pw_thread_loop *pw_loop;
    struct pw_context *pw_ctx;
    struct pw_core *pw_core;
    struct pw_registry *pw_registry;
    struct spa_hook registry_listener;
    struct pw_filter *pw_filter;
    struct spa_hook filter_listener;
    uint32_t filter_node_id;
    void *pw_out_l;
    void *pw_out_r;
    struct pw_proxy *pw_out_link_l;
    struct pw_proxy *pw_out_link_r;
    uint32_t selected_sink_id;
    char active_sink_label[DEFTAPE_NAME_LEN];
    char status_text[DEFTAPE_NAME_LEN];
    int auto_patched_once;

    /* PipeWire graph snapshot (protected by graph_mu) */
    pthread_mutex_t graph_mu;
    pw_graph_node_t nodes[MAX_GRAPH_NODES];
    int node_count;
    pw_graph_port_t ports[MAX_GRAPH_PORTS];
    int port_count;
    pw_source_entry_t sources[DEFTAPE_MAX_PW_SOURCES];
    int source_count;
    pw_sink_entry_t sinks[DEFTAPE_MAX_PW_SINKS];
    int sink_count;

    /* Async PipeWire setup / rescan thread (appended at end to preserve ABI struct offsets) */
    pthread_t pw_setup_thread;
    int pw_setup_started;
    _Atomic int pw_setup_running;
    _Atomic int pw_ready;
    _Atomic uint32_t rescan_req;
    _Atomic uint32_t catalog_gen;

    /* Studio Eurorack Tuner (lock-free RT SPSC taps + off-RT YIN analysis thread) */
    _Atomic int tuner_enabled;
    _Atomic int tuner_audition;
    _Atomic int tuner_ref_on;
    _Atomic float tuner_ref_hz;
    double tuner_ref_phase;
    _Atomic int tuner_tracks[DEFTAPE_TUNER_SLOTS];
    _Atomic uint32_t tuner_seq;
    _Atomic float tuner_hz[DEFTAPE_TUNER_SLOTS];
    _Atomic float tuner_conf[DEFTAPE_TUNER_SLOTS];
    _Atomic float tuner_rms[DEFTAPE_TUNER_SLOTS];
    _Atomic float tuner_scope[DEFTAPE_TUNER_SCOPE_N];
    struct {
        float buf[8192];
        _Atomic uint32_t wpos;
        _Atomic uint32_t rpos;
    } tuner_rings[DEFTAPE_TUNER_SLOTS];
    float tuner_hist[DEFTAPE_TUNER_SLOTS][4096];
    uint32_t tuner_hist_fill[DEFTAPE_TUNER_SLOTS];
    pthread_t tuner_thread;
    _Atomic int tuner_thread_running;
    int tuner_thread_started;
};

static inline void tuner_ring_write(deftape_engine_t *eng, int slot, const float *src, uint32_t n) {
    uint32_t w = atomic_load_explicit(&eng->tuner_rings[slot].wpos, memory_order_relaxed);
    uint32_t rd = atomic_load_explicit(&eng->tuner_rings[slot].rpos, memory_order_acquire);
    uint32_t avail = 8192u - (w - rd);
    uint32_t count = n < avail ? n : avail;
    for (uint32_t i = 0; i < count; i++) {
        eng->tuner_rings[slot].buf[(w + i) & 8191u] = src[i];
    }
    atomic_store_explicit(&eng->tuner_rings[slot].wpos, w + count, memory_order_release);
}

static inline uint32_t tuner_ring_read(deftape_engine_t *eng, int slot, float *dst, uint32_t max_n) {
    uint32_t rd = atomic_load_explicit(&eng->tuner_rings[slot].rpos, memory_order_relaxed);
    uint32_t w = atomic_load_explicit(&eng->tuner_rings[slot].wpos, memory_order_acquire);
    uint32_t avail = w - rd;
    uint32_t count = avail < max_n ? avail : max_n;
    for (uint32_t i = 0; i < count; i++) {
        dst[i] = eng->tuner_rings[slot].buf[(rd + i) & 8191u];
    }
    atomic_store_explicit(&eng->tuner_rings[slot].rpos, rd + count, memory_order_release);
    return count;
}

/* --------------------------------------------------------------------------
 * Lock-Free SPSC Ring Helpers (RT-safe)
 * -------------------------------------------------------------------------- */

static inline uint32_t rec_ring_write(rec_ring_t *r, const float *src, uint32_t n) {
    uint32_t w = atomic_load_explicit(&r->wpos, memory_order_relaxed);
    uint32_t rd = atomic_load_explicit(&r->rpos, memory_order_acquire);
    uint32_t avail = REC_RING_CAP - (w - rd);
    uint32_t count = n < avail ? n : avail;
    for (uint32_t i = 0; i < count; i++) {
        r->buf[(w + i) & REC_RING_MASK] = src[i];
    }
    atomic_store_explicit(&r->wpos, w + count, memory_order_release);
    return count;
}

static inline uint32_t rec_ring_read(rec_ring_t *r, float *dst, uint32_t max_n) {
    uint32_t rd = atomic_load_explicit(&r->rpos, memory_order_relaxed);
    uint32_t w = atomic_load_explicit(&r->wpos, memory_order_acquire);
    uint32_t avail = w - rd;
    uint32_t count = avail < max_n ? avail : max_n;
    for (uint32_t i = 0; i < count; i++) {
        dst[i] = r->buf[(rd + i) & REC_RING_MASK];
    }
    atomic_store_explicit(&r->rpos, rd + count, memory_order_release);
    return count;
}

static inline uint32_t play_ring_write(play_ring_t *r, const float *src, uint32_t n) {
    uint32_t w = atomic_load_explicit(&r->wpos, memory_order_relaxed);
    uint32_t rd = atomic_load_explicit(&r->rpos, memory_order_acquire);
    uint32_t avail = PLAY_RING_CAP - (w - rd);
    uint32_t count = n < avail ? n : avail;
    for (uint32_t i = 0; i < count; i++) {
        r->buf[(w + i) & PLAY_RING_MASK] = src[i];
    }
    atomic_store_explicit(&r->wpos, w + count, memory_order_release);
    return count;
}

static inline uint32_t play_ring_read(play_ring_t *r, float *dst, uint32_t n) {
    uint32_t rd = atomic_load_explicit(&r->rpos, memory_order_relaxed);
    uint32_t w = atomic_load_explicit(&r->wpos, memory_order_acquire);
    uint32_t avail = w - rd;
    uint32_t count = avail < n ? avail : n;
    for (uint32_t i = 0; i < count; i++) {
        dst[i] = r->buf[(rd + i) & PLAY_RING_MASK];
    }
    atomic_store_explicit(&r->rpos, rd + count, memory_order_release);
    return count;
}

/* --------------------------------------------------------------------------
 * 32-bit IEEE Float WAV Header Helpers (Disk Thread Only)
 * -------------------------------------------------------------------------- */

static void write_le16(uint8_t *p, uint16_t v) {
    p[0] = (uint8_t)(v & 0xFF);
    p[1] = (uint8_t)((v >> 8) & 0xFF);
}

static void write_le32(uint8_t *p, uint32_t v) {
    p[0] = (uint8_t)(v & 0xFF);
    p[1] = (uint8_t)((v >> 8) & 0xFF);
    p[2] = (uint8_t)((v >> 16) & 0xFF);
    p[3] = (uint8_t)((v >> 24) & 0xFF);
}

static uint16_t read_le16(const uint8_t *p) {
    return (uint16_t)p[0] | ((uint16_t)p[1] << 8);
}

static uint32_t read_le32(const uint8_t *p) {
    return (uint32_t)p[0] | ((uint32_t)p[1] << 8) |
           ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static int wav_write_header(FILE *fp, uint32_t sample_rate, uint64_t num_frames) {
    uint8_t hdr[44];
    uint64_t data_bytes64 = num_frames * sizeof(float);
    uint32_t data_bytes = data_bytes64 > 0xFFFF0000ULL ? 0xFFFF0000U : (uint32_t)data_bytes64;
    uint32_t riff_size = 36u + data_bytes;

    memcpy(hdr + 0, "RIFF", 4);
    write_le32(hdr + 4, riff_size);
    memcpy(hdr + 8, "WAVE", 4);
    memcpy(hdr + 12, "fmt ", 4);
    write_le32(hdr + 16, 16u);                 /* PCM/IEEE fmt chunk size */
    write_le16(hdr + 20, 3u);                  /* WAVE_FORMAT_IEEE_FLOAT */
    write_le16(hdr + 22, 1u);                  /* mono per track stem */
    write_le32(hdr + 24, sample_rate);
    write_le32(hdr + 28, sample_rate * 4u);    /* byte rate */
    write_le16(hdr + 32, 4u);                  /* block align */
    write_le16(hdr + 34, 32u);                 /* bits per sample */
    memcpy(hdr + 36, "data", 4);
    write_le32(hdr + 40, data_bytes);

    if (fseek(fp, 0, SEEK_SET) != 0) return -1;
    if (fwrite(hdr, 1, sizeof(hdr), fp) != sizeof(hdr)) return -1;
    return 0;
}

static int wav_open_for_read(const char *path, FILE **out_fp, uint64_t *out_frames) {
    FILE *fp = fopen(path, "rb");
    if (!fp) return -1;
    uint8_t hdr[44];
    if (fread(hdr, 1, sizeof(hdr), fp) != sizeof(hdr)) {
        fclose(fp);
        return -1;
    }
    if (memcmp(hdr, "RIFF", 4) != 0 || memcmp(hdr + 8, "WAVE", 4) != 0 ||
        read_le16(hdr + 20) != 3u || read_le16(hdr + 22) != 1u ||
        read_le16(hdr + 34) != 32u) {
        fclose(fp);
        return -1;
    }
    uint32_t data_bytes = read_le32(hdr + 40);
    *out_fp = fp;
    *out_frames = (uint64_t)(data_bytes / sizeof(float));
    return 0;
}

static void mkdir_p(const char *path) {
    char tmp[512];
    size_t len = strlen(path);
    if (len == 0 || len >= sizeof(tmp)) return;
    memcpy(tmp, path, len + 1);
    for (char *p = tmp + 1; *p; p++) {
        if (*p == '/') {
            *p = '\0';
            mkdir(tmp, 0755);
            *p = '/';
        }
    }
    mkdir(tmp, 0755);
}

/* --------------------------------------------------------------------------
 * Core Zero-Alloc RT DSP Mix & Metering Routine
 * -------------------------------------------------------------------------- */

static void process_dsp_block(deftape_engine_t *eng,
                              const float * const *inputs,
                              float *out_l, float *out_r,
                              float *aux_l[DEFTAPE_MAX_AUX_BUSES],
                              float *aux_r[DEFTAPE_MAX_AUX_BUSES],
                              uint32_t nframes) {
    atomic_fetch_add_explicit(&eng->process_callbacks, 1, memory_order_relaxed);
    if (nframes == 0) return;

    const int playing = atomic_load_explicit(&eng->playing, memory_order_acquire);
    const int recording = atomic_load_explicit(&eng->recording, memory_order_acquire);
    int aux_pre_arr[DEFTAPE_MAX_AUX_BUSES];
    int aux_mono_arr[DEFTAPE_MAX_AUX_BUSES];
    int aux_ret_arr[DEFTAPE_MAX_AUX_BUSES];
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        aux_pre_arr[b] = atomic_load_explicit(&eng->aux_pre[b], memory_order_relaxed);
        aux_mono_arr[b] = atomic_load_explicit(&eng->aux_mono[b], memory_order_relaxed);
        aux_ret_arr[b] = atomic_load_explicit(&eng->aux_return_track[b], memory_order_relaxed);
    }

    /* Detect any soloed track without allocation */
    int any_solo = 0;
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        if (atomic_load_explicit(&eng->tracks[i].solo, memory_order_relaxed)) {
            any_solo = 1;
            break;
        }
    }

    if (out_l) memset(out_l, 0, nframes * sizeof(float));
    if (out_r) memset(out_r, 0, nframes * sizeof(float));
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        if (aux_l && aux_l[b]) memset(aux_l[b], 0, nframes * sizeof(float));
        if (aux_r && aux_r[b]) memset(aux_r[b], 0, nframes * sizeof(float));
    }

    float play_tmp[2048];
    float tap_tmp[2048];
    const uint32_t chunk_cap = (uint32_t)(sizeof(play_tmp) / sizeof(play_tmp[0]));

    const int tuner_on = atomic_load_explicit(&eng->tuner_enabled, memory_order_relaxed);
    const int tuner_aud = tuner_on ? atomic_load_explicit(&eng->tuner_audition, memory_order_relaxed) : 0;
    int tuner_tr[DEFTAPE_TUNER_SLOTS] = { -1, -1, -1, -1 };
    if (tuner_on) {
        for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
            tuner_tr[s] = atomic_load_explicit(&eng->tuner_tracks[s], memory_order_relaxed);
        }
    }

    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        track_state_t *tr = &eng->tracks[i];
        /* If previous track is a stereo head, inherit its linked controls */
        int is_stereo_r = (i > 0 && atomic_load_explicit(&eng->tracks[i - 1].stereo_head, memory_order_relaxed));
        int is_stereo_l = (!is_stereo_r && i + 1 < DEFTAPE_MAX_TRACKS &&
                           atomic_load_explicit(&tr->stereo_head, memory_order_relaxed));
        track_state_t *ctrl = is_stereo_r ? &eng->tracks[i - 1] : tr;

        const float gain = atomic_load_explicit(&ctrl->gain, memory_order_relaxed);
        const float trim = atomic_load_explicit(&ctrl->trim, memory_order_relaxed);
        const float pan = atomic_load_explicit(&ctrl->pan, memory_order_relaxed);
        const int armed = atomic_load_explicit(&ctrl->armed, memory_order_relaxed);
        const int mon = atomic_load_explicit(&ctrl->mon, memory_order_relaxed);
        const int mute = atomic_load_explicit(&ctrl->mute, memory_order_relaxed);
        const int solo = atomic_load_explicit(&ctrl->solo, memory_order_relaxed);
        const int ctrl_idx = is_stereo_r ? (i - 1) : i;

        int active_bus[DEFTAPE_MAX_AUX_BUSES];
        float active_scale[DEFTAPE_MAX_AUX_BUSES];
        int active_aux_cnt = 0;
        if (!mute && aux_l) {
            for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
                /* Feedback-loop guard: never route a bus's own return track back into that bus */
                if (aux_ret_arr[b] >= 0 && (aux_ret_arr[b] == ctrl_idx || aux_ret_arr[b] == i)) {
                    continue;
                }
                float snd = atomic_load_explicit(&ctrl->aux_send[b], memory_order_relaxed);
                if (snd > 0.0005f && aux_l[b] && (aux_mono_arr[b] || (aux_r && aux_r[b]))) {
                    active_bus[active_aux_cnt] = b;
                    active_scale[active_aux_cnt] = snd * (aux_pre_arr[b] ? 1.0f : gain);
                    active_aux_cnt++;
                }
            }
        }

        const int audible = (!mute) && (!any_solo || solo);
        const float *in_buf = (inputs && inputs[i]) ? inputs[i] : NULL;

        /* Trim scalar: trim in [0..1] -> 0.25x..2.0x (0.5 -> 1.0x unity) */
        const float trim_lin = (trim <= 0.5f)
            ? (0.25f + trim * 1.5f)
            : (1.0f + (trim - 0.5f) * 2.0f);

        /* Record armed input into lock-free disk ring (sample-locked even if source is silent/unlinked) */
        if (recording && armed) {
            uint32_t off = 0;
            while (off < nframes) {
                uint32_t cnt = nframes - off;
                if (cnt > chunk_cap) cnt = chunk_cap;
                if (in_buf) {
                    for (uint32_t k = 0; k < cnt; k++) {
                        play_tmp[k] = in_buf[off + k] * trim_lin;
                    }
                } else {
                    memset(play_tmp, 0, cnt * sizeof(float));
                }
                uint32_t written = rec_ring_write(&tr->rec_ring, play_tmp, cnt);
                if (written < cnt) {
                    atomic_fetch_add_explicit(&eng->xruns, 1, memory_order_relaxed);
                }
                off += cnt;
            }
        }

        /* Lock-free pre-fader Eurorack tuner tap (zero overhead when tuner_on == 0) */
        if (tuner_on) {
            int want_mask = 0;
            for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
                if (tuner_tr[s] == i) want_mask |= (1 << s);
            }
            if (want_mask) {
                uint32_t off = 0;
                while (off < nframes) {
                    uint32_t cnt = nframes - off;
                    if (cnt > chunk_cap) cnt = chunk_cap;
                    if (in_buf) {
                        for (uint32_t k = 0; k < cnt; k++) {
                            tap_tmp[k] = in_buf[off + k] * trim_lin;
                        }
                    } else {
                        memset(tap_tmp, 0, cnt * sizeof(float));
                    }
                    for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
                        if (want_mask & (1 << s)) {
                            tuner_ring_write(eng, s, tap_tmp, cnt);
                        }
                    }
                    if (tuner_aud && (want_mask & 1) && out_l && out_r) {
                        for (uint32_t k = 0; k < cnt; k++) {
                            float a = tap_tmp[k] * 0.35f;
                            out_l[off + k] += a;
                            out_r[off + k] += a;
                        }
                    }
                    off += cnt;
                }
            }
        }

        /* Constant-power pan (or L/R balance for stereo-linked pairs) */
        float pan_l, pan_r;
        if (is_stereo_l) {
            pan_l = (pan > 0.0f) ? (1.0f - pan) : 1.0f;
            pan_r = 0.0f;
        } else if (is_stereo_r) {
            pan_l = 0.0f;
            pan_r = (pan < 0.0f) ? (1.0f + pan) : 1.0f;
        } else {
            float angle = (pan + 1.0f) * 0.7853981633974483f; /* pi/4 */
            pan_l = cosf(angle);
            pan_r = sinf(angle);
        }

        float peak = 0.0f;
        float sum_sq = 0.0f;

        /* Playback + optional software monitor mix */
        uint32_t off = 0;
        while (off < nframes) {
            uint32_t cnt = nframes - off;
            if (cnt > chunk_cap) cnt = chunk_cap;

            uint32_t got_play = 0;
            if (playing && !(recording && armed)) {
                got_play = play_ring_read(&tr->play_ring, play_tmp, cnt);
                if (got_play < cnt) {
                    memset(play_tmp + got_play, 0, (cnt - got_play) * sizeof(float));
                }
            } else {
                memset(play_tmp, 0, cnt * sizeof(float));
            }

            for (uint32_t k = 0; k < cnt; k++) {
                float s_in = in_buf ? (in_buf[off + k] * trim_lin) : 0.0f;
                float s_play = playing && !(recording && armed) ? play_tmp[k] : 0.0f;
                float s_meter = 0.0f;
                float s_mix = 0.0f;

                if (recording && armed) {
                    s_meter = s_in;
                    if (mon && audible) s_mix = s_in * gain;
                } else if (playing) {
                    if (audible) s_mix += s_play * gain;
                    if (mon && audible) s_mix += s_in * gain;
                    s_meter = mon ? (fabsf(s_in) > fabsf(s_play) ? s_in : s_play)
                                  : (audible ? s_play * gain : 0.0f);
                } else {
                    /* Stopped: meter inputs live and pass through any channel with MON enabled */
                    s_meter = s_in;
                    if (mon && audible) s_mix = s_in * gain;
                }

                float a = fabsf(s_meter);
                if (a > peak) peak = a;
                sum_sq += s_meter * s_meter;

                if (out_l && out_r && s_mix != 0.0f) {
                    out_l[off + k] += s_mix * pan_l;
                    out_r[off + k] += s_mix * pan_r;
                }

                /* 8 Configurable Hardware Aux Sends (Stereo/Mono, Pre/Post, Return-Guard protected):
                 * Pre-fader feeds live input + tape directly even if MON=0 or main fader is down;
                 * Post-fader scales by main fader gain. Stereo-linked tracks preserve L/R image. */
                if (active_aux_cnt > 0) {
                    float s_raw = s_in + s_play;
                    for (int ab = 0; ab < active_aux_cnt; ab++) {
                        int b = active_bus[ab];
                        float vb = s_raw * active_scale[ab];
                        aux_l[b][off + k] += vb * pan_l;
                        if (aux_r && aux_r[b]) {
                            aux_r[b][off + k] += vb * pan_r;
                        } else {
                            /* Mono-only buffer without R: sum right leg into L */
                            aux_l[b][off + k] += vb * pan_r;
                        }
                    }
                }
            }
            off += cnt;
        }

        float rms = sqrtf(sum_sq / (float)nframes);
        /* Smooth decay for readable UI telemetry */
        float prev_peak = atomic_load_explicit(&tr->peak, memory_order_relaxed);
        float next_peak = peak > prev_peak ? peak : (prev_peak * 0.88f + peak * 0.12f);
        atomic_store_explicit(&tr->peak, next_peak, memory_order_relaxed);
        atomic_store_explicit(&tr->rms, rms, memory_order_relaxed);
        if (peak >= 0.995f) {
            atomic_store_explicit(&tr->clipped, 1, memory_order_relaxed);
        }
    }

    /* Optional Studio Tuner Reference Sine Generator (clean -20 dBFS sine into monitor bus) */
    if (tuner_on && out_l && out_r && atomic_load_explicit(&eng->tuner_ref_on, memory_order_relaxed)) {
        float rhz = atomic_load_explicit(&eng->tuner_ref_hz, memory_order_relaxed);
        if (rhz >= 20.0f && rhz <= 4000.0f) {
            uint32_t sr_ref = atomic_load_explicit(&eng->sample_rate, memory_order_relaxed);
            if (sr_ref < 8000u) sr_ref = DEFTAPE_SAMPLE_RATE;
            const double two_pi = 6.28318530717958647692;
            const double dphi = two_pi * (double)rhz / (double)sr_ref;
            double ph = eng->tuner_ref_phase;
            for (uint32_t k = 0; k < nframes; k++) {
                float s = 0.10f * sinf((float)ph);
                out_l[k] += s;
                out_r[k] += s;
                ph += dphi;
                if (ph >= two_pi) ph -= two_pi;
            }
            eng->tuner_ref_phase = ph;
        }
    }

    /* Master bus gain, DIM (-18 dB), MONO sum, soft limiter & master meters */
    const float mgain = atomic_load_explicit(&eng->master_gain, memory_order_relaxed);
    const int dim = atomic_load_explicit(&eng->master_dim, memory_order_relaxed);
    const int mono = atomic_load_explicit(&eng->master_mono, memory_order_relaxed);
    const float mscale = mgain * (dim ? 0.12589254f : 1.0f);

    float mpeak_l = 0.0f, mpeak_r = 0.0f;
    if (out_l && out_r) {
        for (uint32_t k = 0; k < nframes; k++) {
            float l = out_l[k] * mscale;
            float r = out_r[k] * mscale;
            if (mono) {
                float m = 0.5f * (l + r);
                l = m;
                r = m;
            }
            /* Gentle safety clip at +/- 1.0 to protect speakers */
            if (l > 1.0f) l = 1.0f; else if (l < -1.0f) l = -1.0f;
            if (r > 1.0f) r = 1.0f; else if (r < -1.0f) r = -1.0f;
            out_l[k] = l;
            out_r[k] = r;
            float al = fabsf(l), ar = fabsf(r);
            if (al > mpeak_l) mpeak_l = al;
            if (ar > mpeak_r) mpeak_r = ar;
        }
    }
    float pml = atomic_load_explicit(&eng->master_peak_l, memory_order_relaxed);
    float pmr = atomic_load_explicit(&eng->master_peak_r, memory_order_relaxed);
    atomic_store_explicit(&eng->master_peak_l, mpeak_l > pml ? mpeak_l : (pml * 0.88f + mpeak_l * 0.12f), memory_order_relaxed);
    atomic_store_explicit(&eng->master_peak_r, mpeak_r > pmr ? mpeak_r : (pmr * 0.88f + mpeak_r * 0.12f), memory_order_relaxed);

    /* Aux bus output gain, optional mono sum, safety clip & peak metering */
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        float again = atomic_load_explicit(&eng->aux_gain[b], memory_order_relaxed);
        int amono = aux_mono_arr[b];
        float apeak_l = 0.0f, apeak_r = 0.0f;
        if (aux_l && aux_l[b]) {
            float *al_buf = aux_l[b];
            float *ar_buf = (aux_r && aux_r[b]) ? aux_r[b] : NULL;
            for (uint32_t k = 0; k < nframes; k++) {
                float l = al_buf[k] * again;
                float r = ar_buf ? (ar_buf[k] * again) : 0.0f;
                if (amono) {
                    float m = ar_buf ? (0.5f * (l + r)) : l;
                    if (m > 1.0f) m = 1.0f; else if (m < -1.0f) m = -1.0f;
                    al_buf[k] = m;
                    if (ar_buf) ar_buf[k] = m;
                    float am = fabsf(m);
                    if (am > apeak_l) apeak_l = am;
                    apeak_r = apeak_l;
                } else {
                    if (l > 1.0f) l = 1.0f; else if (l < -1.0f) l = -1.0f;
                    if (r > 1.0f) r = 1.0f; else if (r < -1.0f) r = -1.0f;
                    al_buf[k] = l;
                    if (ar_buf) ar_buf[k] = r;
                    float al = fabsf(l), ar = fabsf(r);
                    if (al > apeak_l) apeak_l = al;
                    if (ar > apeak_r) apeak_r = ar;
                }
            }
        }
        float pal = atomic_load_explicit(&eng->aux_peak_l[b], memory_order_relaxed);
        float par = atomic_load_explicit(&eng->aux_peak_r[b], memory_order_relaxed);
        atomic_store_explicit(&eng->aux_peak_l[b], apeak_l > pal ? apeak_l : (pal * 0.88f + apeak_l * 0.12f), memory_order_relaxed);
        atomic_store_explicit(&eng->aux_peak_r[b], apeak_r > par ? apeak_r : (par * 0.88f + apeak_r * 0.12f), memory_order_relaxed);
    }

    if (playing || recording) {
        uint64_t new_pos = atomic_fetch_add_explicit(&eng->position_frames, nframes, memory_order_relaxed) + nframes;
        if (recording) {
            uint64_t cur_len = atomic_load_explicit(&eng->take_length_frames, memory_order_relaxed);
            if (new_pos > cur_len) {
                atomic_store_explicit(&eng->take_length_frames, new_pos, memory_order_relaxed);
            }
        }
    }
}

/* --------------------------------------------------------------------------
 * Dedicated Disk Streaming Thread (WAV Recording & Playback Refill)
 * -------------------------------------------------------------------------- */

static void disk_close_rec_files(deftape_engine_t *eng) {
    uint32_t sr = atomic_load_explicit(&eng->sample_rate, memory_order_relaxed);
    uint64_t max_len = atomic_load_explicit(&eng->take_length_frames, memory_order_relaxed);
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        track_state_t *tr = &eng->tracks[i];
        if (tr->rec_fp) {
            wav_write_header(tr->rec_fp, sr, tr->rec_frames_written);
            fflush(tr->rec_fp);
            fclose(tr->rec_fp);
            tr->rec_fp = NULL;
            if (tr->rec_frames_written > max_len) max_len = tr->rec_frames_written;
            tr->rec_frames_written = 0;
        }
    }
    atomic_store_explicit(&eng->take_length_frames, max_len, memory_order_release);
}

static void disk_close_play_files(deftape_engine_t *eng) {
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        track_state_t *tr = &eng->tracks[i];
        if (tr->play_fp) {
            fclose(tr->play_fp);
            tr->play_fp = NULL;
            tr->play_total_frames = 0;
            tr->play_file_frame = 0;
        }
    }
}

static void disk_open_play_files(deftape_engine_t *eng, const char *dir, uint64_t seek_frame) {
    disk_close_play_files(eng);
    uint64_t max_frames = 0;
    if (!dir || dir[0] == '\0') {
        atomic_store_explicit(&eng->take_length_frames, 0, memory_order_release);
        return;
    }
    char path[640];
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        track_state_t *tr = &eng->tracks[i];
        /* Reset playback ring cleanly */
        atomic_store_explicit(&tr->play_ring.rpos, 0, memory_order_relaxed);
        atomic_store_explicit(&tr->play_ring.wpos, 0, memory_order_release);

        snprintf(path, sizeof(path), "%s/ch%02d.wav", dir, i + 1);
        FILE *fp = NULL;
        uint64_t frames = 0;
        if (wav_open_for_read(path, &fp, &frames) == 0) {
            tr->play_fp = fp;
            tr->play_total_frames = frames;
            if (frames > max_frames) max_frames = frames;
            uint64_t target = seek_frame < frames ? seek_frame : frames;
            fseek(fp, (long)(44ULL + target * sizeof(float)), SEEK_SET);
            tr->play_file_frame = target;
        }
    }
    atomic_store_explicit(&eng->take_length_frames, max_frames, memory_order_release);
}

static void disk_open_rec_files(deftape_engine_t *eng, const char *dir) {
    disk_close_rec_files(eng);
    if (!dir || dir[0] == '\0') return;
    mkdir_p(dir);
    uint32_t sr = atomic_load_explicit(&eng->sample_rate, memory_order_relaxed);
    char path[640];
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        track_state_t *tr = &eng->tracks[i];
        int is_stereo_r = (i > 0 && atomic_load_explicit(&eng->tracks[i - 1].stereo_head, memory_order_relaxed));
        track_state_t *ctrl = is_stereo_r ? &eng->tracks[i - 1] : tr;
        if (atomic_load_explicit(&ctrl->armed, memory_order_acquire)) {
            /* Drain any leftover samples from ring before starting */
            uint32_t w = atomic_load_explicit(&tr->rec_ring.wpos, memory_order_acquire);
            atomic_store_explicit(&tr->rec_ring.rpos, w, memory_order_release);

            snprintf(path, sizeof(path), "%s/ch%02d.wav", dir, i + 1);
            FILE *fp = fopen(path, "wb+");
            if (fp) {
                wav_write_header(fp, sr, 0);
                tr->rec_fp = fp;
                tr->rec_frames_written = 0;
            }
        }
    }
}

static void *disk_thread_main(void *arg) {
    deftape_engine_t *eng = (deftape_engine_t *)arg;
    float io_buf[4096];
    int was_recording = 0;
    uint32_t seen_take_gen = 0;
    uint32_t seen_seek_gen = 0;
    char cur_dir[512] = {0};
    struct timespec last_rate_ts;
    clock_gettime(CLOCK_MONOTONIC, &last_rate_ts);
    uint64_t bytes_since_rate = 0;

    while (atomic_load_explicit(&eng->disk_running, memory_order_acquire)) {
        int did_work = 0;

        /* Check take directory change */
        uint32_t tgen = atomic_load_explicit(&eng->take_gen, memory_order_acquire);
        if (tgen != seen_take_gen) {
            seen_take_gen = tgen;
            if (was_recording) {
                disk_close_rec_files(eng);
                was_recording = 0;
            }
            pthread_mutex_lock(&eng->take_mu);
            strncpy(cur_dir, eng->take_dir, sizeof(cur_dir) - 1);
            cur_dir[sizeof(cur_dir) - 1] = '\0';
            pthread_mutex_unlock(&eng->take_mu);
            uint64_t pos = atomic_load_explicit(&eng->position_frames, memory_order_acquire);
            disk_open_play_files(eng, cur_dir, pos);
            did_work = 1;
        }

        /* Check seek request */
        uint32_t sgen = atomic_load_explicit(&eng->seek_gen, memory_order_acquire);
        if (sgen != seen_seek_gen) {
            seen_seek_gen = sgen;
            uint64_t target = atomic_load_explicit(&eng->seek_target_frame, memory_order_acquire);
            disk_open_play_files(eng, cur_dir, target);
            did_work = 1;
        }

        /* Handle recording state transitions */
        int rec_now = atomic_load_explicit(&eng->recording, memory_order_acquire);
        if (rec_now && !was_recording) {
            disk_open_rec_files(eng, cur_dir);
            was_recording = 1;
            did_work = 1;
        } else if (!rec_now && was_recording) {
            /* Drain remaining samples from rings before closing WAV headers */
            for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
                track_state_t *tr = &eng->tracks[i];
                if (!tr->rec_fp) continue;
                uint32_t n;
                while ((n = rec_ring_read(&tr->rec_ring, io_buf, 4096)) > 0) {
                    fwrite(io_buf, sizeof(float), n, tr->rec_fp);
                    tr->rec_frames_written += n;
                    bytes_since_rate += (uint64_t)n * sizeof(float);
                }
            }
            disk_close_rec_files(eng);
            was_recording = 0;
            /* Re-open playback files so the freshly recorded take can immediately play back! */
            uint64_t pos = atomic_load_explicit(&eng->position_frames, memory_order_acquire);
            disk_open_play_files(eng, cur_dir, pos);
            did_work = 1;
        }

        /* Drain recording rings to disk */
        if (was_recording) {
            for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
                track_state_t *tr = &eng->tracks[i];
                if (!tr->rec_fp) continue;
                uint32_t n = rec_ring_read(&tr->rec_ring, io_buf, 4096);
                if (n > 0) {
                    fwrite(io_buf, sizeof(float), n, tr->rec_fp);
                    tr->rec_frames_written += n;
                    bytes_since_rate += (uint64_t)n * sizeof(float);
                    did_work = 1;
                }
            }
        }

        /* Refill playback rings from disk */
        for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
            track_state_t *tr = &eng->tracks[i];
            if (!tr->play_fp) continue;
            uint32_t w = atomic_load_explicit(&tr->play_ring.wpos, memory_order_relaxed);
            uint32_t rd = atomic_load_explicit(&tr->play_ring.rpos, memory_order_acquire);
            uint32_t space = PLAY_RING_CAP - (w - rd);
            if (space >= 4096 && tr->play_file_frame < tr->play_total_frames) {
                uint64_t rem = tr->play_total_frames - tr->play_file_frame;
                uint32_t to_read = rem < 4096 ? (uint32_t)rem : 4096;
                size_t got = fread(io_buf, sizeof(float), to_read, tr->play_fp);
                if (got > 0) {
                    play_ring_write(&tr->play_ring, io_buf, (uint32_t)got);
                    tr->play_file_frame += (uint64_t)got;
                    did_work = 1;
                }
            }
        }

        /* Update disk write MB/s telemetry every ~250ms */
        struct timespec now_ts;
        clock_gettime(CLOCK_MONOTONIC, &now_ts);
        double dt = (double)(now_ts.tv_sec - last_rate_ts.tv_sec) +
                    (double)(now_ts.tv_nsec - last_rate_ts.tv_nsec) * 1e-9;
        if (dt >= 0.25) {
            double mbps = ((double)bytes_since_rate / (1024.0 * 1024.0)) / dt;
            atomic_store_explicit(&eng->disk_write_mbps, mbps, memory_order_relaxed);
            bytes_since_rate = 0;
            last_rate_ts = now_ts;
        }

        /* Acknowledge explicit test flush */
        int freq = atomic_load_explicit(&eng->disk_flush_req, memory_order_acquire);
        if (freq != atomic_load_explicit(&eng->disk_flush_ack, memory_order_relaxed) && !did_work) {
            atomic_store_explicit(&eng->disk_flush_ack, freq, memory_order_release);
        }

        if (!did_work) {
            struct timespec sl = { 0, 2000000L }; /* 2 ms sleep */
            nanosleep(&sl, NULL);
        }
    }

    if (was_recording) disk_close_rec_files(eng);
    disk_close_play_files(eng);
    return NULL;
}

/* --------------------------------------------------------------------------
 * Native libpipewire-0.3 Integration (Thread Loop + Registry + Filter)
 * -------------------------------------------------------------------------- */

static int parse_aux_index(const char *port_name) {
    const char *p = strstr(port_name, "AUX");
    if (!p) return -1;
    char *end = NULL;
    long v = strtol(p + 3, &end, 10);
    if (end == p + 3 || v < 0 || v > 128) return -1;
    return (int)v;
}

static int cmp_sources(const void *a, const void *b) {
    const pw_source_entry_t *sa = (const pw_source_entry_t *)a;
    const pw_source_entry_t *sb = (const pw_source_entry_t *)b;
    if (sa->sort_key != sb->sort_key) return sa->sort_key - sb->sort_key;
    return strcmp(sa->label, sb->label);
}

static void rebuild_graph_catalog_locked(deftape_engine_t *eng) {
    eng->source_count = 0;
    eng->sink_count = 0;

    for (int ni = 0; ni < eng->node_count; ni++) {
        pw_graph_node_t *nd = &eng->nodes[ni];
        if (nd->id == eng->filter_node_id) continue;

        if (nd->is_sink && eng->sink_count < DEFTAPE_MAX_PW_SINKS) {
            pw_sink_entry_t *se = &eng->sinks[eng->sink_count++];
            se->node_id = nd->id;
            se->is_af16rig = nd->is_af16rig;
            snprintf(se->label, sizeof(se->label), "%s",
                     nd->desc[0] ? nd->desc : nd->name);
        }

        if (!(nd->is_source || nd->is_app_stream || nd->is_sink)) continue;

        for (int pi = 0; pi < eng->port_count; pi++) {
            pw_graph_port_t *pt = &eng->ports[pi];
            if (pt->node_id != nd->id || !pt->is_output) continue;
            int is_mon = (strstr(pt->name, "monitor_") != NULL);
            /* For plain sinks, only expose monitor ports (as loopback capture options).
             * For sources/app streams, skip redundant monitor ports. */
            if (nd->is_sink && !nd->is_source && !nd->is_app_stream) {
                if (!is_mon) continue;
            } else if (is_mon) {
                continue;
            }
            if (eng->source_count >= DEFTAPE_MAX_PW_SOURCES) break;

            pw_source_entry_t *src = &eng->sources[eng->source_count++];
            src->node_id = nd->id;
            src->port_id = pt->id;
            src->is_af16rig = (nd->is_af16rig && !is_mon) ? 1 : 0;
            snprintf(src->port_name, sizeof(src->port_name), "%s", pt->name);

            if (nd->is_af16rig && !is_mon) {
                int aux = parse_aux_index(pt->name);
                if (aux >= 0 && aux < 16) {
                    src->kind = DEFTAPE_SRC_HW_ANALOG;
                    src->sort_key = 100 + aux;
                    snprintf(src->label, sizeof(src->label), "16Rig AUX%d", aux);
                } else if (aux >= 16 && aux < 32) {
                    src->kind = DEFTAPE_SRC_HW_ADAT;
                    src->sort_key = 100 + aux;
                    snprintf(src->label, sizeof(src->label), "16Rig ADAT%d", aux - 15);
                } else if (aux >= 32) {
                    src->kind = DEFTAPE_SRC_HW_LOOPBACK;
                    src->sort_key = 100 + aux;
                    snprintf(src->label, sizeof(src->label), "16Rig LOOP%d", aux - 31);
                } else {
                    src->kind = DEFTAPE_SRC_HW_ANALOG;
                    src->sort_key = 150;
                    snprintf(src->label, sizeof(src->label), "16Rig %s", pt->name);
                }
            } else if (nd->is_app_stream) {
                src->kind = DEFTAPE_SRC_PW_APP;
                src->sort_key = 500 + (int)(nd->id % 400);
                const char *an = nd->app[0] ? nd->app : (nd->desc[0] ? nd->desc : nd->name);
                const char *ch = strstr(pt->name, "FL") ? "L"
                               : (strstr(pt->name, "FR") ? "R" : pt->name);
                snprintf(src->label, sizeof(src->label), "PW:%.20s %s", an, ch);
            } else if (is_mon) {
                src->kind = DEFTAPE_SRC_PW_APP;
                src->sort_key = 800 + (int)(nd->id % 200);
                const char *dn = nd->desc[0] ? nd->desc : nd->name;
                const char *ch = strstr(pt->name, "FL") ? "L"
                               : (strstr(pt->name, "FR") ? "R" : pt->name);
                snprintf(src->label, sizeof(src->label), "Mon:%.18s %s", dn, ch);
            } else {
                src->kind = DEFTAPE_SRC_HW_ANALOG;
                src->sort_key = 300;
                const char *dn = nd->desc[0] ? nd->desc : nd->name;
                snprintf(src->label, sizeof(src->label), "%.18s:%s", dn, pt->name);
            }
        }
    }

    if (eng->source_count > 1) {
        qsort(eng->sources, (size_t)eng->source_count, sizeof(pw_source_entry_t), cmp_sources);
    }
}

static void on_registry_global(void *data, uint32_t id, uint32_t permissions,
                               const char *type, uint32_t version,
                               const struct spa_dict *props) {
    (void)permissions;
    (void)version;
    deftape_engine_t *eng = (deftape_engine_t *)data;
    if (!props) return;

    pthread_mutex_lock(&eng->graph_mu);
    if (strcmp(type, PW_TYPE_INTERFACE_Node) == 0) {
        const char *mc = spa_dict_lookup(props, PW_KEY_MEDIA_CLASS);
        const char *nn = spa_dict_lookup(props, PW_KEY_NODE_NAME);
        const char *nd = spa_dict_lookup(props, PW_KEY_NODE_DESCRIPTION);
        const char *an = spa_dict_lookup(props, PW_KEY_APP_NAME);
        if (mc && strstr(mc, "Audio") != NULL && eng->node_count < MAX_GRAPH_NODES) {
            pw_graph_node_t *node = &eng->nodes[eng->node_count++];
            memset(node, 0, sizeof(*node));
            node->id = id;
            node->is_source = (strstr(mc, "Audio/Source") != NULL);
            node->is_sink = (strstr(mc, "Audio/Sink") != NULL);
            node->is_app_stream = (strstr(mc, "Stream/Output/Audio") != NULL);
            if (nn) snprintf(node->name, sizeof(node->name), "%s", nn);
            if (nd) snprintf(node->desc, sizeof(node->desc), "%s", nd);
            if (an) snprintf(node->app, sizeof(node->app), "%s", an);
            node->is_af16rig = (strstr(node->name, "AF16Rig") != NULL ||
                                strstr(node->desc, "AF16Rig") != NULL);
            rebuild_graph_catalog_locked(eng);
        }
    } else if (strcmp(type, PW_TYPE_INTERFACE_Port) == 0) {
        const char *dir = spa_dict_lookup(props, PW_KEY_PORT_DIRECTION);
        const char *nid_s = spa_dict_lookup(props, PW_KEY_NODE_ID);
        const char *pn = spa_dict_lookup(props, PW_KEY_PORT_NAME);
        const char *pa = spa_dict_lookup(props, PW_KEY_PORT_ALIAS);
        if (dir && nid_s && pn && eng->port_count < MAX_GRAPH_PORTS) {
            pw_graph_port_t *pt = &eng->ports[eng->port_count++];
            memset(pt, 0, sizeof(*pt));
            pt->id = id;
            pt->node_id = (uint32_t)strtoul(nid_s, NULL, 10);
            pt->is_output = (strcmp(dir, "out") == 0);
            snprintf(pt->name, sizeof(pt->name), "%s", pn);
            if (pa) snprintf(pt->alias, sizeof(pt->alias), "%s", pa);
            pt->channel_idx = parse_aux_index(pn);
            rebuild_graph_catalog_locked(eng);
        }
    }
    pthread_mutex_unlock(&eng->graph_mu);
}

static void on_registry_global_remove(void *data, uint32_t id) {
    deftape_engine_t *eng = (deftape_engine_t *)data;
    pthread_mutex_lock(&eng->graph_mu);
    for (int i = 0; i < eng->node_count; i++) {
        if (eng->nodes[i].id == id) {
            eng->nodes[i] = eng->nodes[--eng->node_count];
            break;
        }
    }
    for (int i = 0; i < eng->port_count; i++) {
        if (eng->ports[i].id == id) {
            eng->ports[i] = eng->ports[--eng->port_count];
            break;
        }
    }
    rebuild_graph_catalog_locked(eng);
    pthread_mutex_unlock(&eng->graph_mu);
}

static const struct pw_registry_events registry_events = {
    PW_VERSION_REGISTRY_EVENTS,
    .global = on_registry_global,
    .global_remove = on_registry_global_remove,
};

static void on_filter_state_changed(void *data, enum pw_filter_state old,
                                    enum pw_filter_state state, const char *error) {
    (void)old;
    (void)error;
    deftape_engine_t *eng = (deftape_engine_t *)data;
    if (state == PW_FILTER_STATE_PAUSED || state == PW_FILTER_STATE_STREAMING) {
        eng->filter_node_id = pw_filter_get_node_id(eng->pw_filter);
        atomic_store_explicit(&eng->pw_connected, 1, memory_order_release);
    } else if (state == PW_FILTER_STATE_ERROR || state == PW_FILTER_STATE_UNCONNECTED) {
        atomic_store_explicit(&eng->pw_connected, 0, memory_order_release);
    }
}

static void on_filter_process(void *data, struct spa_io_position *position) {
    deftape_engine_t *eng = (deftape_engine_t *)data;
    uint32_t nframes = position ? position->clock.duration : 0;
    if (nframes == 0) return;
    if (position && position->clock.rate.denom > 0) {
        atomic_store_explicit(&eng->sample_rate, position->clock.rate.denom, memory_order_relaxed);
    }

    const float *in_ptrs[DEFTAPE_MAX_TRACKS];
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        in_ptrs[i] = eng->tracks[i].pw_port
            ? (const float *)pw_filter_get_dsp_buffer(eng->tracks[i].pw_port, nframes)
            : NULL;
    }
    float *out_l = eng->pw_out_l ? (float *)pw_filter_get_dsp_buffer(eng->pw_out_l, nframes) : NULL;
    float *out_r = eng->pw_out_r ? (float *)pw_filter_get_dsp_buffer(eng->pw_out_r, nframes) : NULL;
    float *aux_l[DEFTAPE_MAX_AUX_BUSES];
    float *aux_r[DEFTAPE_MAX_AUX_BUSES];
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        aux_l[b] = eng->pw_aux_l[b] ? (float *)pw_filter_get_dsp_buffer(eng->pw_aux_l[b], nframes) : NULL;
        aux_r[b] = eng->pw_aux_r[b] ? (float *)pw_filter_get_dsp_buffer(eng->pw_aux_r[b], nframes) : NULL;
    }

    process_dsp_block(eng, in_ptrs, out_l, out_r, aux_l, aux_r, nframes);
}

static const struct pw_filter_events filter_events = {
    PW_VERSION_FILTER_EVENTS,
    .state_changed = on_filter_state_changed,
    .process = on_filter_process,
};

static struct pw_proxy *create_pw_link_locked(deftape_engine_t *eng,
                                              uint32_t out_node, uint32_t out_port,
                                              uint32_t in_node, uint32_t in_port,
                                              int passive) {
    if (!eng->pw_core || out_node == 0 || out_port == 0 || in_node == 0 || in_port == 0) {
        return NULL;
    }
    struct pw_properties *props = pw_properties_new(
        PW_KEY_LINK_OUTPUT_NODE, NULL,
        PW_KEY_LINK_OUTPUT_PORT, NULL,
        PW_KEY_LINK_INPUT_NODE, NULL,
        PW_KEY_LINK_INPUT_PORT, NULL,
        PW_KEY_LINK_PASSIVE, passive ? "true" : "false",
        PW_KEY_OBJECT_LINGER, "false",
        NULL);
    pw_properties_setf(props, PW_KEY_LINK_OUTPUT_NODE, "%u", out_node);
    pw_properties_setf(props, PW_KEY_LINK_OUTPUT_PORT, "%u", out_port);
    pw_properties_setf(props, PW_KEY_LINK_INPUT_NODE, "%u", in_node);
    pw_properties_setf(props, PW_KEY_LINK_INPUT_PORT, "%u", in_port);
    struct pw_proxy *proxy = pw_core_create_object(
        eng->pw_core, "link-factory", PW_TYPE_INTERFACE_Link,
        PW_VERSION_LINK, &props->dict, 0);
    pw_properties_free(props);
    return proxy;
}

static int find_filter_port_ids_locked(deftape_engine_t *eng, uint32_t *out_l_id, uint32_t *out_r_id) {
    if (eng->filter_node_id == 0) return -1;
    int found = 0;
    pthread_mutex_lock(&eng->graph_mu);
    for (int i = 0; i < eng->port_count; i++) {
        pw_graph_port_t *pt = &eng->ports[i];
        if (pt->node_id != eng->filter_node_id) continue;
        if (!pt->is_output && strncmp(pt->name, "in_", 3) == 0) {
            int idx = atoi(pt->name + 3);
            if (idx >= 0 && idx < DEFTAPE_MAX_TRACKS) {
                eng->tracks[idx].pw_port_id = pt->id;
                found++;
            }
        } else if (pt->is_output && strcmp(pt->name, "out_L") == 0) {
            if (out_l_id) *out_l_id = pt->id;
        } else if (pt->is_output && strcmp(pt->name, "out_R") == 0) {
            if (out_r_id) *out_r_id = pt->id;
        }
    }
    pthread_mutex_unlock(&eng->graph_mu);
    return found;
}

static int find_aux_filter_port_ids_locked(deftape_engine_t *eng, int bus,
                                           uint32_t *aux_l_id, uint32_t *aux_r_id) {
    if (eng->filter_node_id == 0 || bus < 0 || bus >= DEFTAPE_MAX_AUX_BUSES) return -1;
    char nl[16], nr[16];
    snprintf(nl, sizeof(nl), "aux%d_L", bus + 1);
    snprintf(nr, sizeof(nr), "aux%d_R", bus + 1);
    uint32_t fl = 0, fr = 0;
    pthread_mutex_lock(&eng->graph_mu);
    for (int i = 0; i < eng->port_count; i++) {
        pw_graph_port_t *pt = &eng->ports[i];
        if (pt->node_id != eng->filter_node_id || !pt->is_output) continue;
        if (strcmp(pt->name, nl) == 0) fl = pt->id;
        else if (strcmp(pt->name, nr) == 0) fr = pt->id;
    }
    pthread_mutex_unlock(&eng->graph_mu);
    if (aux_l_id) *aux_l_id = fl;
    if (aux_r_id) *aux_r_id = fr;
    return (fl && fr) ? 0 : -1;
}

static int pw_engine_init(deftape_engine_t *eng) {
    pw_init(NULL, NULL);

    eng->pw_loop = pw_thread_loop_new("deftape-pw", NULL);
    if (!eng->pw_loop) return -1;

    eng->pw_ctx = pw_context_new(pw_thread_loop_get_loop(eng->pw_loop), NULL, 0);
    if (!eng->pw_ctx) return -1;

    pw_thread_loop_lock(eng->pw_loop);

    eng->pw_core = pw_context_connect(eng->pw_ctx, NULL, 0);
    if (!eng->pw_core) {
        pw_thread_loop_unlock(eng->pw_loop);
        return -1;
    }

    eng->pw_registry = pw_core_get_registry(eng->pw_core, PW_VERSION_REGISTRY, 0);
    pw_registry_add_listener(eng->pw_registry, &eng->registry_listener, &registry_events, eng);

    struct pw_properties *fprops = pw_properties_new(
        PW_KEY_MEDIA_TYPE, "Audio",
        PW_KEY_MEDIA_CATEGORY, "Duplex",
        PW_KEY_MEDIA_ROLE, "Production",
        PW_KEY_NODE_NAME, "deftape-engine",
        PW_KEY_NODE_DESCRIPTION, "DEFTAPE Portastudio 3240",
        PW_KEY_NODE_ALWAYS_PROCESS, "true",
        PW_KEY_NODE_FORCE_RATE, "48000",
        NULL);

    eng->pw_filter = pw_filter_new(eng->pw_core, "DEFTAPE", fprops);
    if (!eng->pw_filter) {
        pw_thread_loop_unlock(eng->pw_loop);
        return -1;
    }

    pw_filter_add_listener(eng->pw_filter, &eng->filter_listener, &filter_events, eng);

    /* Add 36 DSP float mono input ports with human-readable PipeWire aliases */
    char pname[32];
    char palias[64];
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        snprintf(pname, sizeof(pname), "in_%02d", i);
        if (i < 16) {
            snprintf(palias, sizeof(palias), "DEFTAPE: Analog %02d", i + 1);
        } else if (i < 32) {
            snprintf(palias, sizeof(palias), "DEFTAPE: ADAT %02d", i - 15);
        } else {
            snprintf(palias, sizeof(palias), "DEFTAPE: PW App %d", i - 31);
        }
        filter_port_data_t *pd = pw_filter_add_port(
            eng->pw_filter,
            PW_DIRECTION_INPUT,
            PW_FILTER_PORT_FLAG_MAP_BUFFERS,
            sizeof(filter_port_data_t),
            pw_properties_new(
                PW_KEY_FORMAT_DSP, "32 bit float mono audio",
                PW_KEY_PORT_NAME, pname,
                PW_KEY_PORT_ALIAS, palias,
                NULL),
            NULL, 0);
        if (pd) {
            pd->track_idx = i;
            pd->is_output = 0;
            eng->tracks[i].pw_port = pd;
        }
    }

    /* Add stereo master output ports */
    filter_port_data_t *pdl = pw_filter_add_port(
        eng->pw_filter,
        PW_DIRECTION_OUTPUT,
        PW_FILTER_PORT_FLAG_MAP_BUFFERS,
        sizeof(filter_port_data_t),
        pw_properties_new(
            PW_KEY_FORMAT_DSP, "32 bit float mono audio",
            PW_KEY_PORT_NAME, "out_L",
            PW_KEY_AUDIO_CHANNEL, "FL",
            NULL),
        NULL, 0);
    if (pdl) { pdl->track_idx = -1; pdl->is_output = 1; pdl->output_ch = 0; eng->pw_out_l = pdl; }

    filter_port_data_t *pdr = pw_filter_add_port(
        eng->pw_filter,
        PW_DIRECTION_OUTPUT,
        PW_FILTER_PORT_FLAG_MAP_BUFFERS,
        sizeof(filter_port_data_t),
        pw_properties_new(
            PW_KEY_FORMAT_DSP, "32 bit float mono audio",
            PW_KEY_PORT_NAME, "out_R",
            PW_KEY_AUDIO_CHANNEL, "FR",
            NULL),
        NULL, 0);
    if (pdr) { pdr->track_idx = -1; pdr->is_output = 1; pdr->output_ch = 1; eng->pw_out_r = pdr; }

    /* Add 8 Stereo/Mono Aux Send output port pairs (Aux 1=Octa A/B, Aux 2=Octa C/D, Aux 3=Reverb, Aux 4..8) */
    static const char *aux_l_names[DEFTAPE_MAX_AUX_BUSES] = {
        "aux1_L", "aux2_L", "aux3_L", "aux4_L", "aux5_L", "aux6_L", "aux7_L", "aux8_L"
    };
    static const char *aux_r_names[DEFTAPE_MAX_AUX_BUSES] = {
        "aux1_R", "aux2_R", "aux3_R", "aux4_R", "aux5_R", "aux6_R", "aux7_R", "aux8_R"
    };
    static const char *aux_l_aliases[DEFTAPE_MAX_AUX_BUSES] = {
        "DEFTAPE: Octa A (Aux1 L)", "DEFTAPE: Octa C (Aux2 L)", "DEFTAPE: Reverb L (Aux3 L)",
        "DEFTAPE: Aux4 L", "DEFTAPE: Aux5 L", "DEFTAPE: Aux6 L", "DEFTAPE: Aux7 L", "DEFTAPE: Aux8 L"
    };
    static const char *aux_r_aliases[DEFTAPE_MAX_AUX_BUSES] = {
        "DEFTAPE: Octa B (Aux1 R)", "DEFTAPE: Octa D (Aux2 R)", "DEFTAPE: Reverb R (Aux3 R)",
        "DEFTAPE: Aux4 R", "DEFTAPE: Aux5 R", "DEFTAPE: Aux6 R", "DEFTAPE: Aux7 R", "DEFTAPE: Aux8 R"
    };
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        filter_port_data_t *al = pw_filter_add_port(
            eng->pw_filter,
            PW_DIRECTION_OUTPUT,
            PW_FILTER_PORT_FLAG_MAP_BUFFERS,
            sizeof(filter_port_data_t),
            pw_properties_new(
                PW_KEY_FORMAT_DSP, "32 bit float mono audio",
                PW_KEY_PORT_NAME, aux_l_names[b],
                PW_KEY_PORT_ALIAS, aux_l_aliases[b],
                NULL),
            NULL, 0);
        if (al) { al->track_idx = -2 - b; al->is_output = 1; al->output_ch = 0; eng->pw_aux_l[b] = al; }

        filter_port_data_t *ar = pw_filter_add_port(
            eng->pw_filter,
            PW_DIRECTION_OUTPUT,
            PW_FILTER_PORT_FLAG_MAP_BUFFERS,
            sizeof(filter_port_data_t),
            pw_properties_new(
                PW_KEY_FORMAT_DSP, "32 bit float mono audio",
                PW_KEY_PORT_NAME, aux_r_names[b],
                PW_KEY_PORT_ALIAS, aux_r_aliases[b],
                NULL),
            NULL, 0);
        if (ar) { ar->track_idx = -2 - b; ar->is_output = 1; ar->output_ch = 1; eng->pw_aux_r[b] = ar; }
    }

    if (pw_filter_connect(eng->pw_filter, PW_FILTER_FLAG_RT_PROCESS, NULL, 0) < 0) {
        pw_thread_loop_unlock(eng->pw_loop);
        return -1;
    }

    pw_thread_loop_unlock(eng->pw_loop);
    if (pw_thread_loop_start(eng->pw_loop) < 0) return -1;

    /* Wait briefly (up to 350ms) for PipeWire registry & filter node id to settle */
    for (int k = 0; k < 35; k++) {
        uint32_t ol = 0, or_ = 0;
        pw_thread_loop_lock(eng->pw_loop);
        int found = find_filter_port_ids_locked(eng, &ol, &or_);
        pw_thread_loop_unlock(eng->pw_loop);
        if (atomic_load(&eng->pw_connected) && found >= DEFTAPE_MAX_TRACKS && ol && or_) {
            break;
        }
        struct timespec sl = { 0, 10000000L }; /* 10ms */
        nanosleep(&sl, NULL);
    }

    deftape_auto_patch_rig(eng);
    return 0;
}

/* --------------------------------------------------------------------------
 * Public C ABI Implementation
 * -------------------------------------------------------------------------- */

static void *pw_setup_thread_main(void *arg);
static void *tuner_thread_main(void *arg);

static deftape_engine_t *deftape_create_impl(int enable_pipewire) {
    deftape_engine_t *eng = (deftape_engine_t *)calloc(1, sizeof(deftape_engine_t));
    if (!eng) return NULL;

    eng->use_pipewire = enable_pipewire ? 1 : 0;
    atomic_store(&eng->sample_rate, DEFTAPE_SAMPLE_RATE);
    atomic_store(&eng->master_gain, 0.75f);
    atomic_store(&eng->tuner_enabled, 0);
    atomic_store(&eng->tuner_audition, 0);
    atomic_store(&eng->tuner_ref_on, 0);
    atomic_store(&eng->tuner_ref_hz, 440.0f);
    for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
        atomic_store(&eng->tuner_tracks[s], s);
    }
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        atomic_store(&eng->aux_gain[b], 1.0f);
        atomic_store(&eng->aux_pre[b], 1);  /* Pre-fader default so live modular sends work even with MON off */
        atomic_store(&eng->aux_mono[b], 0); /* Stereo pair default */
        atomic_store(&eng->aux_return_track[b], -1);
        /* Default routes: Aux1=Out 3-4 (Octa A/B), Aux2=Out 5-6 (Octa C/D), Aux3=Out 7-8 (Reverb), Aux4..8=OFF */
        atomic_store(&eng->aux_out_pair[b], b < 3 ? (2 + b * 2) : -1);
    }
    pthread_mutex_init(&eng->take_mu, NULL);
    pthread_mutex_init(&eng->graph_mu, NULL);

    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        track_state_t *tr = &eng->tracks[i];
        atomic_store(&tr->gain, 0.76f);
        atomic_store(&tr->trim, 0.50f);
        atomic_store(&tr->pan, 0.0f);
        /* Safe default: software MON off on all hardware channels */
        atomic_store(&tr->mon, 0);
        snprintf(tr->source_label, sizeof(tr->source_label), "Unpatched");
    }

    atomic_store(&eng->disk_running, 1);
    pthread_create(&eng->disk_thread, NULL, disk_thread_main, eng);

    atomic_store(&eng->tuner_thread_running, 1);
    if (pthread_create(&eng->tuner_thread, NULL, tuner_thread_main, eng) == 0) {
        eng->tuner_thread_started = 1;
    }

    if (eng->use_pipewire) {
        atomic_store(&eng->pw_setup_running, 1);
        atomic_store(&eng->pw_ready, 0);
        if (pthread_create(&eng->pw_setup_thread, NULL, pw_setup_thread_main, eng) == 0) {
            eng->pw_setup_started = 1;
        }
    } else {
        atomic_store(&eng->pw_ready, 1);
        snprintf(eng->status_text, sizeof(eng->status_text), "Offline engine (48kHz 32f)");
    }

    return eng;
}

deftape_engine_t *deftape_create(int enable_pipewire) {
    return deftape_create_impl(enable_pipewire);
}

deftape_engine_t *deftape_create_async(int enable_pipewire) {
    return deftape_create_impl(enable_pipewire);
}

void deftape_destroy(deftape_engine_t *eng) {
    if (!eng) return;

    atomic_store(&eng->recording, 0);
    atomic_store(&eng->playing, 0);

    if (eng->pw_setup_started) {
        atomic_store(&eng->pw_setup_running, 0);
        pthread_join(eng->pw_setup_thread, NULL);
        eng->pw_setup_started = 0;
    }

    if (eng->pw_loop) {
        pw_thread_loop_stop(eng->pw_loop);
        for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
            if (eng->tracks[i].pw_link) {
                pw_proxy_destroy(eng->tracks[i].pw_link);
                eng->tracks[i].pw_link = NULL;
            }
        }
        if (eng->pw_out_link_l) pw_proxy_destroy(eng->pw_out_link_l);
        if (eng->pw_out_link_r) pw_proxy_destroy(eng->pw_out_link_r);
        for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
            if (eng->pw_aux_link_l[b]) pw_proxy_destroy(eng->pw_aux_link_l[b]);
            if (eng->pw_aux_link_r[b]) pw_proxy_destroy(eng->pw_aux_link_r[b]);
        }
        if (eng->pw_filter) pw_filter_destroy(eng->pw_filter);
        if (eng->pw_registry) pw_proxy_destroy((struct pw_proxy *)eng->pw_registry);
        if (eng->pw_core) pw_core_disconnect(eng->pw_core);
        if (eng->pw_ctx) pw_context_destroy(eng->pw_ctx);
        pw_thread_loop_destroy(eng->pw_loop);
    }

    if (eng->tuner_thread_started) {
        atomic_store(&eng->tuner_thread_running, 0);
        pthread_join(eng->tuner_thread, NULL);
        eng->tuner_thread_started = 0;
    }

    atomic_store(&eng->disk_running, 0);
    pthread_join(eng->disk_thread, NULL);

    pthread_mutex_destroy(&eng->take_mu);
    pthread_mutex_destroy(&eng->graph_mu);
    free(eng);
}

int deftape_is_pipewire_connected(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->pw_connected, memory_order_acquire) : 0;
}

int deftape_wait_ready(deftape_engine_t *eng, int timeout_ms) {
    if (!eng) return 0;
    int steps = timeout_ms / 10;
    if (steps < 1) steps = 1;
    for (int i = 0; i < steps; i++) {
        if (atomic_load_explicit(&eng->pw_ready, memory_order_acquire)) return 1;
        struct timespec sl = { 0, 10000000L };
        nanosleep(&sl, NULL);
    }
    return atomic_load_explicit(&eng->pw_ready, memory_order_acquire);
}

uint32_t deftape_get_catalog_gen(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->catalog_gen, memory_order_acquire) : 0;
}

void deftape_request_rescan(deftape_engine_t *eng) {
    if (eng) atomic_fetch_add_explicit(&eng->rescan_req, 1, memory_order_release);
}

uint32_t deftape_sample_rate(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->sample_rate, memory_order_relaxed) : DEFTAPE_SAMPLE_RATE;
}

int deftape_set_take_dir(deftape_engine_t *eng, const char *dir_path) {
    if (!eng || !dir_path) return -1;
    pthread_mutex_lock(&eng->take_mu);
    snprintf(eng->take_dir, sizeof(eng->take_dir), "%s", dir_path);
    pthread_mutex_unlock(&eng->take_mu);
    atomic_store_explicit(&eng->position_frames, 0, memory_order_release);
    atomic_fetch_add_explicit(&eng->take_gen, 1, memory_order_release);
    return 0;
}

int deftape_play(deftape_engine_t *eng) {
    if (!eng) return -1;
    if (!atomic_load_explicit(&eng->playing, memory_order_acquire)) {
        uint64_t pos = atomic_load_explicit(&eng->position_frames, memory_order_acquire);
        uint64_t tlen = atomic_load_explicit(&eng->take_length_frames, memory_order_acquire);
        if (tlen > 0 && pos >= tlen) {
            deftape_seek(eng, 0);
        }
    }
    atomic_store_explicit(&eng->playing, 1, memory_order_release);
    return 0;
}

int deftape_stop(deftape_engine_t *eng) {
    if (!eng) return -1;
    atomic_store_explicit(&eng->recording, 0, memory_order_release);
    atomic_store_explicit(&eng->playing, 0, memory_order_release);
    return 0;
}

int deftape_record_start(deftape_engine_t *eng) {
    if (!eng) return -1;
    atomic_store_explicit(&eng->playing, 1, memory_order_release);
    atomic_store_explicit(&eng->recording, 1, memory_order_release);
    return 0;
}

int deftape_record_stop(deftape_engine_t *eng) {
    if (!eng) return -1;
    atomic_store_explicit(&eng->recording, 0, memory_order_release);
    return 0;
}

int deftape_seek(deftape_engine_t *eng, uint64_t frame) {
    if (!eng) return -1;
    atomic_store_explicit(&eng->position_frames, frame, memory_order_release);
    atomic_store_explicit(&eng->seek_target_frame, frame, memory_order_release);
    atomic_fetch_add_explicit(&eng->seek_gen, 1, memory_order_release);
    return 0;
}

int deftape_is_playing(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->playing, memory_order_acquire) : 0;
}

int deftape_is_recording(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->recording, memory_order_acquire) : 0;
}

uint64_t deftape_get_position_frames(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->position_frames, memory_order_relaxed) : 0;
}

uint64_t deftape_get_take_length_frames(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->take_length_frames, memory_order_relaxed) : 0;
}

uint64_t deftape_get_xruns(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->xruns, memory_order_relaxed) : 0;
}

uint64_t deftape_get_process_callbacks(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->process_callbacks, memory_order_relaxed) : 0;
}

double deftape_get_disk_write_mbps(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->disk_write_mbps, memory_order_relaxed) : 0.0;
}

static inline int valid_track(int t) { return t >= 0 && t < DEFTAPE_MAX_TRACKS; }
static inline int valid_aux(int b) { return b >= 0 && b < DEFTAPE_MAX_AUX_BUSES; }

void deftape_set_track_gain(deftape_engine_t *eng, int track, float gain) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].gain, gain, memory_order_relaxed);
}
void deftape_set_track_trim(deftape_engine_t *eng, int track, float trim) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].trim, trim, memory_order_relaxed);
}
void deftape_set_track_pan(deftape_engine_t *eng, int track, float pan) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].pan, pan, memory_order_relaxed);
}
void deftape_set_track_armed(deftape_engine_t *eng, int track, int armed) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].armed, armed ? 1 : 0, memory_order_release);
}
void deftape_set_track_monitor(deftape_engine_t *eng, int track, int mon) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].mon, mon ? 1 : 0, memory_order_relaxed);
}
void deftape_set_track_mute(deftape_engine_t *eng, int track, int mute) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].mute, mute ? 1 : 0, memory_order_relaxed);
}
void deftape_set_track_solo(deftape_engine_t *eng, int track, int solo) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].solo, solo ? 1 : 0, memory_order_relaxed);
}
void deftape_set_track_stereo_head(deftape_engine_t *eng, int track, int stereo_head) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].stereo_head, stereo_head ? 1 : 0, memory_order_relaxed);
}
void deftape_set_track_aux_send(deftape_engine_t *eng, int track, int bus, float level) {
    if (eng && valid_track(track) && valid_aux(bus)) {
        if (level < 0.0f) level = 0.0f;
        if (level > 1.0f) level = 1.0f;
        atomic_store_explicit(&eng->tracks[track].aux_send[bus], level, memory_order_relaxed);
    }
}

void deftape_set_aux_gain(deftape_engine_t *eng, int bus, float gain) {
    if (eng && valid_aux(bus)) {
        if (gain < 0.0f) gain = 0.0f;
        if (gain > 1.5f) gain = 1.5f;
        atomic_store_explicit(&eng->aux_gain[bus], gain, memory_order_relaxed);
    }
}
void deftape_set_aux_pre(deftape_engine_t *eng, int bus, int pre_fader) {
    if (eng && valid_aux(bus)) atomic_store_explicit(&eng->aux_pre[bus], pre_fader ? 1 : 0, memory_order_relaxed);
}
static int link_aux_bus_output(deftape_engine_t *eng, int bus);
void deftape_set_aux_mono(deftape_engine_t *eng, int bus, int mono) {
    if (eng && valid_aux(bus)) {
        atomic_store_explicit(&eng->aux_mono[bus], mono ? 1 : 0, memory_order_relaxed);
        link_aux_bus_output(eng, bus);
    }
}
int deftape_get_aux_mono(deftape_engine_t *eng, int bus) {
    return (eng && valid_aux(bus)) ? atomic_load_explicit(&eng->aux_mono[bus], memory_order_relaxed) : 0;
}
void deftape_set_aux_return_track(deftape_engine_t *eng, int bus, int track_idx) {
    if (eng && valid_aux(bus)) {
        if (track_idx < 0 || track_idx >= DEFTAPE_MAX_TRACKS) track_idx = -1;
        atomic_store_explicit(&eng->aux_return_track[bus], track_idx, memory_order_relaxed);
    }
}
int deftape_get_aux_return_track(deftape_engine_t *eng, int bus) {
    return (eng && valid_aux(bus)) ? atomic_load_explicit(&eng->aux_return_track[bus], memory_order_relaxed) : -1;
}
int deftape_get_aux_out_pair(deftape_engine_t *eng, int bus) {
    return (eng && valid_aux(bus)) ? atomic_load_explicit(&eng->aux_out_pair[bus], memory_order_relaxed) : -1;
}
float deftape_get_aux_peak_l(deftape_engine_t *eng, int bus) {
    return (eng && valid_aux(bus)) ? atomic_load_explicit(&eng->aux_peak_l[bus], memory_order_relaxed) : 0.0f;
}
float deftape_get_aux_peak_r(deftape_engine_t *eng, int bus) {
    return (eng && valid_aux(bus)) ? atomic_load_explicit(&eng->aux_peak_r[bus], memory_order_relaxed) : 0.0f;
}

static int link_aux_bus_output(deftape_engine_t *eng, int bus) {
    if (!eng || !valid_aux(bus) || !eng->pw_loop) return 0;
    int start_aux = atomic_load_explicit(&eng->aux_out_pair[bus], memory_order_relaxed);
    int is_mono = atomic_load_explicit(&eng->aux_mono[bus], memory_order_relaxed);

    pw_thread_loop_lock(eng->pw_loop);
    if (eng->pw_aux_link_l[bus]) { pw_proxy_destroy(eng->pw_aux_link_l[bus]); eng->pw_aux_link_l[bus] = NULL; }
    if (eng->pw_aux_link_r[bus]) { pw_proxy_destroy(eng->pw_aux_link_r[bus]); eng->pw_aux_link_r[bus] = NULL; }
    pw_thread_loop_unlock(eng->pw_loop);

    if (start_aux < 0) return 0;

    /* Prefer the AF16Rig multichannel sink if present, otherwise the selected sink */
    uint32_t target_sink = 0;
    uint32_t dst_l = 0, dst_r = 0;
    char want_l[32], want_r[32];
    snprintf(want_l, sizeof(want_l), "playback_AUX%d", start_aux);
    snprintf(want_r, sizeof(want_r), "playback_AUX%d", start_aux + 1);

    pthread_mutex_lock(&eng->graph_mu);
    for (int i = 0; i < eng->sink_count; i++) {
        if (eng->sinks[i].is_af16rig) { target_sink = eng->sinks[i].node_id; break; }
    }
    if (!target_sink) target_sink = eng->selected_sink_id;
    if (target_sink) {
        for (int i = 0; i < eng->port_count; i++) {
            pw_graph_port_t *pt = &eng->ports[i];
            if (pt->node_id != target_sink || pt->is_output) continue;
            if (strcmp(pt->name, want_l) == 0) dst_l = pt->id;
            else if (!is_mono && strcmp(pt->name, want_r) == 0) dst_r = pt->id;
        }
    }
    pthread_mutex_unlock(&eng->graph_mu);

    if (!target_sink || !dst_l || (!is_mono && !dst_r)) return -1;

    pw_thread_loop_lock(eng->pw_loop);
    uint32_t src_l = 0, src_r = 0;
    if (find_aux_filter_port_ids_locked(eng, bus, &src_l, &src_r) == 0 && src_l) {
        /* Passive=1 so an unlinked or standby aux sink never stalls DEFTAPE's master clock */
        eng->pw_aux_link_l[bus] = create_pw_link_locked(eng, eng->filter_node_id, src_l, target_sink, dst_l, 1);
        if (!is_mono && src_r && dst_r) {
            eng->pw_aux_link_r[bus] = create_pw_link_locked(eng, eng->filter_node_id, src_r, target_sink, dst_r, 1);
        }
    }
    pw_thread_loop_unlock(eng->pw_loop);
    return (eng->pw_aux_link_l[bus] && (is_mono || eng->pw_aux_link_r[bus])) ? 0 : -1;
}

int deftape_set_aux_out_pair(deftape_engine_t *eng, int bus, int start_aux_idx) {
    if (!eng || !valid_aux(bus)) return -1;
    if (start_aux_idx < 0) start_aux_idx = -1;
    else if (start_aux_idx > 33) start_aux_idx = 33;
    atomic_store_explicit(&eng->aux_out_pair[bus], start_aux_idx, memory_order_relaxed);
    return link_aux_bus_output(eng, bus);
}

void deftape_set_master_gain(deftape_engine_t *eng, float gain) {
    if (eng) atomic_store_explicit(&eng->master_gain, gain, memory_order_relaxed);
}
void deftape_set_master_dim(deftape_engine_t *eng, int dim) {
    if (eng) atomic_store_explicit(&eng->master_dim, dim ? 1 : 0, memory_order_relaxed);
}
void deftape_set_master_mono(deftape_engine_t *eng, int mono) {
    if (eng) atomic_store_explicit(&eng->master_mono, mono ? 1 : 0, memory_order_relaxed);
}

float deftape_get_track_peak(deftape_engine_t *eng, int track) {
    return (eng && valid_track(track)) ? atomic_load_explicit(&eng->tracks[track].peak, memory_order_relaxed) : 0.0f;
}
float deftape_get_track_rms(deftape_engine_t *eng, int track) {
    return (eng && valid_track(track)) ? atomic_load_explicit(&eng->tracks[track].rms, memory_order_relaxed) : 0.0f;
}
int deftape_get_track_clipped(deftape_engine_t *eng, int track) {
    return (eng && valid_track(track)) ? atomic_load_explicit(&eng->tracks[track].clipped, memory_order_relaxed) : 0;
}
void deftape_clear_track_clip(deftape_engine_t *eng, int track) {
    if (eng && valid_track(track)) atomic_store_explicit(&eng->tracks[track].clipped, 0, memory_order_relaxed);
}
void deftape_clear_all_clips(deftape_engine_t *eng) {
    if (!eng) return;
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        atomic_store_explicit(&eng->tracks[i].clipped, 0, memory_order_relaxed);
    }
}
float deftape_get_master_peak_l(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->master_peak_l, memory_order_relaxed) : 0.0f;
}
float deftape_get_master_peak_r(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->master_peak_r, memory_order_relaxed) : 0.0f;
}

int deftape_pw_source_count(deftape_engine_t *eng) {
    if (!eng) return 0;
    pthread_mutex_lock(&eng->graph_mu);
    int n = eng->source_count;
    pthread_mutex_unlock(&eng->graph_mu);
    return n;
}

int deftape_pw_source_info(deftape_engine_t *eng, int index,
                           uint32_t *out_node_id, uint32_t *out_port_id,
                           int *out_kind,
                           char *out_label, int label_cap,
                           char *out_port_name, int port_cap) {
    if (!eng || index < 0) return -1;
    pthread_mutex_lock(&eng->graph_mu);
    if (index >= eng->source_count) {
        pthread_mutex_unlock(&eng->graph_mu);
        return -1;
    }
    pw_source_entry_t *s = &eng->sources[index];
    if (out_node_id) *out_node_id = s->node_id;
    if (out_port_id) *out_port_id = s->port_id;
    if (out_kind) *out_kind = s->kind;
    if (out_label && label_cap > 0) snprintf(out_label, (size_t)label_cap, "%s", s->label);
    if (out_port_name && port_cap > 0) snprintf(out_port_name, (size_t)port_cap, "%s", s->port_name);
    pthread_mutex_unlock(&eng->graph_mu);
    return 0;
}

int deftape_pw_sink_count(deftape_engine_t *eng) {
    if (!eng) return 0;
    pthread_mutex_lock(&eng->graph_mu);
    int n = eng->sink_count;
    pthread_mutex_unlock(&eng->graph_mu);
    return n;
}

int deftape_pw_sink_info(deftape_engine_t *eng, int index,
                         uint32_t *out_node_id,
                         char *out_label, int label_cap) {
    if (!eng || index < 0) return -1;
    pthread_mutex_lock(&eng->graph_mu);
    if (index >= eng->sink_count) {
        pthread_mutex_unlock(&eng->graph_mu);
        return -1;
    }
    pw_sink_entry_t *s = &eng->sinks[index];
    if (out_node_id) *out_node_id = s->node_id;
    if (out_label && label_cap > 0) snprintf(out_label, (size_t)label_cap, "%s", s->label);
    pthread_mutex_unlock(&eng->graph_mu);
    return 0;
}

int deftape_unpatch_track(deftape_engine_t *eng, int track) {
    if (!eng || !valid_track(track)) return -1;
    track_state_t *tr = &eng->tracks[track];
    if (eng->pw_loop) {
        pw_thread_loop_lock(eng->pw_loop);
        if (tr->pw_link) {
            pw_proxy_destroy(tr->pw_link);
            tr->pw_link = NULL;
        }
        pw_thread_loop_unlock(eng->pw_loop);
    }
    tr->linked_src_node_id = 0;
    tr->linked_src_port_id = 0;
    tr->source_kind = DEFTAPE_SRC_NONE;
    snprintf(tr->source_label, sizeof(tr->source_label), "Unpatched");
    return 0;
}

int deftape_patch_track_port(deftape_engine_t *eng, int track,
                             uint32_t src_node_id, uint32_t src_port_id) {
    if (!eng || !valid_track(track) || !eng->pw_loop) return -1;
    track_state_t *tr = &eng->tracks[track];

    /* Lookup label & kind */
    char lbl[DEFTAPE_NAME_LEN] = "PW Source";
    int kind = DEFTAPE_SRC_PW_APP;
    pthread_mutex_lock(&eng->graph_mu);
    for (int i = 0; i < eng->source_count; i++) {
        if (eng->sources[i].node_id == src_node_id && eng->sources[i].port_id == src_port_id) {
            snprintf(lbl, sizeof(lbl), "%s", eng->sources[i].label);
            kind = eng->sources[i].kind;
            break;
        }
    }
    pthread_mutex_unlock(&eng->graph_mu);

    pw_thread_loop_lock(eng->pw_loop);
    uint32_t ol = 0, or_ = 0;
    if (tr->pw_port_id == 0) find_filter_port_ids_locked(eng, &ol, &or_);
    if (tr->pw_link) {
        pw_proxy_destroy(tr->pw_link);
        tr->pw_link = NULL;
    }
    if (eng->filter_node_id && tr->pw_port_id) {
        /* Make PipeWire links passive so a paused app or asleep USB interface
         * never stalls DEFTAPE's RT transport clock. */
        tr->pw_link = create_pw_link_locked(eng, src_node_id, src_port_id,
                                            eng->filter_node_id, tr->pw_port_id, 1);
    }
    pw_thread_loop_unlock(eng->pw_loop);

    tr->linked_src_node_id = src_node_id;
    tr->linked_src_port_id = src_port_id;
    tr->source_kind = kind;
    snprintf(tr->source_label, sizeof(tr->source_label), "%s", lbl);
    return tr->pw_link ? 0 : -1;
}

int deftape_set_output_sink(deftape_engine_t *eng, uint32_t sink_node_id) {
    if (!eng || !eng->pw_loop) return -1;
    uint32_t sink_fl = 0, sink_fr = 0;

    pthread_mutex_lock(&eng->graph_mu);
    for (int i = 0; i < eng->port_count; i++) {
        pw_graph_port_t *pt = &eng->ports[i];
        if (pt->node_id != sink_node_id || pt->is_output) continue;
        if (strcmp(pt->name, "playback_AUX0") == 0 || strcmp(pt->name, "playback_FL") == 0) sink_fl = pt->id;
        else if (strcmp(pt->name, "playback_AUX1") == 0 || strcmp(pt->name, "playback_FR") == 0) sink_fr = pt->id;
        else if (!sink_fl) sink_fl = pt->id;
        else if (!sink_fr) sink_fr = pt->id;
    }
    pthread_mutex_unlock(&eng->graph_mu);

    if (!sink_fl || !sink_fr) return -1;

    pw_thread_loop_lock(eng->pw_loop);
    uint32_t ol = 0, or_ = 0;
    find_filter_port_ids_locked(eng, &ol, &or_);
    int had_old = (eng->pw_out_link_l != NULL || eng->pw_out_link_r != NULL);
    if (eng->pw_out_link_l) { pw_proxy_destroy(eng->pw_out_link_l); eng->pw_out_link_l = NULL; }
    if (eng->pw_out_link_r) { pw_proxy_destroy(eng->pw_out_link_r); eng->pw_out_link_r = NULL; }
    pw_thread_loop_unlock(eng->pw_loop);

    if (had_old) {
        struct timespec sl = { 0, 30000000L }; /* let PipeWire reap old link before recreating */
        nanosleep(&sl, NULL);
    }

    pw_thread_loop_lock(eng->pw_loop);
    if (ol && or_) {
        eng->pw_out_link_l = create_pw_link_locked(eng, eng->filter_node_id, ol, sink_node_id, sink_fl, 0);
        eng->pw_out_link_r = create_pw_link_locked(eng, eng->filter_node_id, or_, sink_node_id, sink_fr, 0);
    }
    pw_thread_loop_unlock(eng->pw_loop);

    eng->selected_sink_id = sink_node_id;
    pthread_mutex_lock(&eng->graph_mu);
    snprintf(eng->active_sink_label, sizeof(eng->active_sink_label), "Sink %u", sink_node_id);
    for (int i = 0; i < eng->sink_count; i++) {
        if (eng->sinks[i].node_id == sink_node_id) {
            snprintf(eng->active_sink_label, sizeof(eng->active_sink_label), "%s", eng->sinks[i].label);
            break;
        }
    }
    pthread_mutex_unlock(&eng->graph_mu);
    return (eng->pw_out_link_l && eng->pw_out_link_r) ? 0 : -1;
}

static int wait_for_rt_ticks(deftape_engine_t *eng, uint64_t min_delta, int timeout_ms) {
    uint64_t start = atomic_load_explicit(&eng->process_callbacks, memory_order_relaxed);
    int steps = timeout_ms / 10;
    for (int i = 0; i < steps; i++) {
        uint64_t cur = atomic_load_explicit(&eng->process_callbacks, memory_order_relaxed);
        if (cur >= start + min_delta) return 1;
        struct timespec sl = { 0, 10000000L }; /* 10 ms */
        nanosleep(&sl, NULL);
    }
    return 0;
}

int deftape_auto_patch_rig(deftape_engine_t *eng) {
    if (!eng || !eng->pw_loop) return 0;
    int patched = 0;

    pw_source_entry_t local_srcs[DEFTAPE_MAX_PW_SOURCES];
    pw_sink_entry_t local_sinks[DEFTAPE_MAX_PW_SINKS];
    int nsrc = 0, nsinks = 0;

    pthread_mutex_lock(&eng->graph_mu);
    nsrc = eng->source_count;
    memcpy(local_srcs, eng->sources, (size_t)nsrc * sizeof(pw_source_entry_t));
    nsinks = eng->sink_count;
    memcpy(local_sinks, eng->sinks, (size_t)nsinks * sizeof(pw_sink_entry_t));
    pthread_mutex_unlock(&eng->graph_mu);

    /* 1. Find a live, ticking output sink (prefer AF16Rig, fall back to any working sink) */
    int sink_ok = 0;
    for (int pass = 0; pass < 2 && !sink_ok; pass++) {
        for (int i = 0; i < nsinks; i++) {
            if ((pass == 0 && !local_sinks[i].is_af16rig) ||
                (pass == 1 && local_sinks[i].is_af16rig)) continue;
            if (deftape_set_output_sink(eng, local_sinks[i].node_id) == 0) {
                /* Cold HDMI/USB codecs can take ~350-600ms to wake from runtime suspend */
                if (wait_for_rt_ticks(eng, 2, pass == 0 ? 320 : 850)) {
                    sink_ok = 1;
                    break;
                }
                /* Stalled sink (e.g. USB standby/EPROTO): drop its links before trying next */
                pw_thread_loop_lock(eng->pw_loop);
                if (eng->pw_out_link_l) { pw_proxy_destroy(eng->pw_out_link_l); eng->pw_out_link_l = NULL; }
                if (eng->pw_out_link_r) { pw_proxy_destroy(eng->pw_out_link_r); eng->pw_out_link_r = NULL; }
                pw_thread_loop_unlock(eng->pw_loop);
                struct timespec settle = { 0, 50000000L }; /* 50 ms settle */
                nanosleep(&settle, NULL);
            }
        }
    }

    /* 2. Patch AF16Rig AUX0..31 -> tracks 0..31, PipeWire apps / loopback -> 32..35.
     * Never let secondary USB audio devices (e.g. 44.1kHz Elektron Octatrack USB)
     * overwrite AF16Rig channels or pull a mismatched clock island into the 48kHz graph! */
    int have_af16rig_src = 0;
    for (int i = 0; i < nsrc; i++) {
        if (local_srcs[i].is_af16rig) { have_af16rig_src = 1; break; }
    }
    int slot_patched[DEFTAPE_MAX_TRACKS];
    memset(slot_patched, 0, sizeof(slot_patched));
    int hw_patched = 0;
    int app_slot = 32;
    for (int i = 0; i < nsrc; i++) {
        pw_source_entry_t *s = &local_srcs[i];
        int aux = parse_aux_index(s->port_name);
        if ((s->kind == DEFTAPE_SRC_HW_ANALOG || s->kind == DEFTAPE_SRC_HW_ADAT) && aux >= 0 && aux < 32) {
            if (have_af16rig_src && !s->is_af16rig) continue;
            if (slot_patched[aux]) continue;
            if (deftape_patch_track_port(eng, aux, s->node_id, s->port_id) == 0) {
                slot_patched[aux] = 1;
                patched++;
                hw_patched++;
            }
        } else if (s->kind == DEFTAPE_SRC_PW_APP && app_slot < DEFTAPE_MAX_TRACKS) {
            if (deftape_patch_track_port(eng, app_slot, s->node_id, s->port_id) == 0) {
                slot_patched[app_slot] = 1;
                app_slot++;
                patched++;
            }
        } else if (s->kind == DEFTAPE_SRC_HW_LOOPBACK && app_slot < DEFTAPE_MAX_TRACKS) {
            if (have_af16rig_src && !s->is_af16rig) continue;
            if (deftape_patch_track_port(eng, app_slot, s->node_id, s->port_id) == 0) {
                slot_patched[app_slot] = 1;
                app_slot++;
                patched++;
                hw_patched++;
            }
        }
    }

    /* 3. Let PipeWire finish negotiating the new links (120ms), then verify the RT
     * graph is still ticking steadily; if AF16Rig capture is in USB standby/EPROTO
     * and stalls the graph, detach stalled links while keeping labels & 48kHz live. */
    if (sink_ok && patched > 0) {
        struct timespec neg_wait = { 0, 120000000L }; /* 120 ms negotiation window */
        nanosleep(&neg_wait, NULL);
    }
    if (sink_ok && patched > 0 && !wait_for_rt_ticks(eng, 3, 240)) {
        for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
            int k = eng->tracks[i].source_kind;
            if (k == DEFTAPE_SRC_HW_ANALOG || k == DEFTAPE_SRC_HW_ADAT || k == DEFTAPE_SRC_HW_LOOPBACK) {
                pw_thread_loop_lock(eng->pw_loop);
                if (eng->tracks[i].pw_link) {
                    pw_proxy_destroy(eng->tracks[i].pw_link);
                    eng->tracks[i].pw_link = NULL;
                }
                pw_thread_loop_unlock(eng->pw_loop);
            }
        }
        struct timespec settle2 = { 0, 50000000L };
        nanosleep(&settle2, NULL);
        if (eng->selected_sink_id) deftape_set_output_sink(eng, eng->selected_sink_id);
        if (!wait_for_rt_ticks(eng, 2, 220)) {
            /* An app stream (e.g. Firefox -> suspended AF16Rig) may share the stalled clock island;
             * detach remaining input links while keeping source labels so transport runs cleanly. */
            for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
                pw_thread_loop_lock(eng->pw_loop);
                if (eng->tracks[i].pw_link) {
                    pw_proxy_destroy(eng->tracks[i].pw_link);
                    eng->tracks[i].pw_link = NULL;
                }
                pw_thread_loop_unlock(eng->pw_loop);
            }
            nanosleep(&settle2, NULL);
            if (eng->selected_sink_id) deftape_set_output_sink(eng, eng->selected_sink_id);
            wait_for_rt_ticks(eng, 2, 260);
        }
        snprintf(eng->status_text, sizeof(eng->status_text),
                 "AF16Rig USB standby (RESCAN when awake) · PW 48kHz live");
    } else if (sink_ok && hw_patched > 0) {
        snprintf(eng->status_text, sizeof(eng->status_text),
                 "AF16Rig 48kHz · %d ch live · 32f", hw_patched);
    } else if (sink_ok) {
        snprintf(eng->status_text, sizeof(eng->status_text),
                 "PipeWire 48kHz live · %d sources", nsrc);
    } else {
        snprintf(eng->status_text, sizeof(eng->status_text),
                 "PipeWire connected (no active sink)");
    }

    eng->auto_patched_once = 1;
    if (sink_ok) {
        for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
            link_aux_bus_output(eng, b);
        }
    }
    atomic_fetch_add_explicit(&eng->catalog_gen, 1, memory_order_release);
    return patched;
}

static void *pw_setup_thread_main(void *arg) {
    deftape_engine_t *eng = (deftape_engine_t *)arg;
    snprintf(eng->status_text, sizeof(eng->status_text), "Connecting PipeWire...");
    atomic_fetch_add_explicit(&eng->catalog_gen, 1, memory_order_release);

    if (pw_engine_init(eng) != 0) {
        atomic_store_explicit(&eng->pw_connected, 0, memory_order_release);
        snprintf(eng->status_text, sizeof(eng->status_text), "PipeWire unavailable (offline mode)");
    }
    atomic_store_explicit(&eng->pw_ready, 1, memory_order_release);
    atomic_fetch_add_explicit(&eng->catalog_gen, 1, memory_order_release);

    uint32_t seen_rescan = atomic_load_explicit(&eng->rescan_req, memory_order_acquire);
    while (atomic_load_explicit(&eng->pw_setup_running, memory_order_acquire)) {
        uint32_t req = atomic_load_explicit(&eng->rescan_req, memory_order_acquire);
        if (req != seen_rescan) {
            seen_rescan = req;
            if (eng->pw_loop) {
                deftape_auto_patch_rig(eng);
            }
        }
        struct timespec sl = { 0, 20000000L }; /* 20 ms */
        nanosleep(&sl, NULL);
    }
    return NULL;
}

int deftape_get_track_source_label(deftape_engine_t *eng, int track, char *out_buf, int buf_cap) {
    if (!eng || !valid_track(track) || !out_buf || buf_cap <= 0) return -1;
    snprintf(out_buf, (size_t)buf_cap, "%s", eng->tracks[track].source_label);
    return 0;
}

int deftape_get_track_source_kind(deftape_engine_t *eng, int track) {
    if (!eng || !valid_track(track)) return DEFTAPE_SRC_NONE;
    return eng->tracks[track].source_kind;
}

int deftape_get_status_text(deftape_engine_t *eng, char *out_buf, int buf_cap) {
    if (!eng || !out_buf || buf_cap <= 0) return -1;
    snprintf(out_buf, (size_t)buf_cap, "%s",
             eng->status_text[0] ? eng->status_text : "Offline engine");
    return 0;
}

int deftape_get_active_sink_label(deftape_engine_t *eng, char *out_buf, int buf_cap) {
    if (!eng || !out_buf || buf_cap <= 0) return -1;
    snprintf(out_buf, (size_t)buf_cap, "%s",
             eng->active_sink_label[0] ? eng->active_sink_label : "None");
    return 0;
}

/* --------------------------------------------------------------------------
 * Studio Eurorack Tuner: Off-RT YIN Pitch Detector & Triggered Waveform Scope
 * -------------------------------------------------------------------------- */

static void tuner_analyze_slot(deftape_engine_t *eng, int slot) {
    /* Drain new samples from lock-free RT ring into rolling 4096-sample history */
    float tmp[2048];
    for (;;) {
        uint32_t got = tuner_ring_read(eng, slot, tmp, 2048u);
        if (got == 0) break;
        if (got >= 4096u) {
            memcpy(eng->tuner_hist[slot], tmp + (got - 4096u), 4096u * sizeof(float));
            eng->tuner_hist_fill[slot] = 4096u;
        } else {
            uint32_t keep = 4096u - got;
            memmove(eng->tuner_hist[slot], eng->tuner_hist[slot] + got, keep * sizeof(float));
            memcpy(eng->tuner_hist[slot] + keep, tmp, got * sizeof(float));
            eng->tuner_hist_fill[slot] += got;
            if (eng->tuner_hist_fill[slot] > 4096u) eng->tuner_hist_fill[slot] = 4096u;
        }
    }
    if (eng->tuner_hist_fill[slot] < 3072u) {
        return;
    }

    const int N = 3072;
    const int W = 1280;
    const int tau_min = 16;   /* ~3000 Hz @ 48 kHz */
    const int tau_max = 1400; /* ~34.3 Hz (C#1) @ 48 kHz */
    const float *src = eng->tuner_hist[slot] + (4096 - N);

    /* 1) DC-block + RMS */
    float mean = 0.0f;
    for (int i = 0; i < N; i++) mean += src[i];
    mean /= (float)N;

    float dc[3072];
    float sum_sq = 0.0f;
    float peak_abs = 0.0f;
    for (int i = 0; i < N; i++) {
        float v = src[i] - mean;
        dc[i] = v;
        sum_sq += v * v;
        float av = fabsf(v);
        if (av > peak_abs) peak_abs = av;
    }
    float rms = sqrtf(sum_sq / (float)N);
    atomic_store_explicit(&eng->tuner_rms[slot], rms, memory_order_relaxed);

    if (rms < 0.002f) {
        atomic_store_explicit(&eng->tuner_hz[slot], 0.0f, memory_order_relaxed);
        atomic_store_explicit(&eng->tuner_conf[slot], 0.0f, memory_order_relaxed);
        if (slot == 0) {
            for (int k = 0; k < DEFTAPE_TUNER_SCOPE_N; k++) {
                atomic_store_explicit(&eng->tuner_scope[k], 0.0f, memory_order_relaxed);
            }
        }
        return;
    }

    /* 2) Gentle 2-pole LPF (~2.4 kHz @ 48 kHz) to smooth sharp saw/PWM/wavefolder discontinuities */
    float lp[3072];
    float y1 = dc[0], y2 = dc[0];
    const float alpha = 0.30f;
    for (int i = 0; i < N; i++) {
        y1 += alpha * (dc[i] - y1);
        y2 += alpha * (y1 - y2);
        lp[i] = y2;
    }

    /* 3) YIN Difference Function d[tau] + Cumulative Mean Normalized Difference Function (CMNDF) */
    float diff_fn[1402];
    float cmndf[1402];
    diff_fn[0] = 0.0f;
    cmndf[0] = 1.0f;
    float running_sum = 0.0f;
    int best_tau = -1;
    float min_val = 10.0f;
    int global_min_tau = -1;
    const float thresh = 0.15f;

    for (int tau = 1; tau <= tau_max; tau++) {
        float diff_sum = 0.0f;
        /* Skip first 64 samples so both windows are past the 2-pole LPF startup transient */
        const float *a = lp + 64;
        const float *b = lp + 64 + tau;
        for (int j = 0; j < W; j++) {
            float d = a[j] - b[j];
            diff_sum += d * d;
        }
        diff_fn[tau] = diff_sum;
        running_sum += diff_sum;
        float val = (running_sum > 1e-12f) ? (diff_sum * (float)tau / running_sum) : 1.0f;
        cmndf[tau] = val;
        if (tau >= tau_min) {
            if (val < min_val) {
                min_val = val;
                global_min_tau = tau;
            }
            if (best_tau < 0 && val < thresh) {
                /* Walk to local valley bottom so we pick the exact first fundamental minimum */
                best_tau = tau;
            } else if (best_tau > 0 && best_tau == tau - 1 && val < cmndf[best_tau]) {
                best_tau = tau;
            }
        }
    }

    if (best_tau < 0 && global_min_tau >= tau_min && min_val < 0.35f) {
        best_tau = global_min_tau;
    }

    float hz = 0.0f;
    float conf = 0.0f;
    float tau_exact = 0.0f;
    if (best_tau >= tau_min && best_tau < tau_max) {
        /* Textbook YIN Step 5: parabolic interpolation on un-normalized d(tau) avoids skew on sharp sawtooths! */
        float s0 = diff_fn[best_tau - 1];
        float s1 = diff_fn[best_tau];
        float s2 = diff_fn[best_tau + 1];
        float denom = 2.0f * (s0 - 2.0f * s1 + s2);
        float delta = (fabsf(denom) > 1e-9f) ? ((s0 - s2) / denom) : 0.0f;
        if (delta < -0.5f) delta = -0.5f;
        if (delta >  0.5f) delta =  0.5f;
        tau_exact = (float)best_tau + delta;
        uint32_t sr = atomic_load_explicit(&eng->sample_rate, memory_order_relaxed);
        if (sr < 8000u) sr = DEFTAPE_SAMPLE_RATE;
        if (tau_exact > 1.0f) {
            hz = (float)sr / tau_exact;
            conf = 1.0f - cmndf[best_tau];
            if (conf < 0.0f) conf = 0.0f;
            if (conf > 1.0f) conf = 1.0f;
        }
    }

    /* Smooth modest jitter when tracking the same pitch, snap instantly on note changes */
    float prev_hz = atomic_load_explicit(&eng->tuner_hz[slot], memory_order_relaxed);
    if (hz > 0.0f && prev_hz > 0.0f && fabsf(hz - prev_hz) < prev_hz * 0.04f) {
        hz = prev_hz * 0.55f + hz * 0.45f;
    }
    atomic_store_explicit(&eng->tuner_hz[slot], hz, memory_order_relaxed);
    atomic_store_explicit(&eng->tuner_conf[slot], conf, memory_order_relaxed);

    /* 4) Focus slot 0: Rising zero-crossing triggered oscilloscope snapshot (128 samples, ~2.5 cycles) */
    if (slot == 0) {
        float span = (tau_exact > 16.0f) ? (tau_exact * 2.5f) : 256.0f;
        if (span < 64.0f) span = 64.0f;
        if (span > 1600.0f) span = 1600.0f;
        int max_start = N - (int)ceilf(span) - 2;
        if (max_start < 1) max_start = 1;
        int trig = max_start / 2;
        for (int k = max_start / 2; k < max_start; k++) {
            if (dc[k - 1] <= 0.0f && dc[k] > 0.0f) {
                trig = k;
                break;
            }
        }
        float inv_pk = (peak_abs > 1e-4f) ? (1.0f / peak_abs) : 1.0f;
        for (int k = 0; k < DEFTAPE_TUNER_SCOPE_N; k++) {
            float pos = (float)trig + ((float)k / (float)(DEFTAPE_TUNER_SCOPE_N - 1)) * span;
            int idx = (int)pos;
            float frac = pos - (float)idx;
            if (idx < 0) idx = 0;
            if (idx >= N - 1) idx = N - 2;
            float v = (dc[idx] + frac * (dc[idx + 1] - dc[idx])) * inv_pk;
            if (v > 1.0f) v = 1.0f; else if (v < -1.0f) v = -1.0f;
            atomic_store_explicit(&eng->tuner_scope[k], v, memory_order_relaxed);
        }
    }
}

static void *tuner_thread_main(void *arg) {
    deftape_engine_t *eng = (deftape_engine_t *)arg;
    while (atomic_load_explicit(&eng->tuner_thread_running, memory_order_acquire)) {
        if (atomic_load_explicit(&eng->tuner_enabled, memory_order_acquire)) {
            for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
                int tr = atomic_load_explicit(&eng->tuner_tracks[s], memory_order_relaxed);
                if (tr >= 0 && tr < DEFTAPE_MAX_TRACKS) {
                    tuner_analyze_slot(eng, s);
                } else {
                    atomic_store_explicit(&eng->tuner_hz[s], 0.0f, memory_order_relaxed);
                    atomic_store_explicit(&eng->tuner_conf[s], 0.0f, memory_order_relaxed);
                    atomic_store_explicit(&eng->tuner_rms[s], 0.0f, memory_order_relaxed);
                }
            }
            atomic_fetch_add_explicit(&eng->tuner_seq, 1, memory_order_release);
        }
        struct timespec sl = { 0, 20000000L }; /* 20 ms -> ~50 Hz when open, 0% CPU when closed */
        nanosleep(&sl, NULL);
    }
    return NULL;
}

void deftape_set_tuner_enabled(deftape_engine_t *eng, int enabled) {
    if (!eng) return;
    int on = enabled ? 1 : 0;
    if (!on) {
        atomic_store_explicit(&eng->tuner_audition, 0, memory_order_relaxed);
        atomic_store_explicit(&eng->tuner_ref_on, 0, memory_order_relaxed);
    }
    atomic_store_explicit(&eng->tuner_enabled, on, memory_order_release);
}

int deftape_get_tuner_enabled(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->tuner_enabled, memory_order_acquire) : 0;
}

void deftape_set_tuner_tracks(deftape_engine_t *eng, int t0, int t1, int t2, int t3) {
    if (!eng) return;
    int ts[DEFTAPE_TUNER_SLOTS] = { t0, t1, t2, t3 };
    for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
        int clamped = (ts[s] >= 0 && ts[s] < DEFTAPE_MAX_TRACKS) ? ts[s] : -1;
        int prev = atomic_exchange_explicit(&eng->tuner_tracks[s], clamped, memory_order_relaxed);
        if (prev != clamped) {
            atomic_store_explicit(&eng->tuner_hz[s], 0.0f, memory_order_relaxed);
            atomic_store_explicit(&eng->tuner_conf[s], 0.0f, memory_order_relaxed);
            atomic_store_explicit(&eng->tuner_rms[s], 0.0f, memory_order_relaxed);
            eng->tuner_hist_fill[s] = 0;
        }
    }
}

int deftape_get_tuner_track(deftape_engine_t *eng, int slot) {
    if (!eng || slot < 0 || slot >= DEFTAPE_TUNER_SLOTS) return -1;
    return atomic_load_explicit(&eng->tuner_tracks[slot], memory_order_relaxed);
}

void deftape_set_tuner_audition(deftape_engine_t *eng, int audition) {
    if (!eng) return;
    atomic_store_explicit(&eng->tuner_audition, audition ? 1 : 0, memory_order_relaxed);
}

void deftape_set_tuner_ref(deftape_engine_t *eng, int enabled, float hz) {
    if (!eng) return;
    if (hz >= 20.0f && hz <= 4000.0f) {
        atomic_store_explicit(&eng->tuner_ref_hz, hz, memory_order_relaxed);
    }
    atomic_store_explicit(&eng->tuner_ref_on, enabled ? 1 : 0, memory_order_relaxed);
}

uint32_t deftape_get_tuner_seq(deftape_engine_t *eng) {
    return eng ? atomic_load_explicit(&eng->tuner_seq, memory_order_acquire) : 0;
}

float deftape_get_tuner_hz(deftape_engine_t *eng, int slot) {
    if (!eng || slot < 0 || slot >= DEFTAPE_TUNER_SLOTS) return 0.0f;
    return atomic_load_explicit(&eng->tuner_hz[slot], memory_order_relaxed);
}

float deftape_get_tuner_conf(deftape_engine_t *eng, int slot) {
    if (!eng || slot < 0 || slot >= DEFTAPE_TUNER_SLOTS) return 0.0f;
    return atomic_load_explicit(&eng->tuner_conf[slot], memory_order_relaxed);
}

float deftape_get_tuner_rms(deftape_engine_t *eng, int slot) {
    if (!eng || slot < 0 || slot >= DEFTAPE_TUNER_SLOTS) return 0.0f;
    return atomic_load_explicit(&eng->tuner_rms[slot], memory_order_relaxed);
}

void deftape_get_tuner_scope(deftape_engine_t *eng, float *out_samples, int count) {
    if (!eng || !out_samples || count <= 0) return;
    int n = count < DEFTAPE_TUNER_SCOPE_N ? count : DEFTAPE_TUNER_SCOPE_N;
    for (int k = 0; k < n; k++) {
        out_samples[k] = atomic_load_explicit(&eng->tuner_scope[k], memory_order_relaxed);
    }
}

void deftape_test_analyze_tuner(deftape_engine_t *eng) {
    if (!eng) return;
    for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
        int tr = atomic_load_explicit(&eng->tuner_tracks[s], memory_order_relaxed);
        if (tr >= 0 && tr < DEFTAPE_MAX_TRACKS) {
            tuner_analyze_slot(eng, s);
        }
    }
    atomic_fetch_add_explicit(&eng->tuner_seq, 1, memory_order_release);
}

/* --------------------------------------------------------------------------
 * Offline Deterministic Test Hooks
 * -------------------------------------------------------------------------- */

void deftape_test_process_block_aux(deftape_engine_t *eng,
                                    const float * const *inputs,
                                    float *out_l, float *out_r,
                                    float *aux_l[DEFTAPE_MAX_AUX_BUSES],
                                    float *aux_r[DEFTAPE_MAX_AUX_BUSES],
                                    uint32_t nframes) {
    if (!eng) return;
    process_dsp_block(eng, inputs, out_l, out_r, aux_l, aux_r, nframes);
}

void deftape_test_process_block_ex(deftape_engine_t *eng,
                                   const float * const *inputs,
                                   float *out_l, float *out_r,
                                   float *aux1_l, float *aux1_r,
                                   float *aux2_l, float *aux2_r,
                                   uint32_t nframes) {
    if (!eng) return;
    float *al[DEFTAPE_MAX_AUX_BUSES] = { aux1_l, aux2_l, NULL, NULL, NULL, NULL, NULL, NULL };
    float *ar[DEFTAPE_MAX_AUX_BUSES] = { aux1_r, aux2_r, NULL, NULL, NULL, NULL, NULL, NULL };
    process_dsp_block(eng, inputs, out_l, out_r, al, ar, nframes);
}

void deftape_test_process_block(deftape_engine_t *eng,
                                const float * const *inputs,
                                float *out_l, float *out_r,
                                uint32_t nframes) {
    if (!eng) return;
    deftape_test_process_block_ex(eng, inputs, out_l, out_r, NULL, NULL, NULL, NULL, nframes);
}

void deftape_test_flush_disk(deftape_engine_t *eng) {
    if (!eng) return;
    int req = atomic_fetch_add_explicit(&eng->disk_flush_req, 1, memory_order_release) + 1;
    for (int i = 0; i < 500; i++) {
        if (atomic_load_explicit(&eng->disk_flush_ack, memory_order_acquire) >= req) break;
        struct timespec sl = { 0, 1000000L }; /* 1ms */
        nanosleep(&sl, NULL);
    }
}
