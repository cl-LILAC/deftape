#ifndef DEFTAPE_ENGINE_H
#define DEFTAPE_ENGINE_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define DEFTAPE_MAX_TRACKS      36
#define DEFTAPE_MAX_AUX_BUSES   8
#define DEFTAPE_TUNER_SLOTS     4
#define DEFTAPE_TUNER_SCOPE_N   128
#define DEFTAPE_SAMPLE_RATE     48000
#define DEFTAPE_MAX_PW_SOURCES  128
#define DEFTAPE_MAX_PW_SINKS    32
#define DEFTAPE_NAME_LEN        128

typedef enum {
    DEFTAPE_SRC_NONE = 0,
    DEFTAPE_SRC_HW_ANALOG = 1,
    DEFTAPE_SRC_HW_ADAT = 2,
    DEFTAPE_SRC_HW_LOOPBACK = 3,
    DEFTAPE_SRC_PW_APP = 4
} deftape_src_kind_t;

typedef struct deftape_engine deftape_engine_t;

/* Lifecycle */
deftape_engine_t *deftape_create(int enable_pipewire);
deftape_engine_t *deftape_create_async(int enable_pipewire);
void deftape_destroy(deftape_engine_t *eng);
int deftape_is_pipewire_connected(deftape_engine_t *eng);
int deftape_wait_ready(deftape_engine_t *eng, int timeout_ms);
uint32_t deftape_get_catalog_gen(deftape_engine_t *eng);
void deftape_request_rescan(deftape_engine_t *eng);
uint32_t deftape_sample_rate(deftape_engine_t *eng);

/* Transport & Takes */
int deftape_set_take_dir(deftape_engine_t *eng, const char *dir_path);
int deftape_play(deftape_engine_t *eng);
int deftape_stop(deftape_engine_t *eng);
int deftape_record_start(deftape_engine_t *eng);
int deftape_record_stop(deftape_engine_t *eng);
int deftape_seek(deftape_engine_t *eng, uint64_t frame);

int deftape_is_playing(deftape_engine_t *eng);
int deftape_is_recording(deftape_engine_t *eng);
uint64_t deftape_get_position_frames(deftape_engine_t *eng);
uint64_t deftape_get_take_length_frames(deftape_engine_t *eng);
uint64_t deftape_get_xruns(deftape_engine_t *eng);
uint64_t deftape_get_process_callbacks(deftape_engine_t *eng);
double deftape_get_disk_write_mbps(deftape_engine_t *eng);

/* Per-track Parameters (0..DEFTAPE_MAX_TRACKS-1) */
void deftape_set_track_gain(deftape_engine_t *eng, int track, float gain);
void deftape_set_track_trim(deftape_engine_t *eng, int track, float trim);
void deftape_set_track_pan(deftape_engine_t *eng, int track, float pan);
void deftape_set_track_armed(deftape_engine_t *eng, int track, int armed);
void deftape_set_track_monitor(deftape_engine_t *eng, int track, int mon);
void deftape_set_track_mute(deftape_engine_t *eng, int track, int mute);
void deftape_set_track_solo(deftape_engine_t *eng, int track, int solo);
void deftape_set_track_stereo_head(deftape_engine_t *eng, int track, int stereo_head);
void deftape_set_track_aux_send(deftape_engine_t *eng, int track, int bus, float level);

/* Aux Send Buses (0..7: 0=OCTA A/B Out 3-4, 1=OCTA C/D Out 5-6, 2=REVERB Out 7-8, 3..7=AUX 4..8) */
void deftape_set_aux_gain(deftape_engine_t *eng, int bus, float gain);
void deftape_set_aux_pre(deftape_engine_t *eng, int bus, int pre_fader);
void deftape_set_aux_mono(deftape_engine_t *eng, int bus, int mono);
int deftape_get_aux_mono(deftape_engine_t *eng, int bus);
void deftape_set_aux_return_track(deftape_engine_t *eng, int bus, int track_idx);
int deftape_get_aux_return_track(deftape_engine_t *eng, int bus);
int deftape_set_aux_out_pair(deftape_engine_t *eng, int bus, int start_aux_idx);
int deftape_get_aux_out_pair(deftape_engine_t *eng, int bus);
float deftape_get_aux_peak_l(deftape_engine_t *eng, int bus);
float deftape_get_aux_peak_r(deftape_engine_t *eng, int bus);

/* Master Parameters */
void deftape_set_master_gain(deftape_engine_t *eng, float gain);
void deftape_set_master_dim(deftape_engine_t *eng, int dim);
void deftape_set_master_mono(deftape_engine_t *eng, int mono);

/* Eurorack Studio Tuner (lock-free RT tap + off-RT YIN pitch detector + ref sine) */
void deftape_set_tuner_enabled(deftape_engine_t *eng, int enabled);
int deftape_get_tuner_enabled(deftape_engine_t *eng);
void deftape_set_tuner_tracks(deftape_engine_t *eng, int t0, int t1, int t2, int t3);
int deftape_get_tuner_track(deftape_engine_t *eng, int slot);
void deftape_set_tuner_audition(deftape_engine_t *eng, int audition);
void deftape_set_tuner_ref(deftape_engine_t *eng, int enabled, float hz);
uint32_t deftape_get_tuner_seq(deftape_engine_t *eng);
float deftape_get_tuner_hz(deftape_engine_t *eng, int slot);
float deftape_get_tuner_conf(deftape_engine_t *eng, int slot);
float deftape_get_tuner_rms(deftape_engine_t *eng, int slot);
void deftape_get_tuner_scope(deftape_engine_t *eng, float *out_samples, int count);
void deftape_test_analyze_tuner(deftape_engine_t *eng);

/* Telemetry (lock-free atomic reads, zero allocation) */
float deftape_get_track_peak(deftape_engine_t *eng, int track);
float deftape_get_track_rms(deftape_engine_t *eng, int track);
int deftape_get_track_clipped(deftape_engine_t *eng, int track);
void deftape_clear_track_clip(deftape_engine_t *eng, int track);
void deftape_clear_all_clips(deftape_engine_t *eng);
float deftape_get_master_peak_l(deftape_engine_t *eng);
float deftape_get_master_peak_r(deftape_engine_t *eng);

/* PipeWire Discovery & Port Routing */
int deftape_pw_source_count(deftape_engine_t *eng);
int deftape_pw_source_info(deftape_engine_t *eng, int index,
                           uint32_t *out_node_id, uint32_t *out_port_id,
                           int *out_kind,
                           char *out_label, int label_cap,
                           char *out_port_name, int port_cap);
int deftape_pw_sink_count(deftape_engine_t *eng);
int deftape_pw_sink_info(deftape_engine_t *eng, int index,
                         uint32_t *out_node_id,
                         char *out_label, int label_cap);

/* Patch a track (0..35) to a specific PipeWire node+port, or auto-patch default 16Rig+apps */
int deftape_patch_track_port(deftape_engine_t *eng, int track,
                             uint32_t src_node_id, uint32_t src_port_id);
int deftape_unpatch_track(deftape_engine_t *eng, int track);
int deftape_auto_patch_rig(deftape_engine_t *eng);
int deftape_set_output_sink(deftape_engine_t *eng, uint32_t sink_node_id);
int deftape_get_track_source_label(deftape_engine_t *eng, int track, char *out_buf, int buf_cap);
int deftape_get_track_source_kind(deftape_engine_t *eng, int track);
int deftape_get_status_text(deftape_engine_t *eng, char *out_buf, int buf_cap);
int deftape_get_active_sink_label(deftape_engine_t *eng, char *out_buf, int buf_cap);

/* Deterministic offline DSP/disk pump for automated unit tests (non-PW mode) */
void deftape_test_process_block(deftape_engine_t *eng,
                                const float * const *inputs,
                                float *out_l, float *out_r,
                                uint32_t nframes);
void deftape_test_process_block_ex(deftape_engine_t *eng,
                                   const float * const *inputs,
                                   float *out_l, float *out_r,
                                   float *aux1_l, float *aux1_r,
                                   float *aux2_l, float *aux2_r,
                                   uint32_t nframes);
void deftape_test_process_block_aux(deftape_engine_t *eng,
                                    const float * const *inputs,
                                    float *out_l, float *out_r,
                                    float *aux_l[DEFTAPE_MAX_AUX_BUSES],
                                    float *aux_r[DEFTAPE_MAX_AUX_BUSES],
                                    uint32_t nframes);
void deftape_test_flush_disk(deftape_engine_t *eng);

#ifdef __cplusplus
}
#endif

#endif /* DEFTAPE_ENGINE_H */
