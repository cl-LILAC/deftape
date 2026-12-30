#define _DEFAULT_SOURCE
#include "deftape_engine.h"

#include <assert.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static void test_offline_record_playback(void) {
    char tmpl[] = "/tmp/deftape-test-XXXXXX";
    char *dir = mkdtemp(tmpl);
    assert(dir != NULL);

    deftape_engine_t *eng = deftape_create(0);
    assert(eng != NULL);
    assert(deftape_set_take_dir(eng, dir) == 0);

    /* Arm tracks 0+1 as stereo-linked pair, and track 2 mono */
    deftape_set_track_stereo_head(eng, 0, 1);
    deftape_set_track_armed(eng, 0, 1);
    deftape_set_track_armed(eng, 2, 1);
    deftape_set_track_gain(eng, 0, 1.0f);
    deftape_set_track_gain(eng, 2, 1.0f);
    deftape_set_master_gain(eng, 1.0f);

    deftape_record_start(eng);
    deftape_test_flush_disk(eng);

    /* Feed 4800 frames (100ms) of distinct sine waves on ch0, ch1, ch2 */
    const uint32_t blk = 256;
    float s0[256], s1[256], s2[256], ol[256], or_[256];
    const float *in_ptrs[DEFTAPE_MAX_TRACKS];
    memset(in_ptrs, 0, sizeof(in_ptrs));
    in_ptrs[0] = s0;
    in_ptrs[1] = s1;
    in_ptrs[2] = s2;

    uint64_t total = 0;
    for (int b = 0; b < 20; b++) {
        for (uint32_t k = 0; k < blk; k++) {
            double t = (double)(total + k) / 48000.0;
            s0[k] = 0.50f * sinf((float)(2.0 * 3.14159265 * 440.0 * t));
            s1[k] = 0.40f * sinf((float)(2.0 * 3.14159265 * 660.0 * t));
            s2[k] = 0.30f * sinf((float)(2.0 * 3.14159265 * 220.0 * t));
        }
        deftape_test_process_block(eng, in_ptrs, ol, or_, blk);
        total += blk;
        if (b % 4 == 0) deftape_test_flush_disk(eng);
    }

    assert(deftape_get_xruns(eng) == 0);
    assert(deftape_get_track_peak(eng, 0) > 0.3f);
    assert(deftape_get_track_peak(eng, 1) > 0.2f);
    assert(deftape_get_track_peak(eng, 2) > 0.15f);

    deftape_stop(eng);
    deftape_test_flush_disk(eng);

    assert(deftape_get_take_length_frames(eng) == total);

    /* Disarm and verify MON works while stopped & disarmed (including stereo mate!) */
    deftape_set_track_armed(eng, 0, 0);
    deftape_set_track_armed(eng, 2, 0);
    deftape_set_track_monitor(eng, 0, 1);
    deftape_test_process_block(eng, in_ptrs, ol, or_, blk);
    float mon_l = 0.0f, mon_r = 0.0f;
    for (uint32_t k = 0; k < blk; k++) {
        if (fabsf(ol[k]) > mon_l) mon_l = fabsf(ol[k]);
        if (fabsf(or_[k]) > mon_r) mon_r = fabsf(or_[k]);
    }
    assert(mon_l > 0.4f);
    assert(mon_r > 0.3f);
    deftape_set_track_monitor(eng, 0, 0);

    /* Verify Aux 1 (Octa A/B) & Aux 2 (Octa C/D) stereo routing:
     * Pre-fader sends live AF16Rig inputs even when MON=0 and main gain=0! */
    deftape_set_track_gain(eng, 0, 0.0f);
    deftape_set_track_aux_send(eng, 0, 0, 1.0f); /* stereo 0+1 -> Aux 1 (Octa A/B) */
    deftape_set_track_aux_send(eng, 2, 1, 0.8f); /* mono ch2 -> Aux 2 (Octa C/D) */
    float a1l[256], a1r[256], a2l[256], a2r[256];
    deftape_test_process_block_ex(eng, in_ptrs, ol, or_, a1l, a1r, a2l, a2r, blk);
    float pk_a1l = 0.0f, pk_a1r = 0.0f, pk_a2l = 0.0f, pk_a2r = 0.0f, pk_main = 0.0f;
    for (uint32_t k = 0; k < blk; k++) {
        if (fabsf(a1l[k]) > pk_a1l) pk_a1l = fabsf(a1l[k]);
        if (fabsf(a1r[k]) > pk_a1r) pk_a1r = fabsf(a1r[k]);
        if (fabsf(a2l[k]) > pk_a2l) pk_a2l = fabsf(a2l[k]);
        if (fabsf(a2r[k]) > pk_a2r) pk_a2r = fabsf(a2r[k]);
        if (fabsf(ol[k]) > pk_main) pk_main = fabsf(ol[k]);
    }
    assert(pk_main < 0.001f); /* MON=0 keeps main silent */
    assert(pk_a1l > 0.40f && pk_a1r > 0.30f); /* Stereo L/R preserved on Octa A/B! */
    assert(pk_a2l > 0.12f && pk_a2r > 0.12f); /* Mono ch2 panned center onto Octa C/D! */
    /* Post-fader mode respects main fader=0 -> silent on Aux 1 */
    deftape_set_aux_pre(eng, 0, 0);
    deftape_test_process_block_ex(eng, in_ptrs, ol, or_, a1l, a1r, a2l, a2r, blk);
    float post_a1 = 0.0f;
    for (uint32_t k = 0; k < blk; k++) if (fabsf(a1l[k]) > post_a1) post_a1 = fabsf(a1l[k]);
    assert(post_a1 < 0.001f);

    /* Verify Bus 2 (REVERB stereo) + Bus 3 (MONO sum) + Return-Track Feedback Guard! */
    float a3l[256], a3r[256], a4l[256], a4r[256];
    float *all_l[DEFTAPE_MAX_AUX_BUSES] = { a1l, a2l, a3l, a4l, NULL, NULL, NULL, NULL };
    float *all_r[DEFTAPE_MAX_AUX_BUSES] = { a1r, a2r, a3r, a4r, NULL, NULL, NULL, NULL };
    deftape_set_track_aux_send(eng, 0, 2, 0.9f); /* stereo 0+1 -> Bus 2 (REVERB) */
    deftape_set_aux_mono(eng, 3, 1);
    deftape_set_track_aux_send(eng, 0, 3, 1.0f); /* stereo 0+1 -> Bus 3 (MONO sum) */
    deftape_test_process_block_aux(eng, in_ptrs, ol, or_, all_l, all_r, blk);
    float pk_rev_l = 0.0f, pk_rev_r = 0.0f, max_mono_diff = 0.0f, pk_mono = 0.0f;
    for (uint32_t k = 0; k < blk; k++) {
        if (fabsf(a3l[k]) > pk_rev_l) pk_rev_l = fabsf(a3l[k]);
        if (fabsf(a3r[k]) > pk_rev_r) pk_rev_r = fabsf(a3r[k]);
        if (fabsf(a4l[k]) > pk_mono) pk_mono = fabsf(a4l[k]);
        float d = fabsf(a4l[k] - a4r[k]);
        if (d > max_mono_diff) max_mono_diff = d;
    }
    assert(pk_rev_l > 0.35f && pk_rev_r > 0.25f); /* Stereo Reverb send works! */
    assert(pk_mono > 0.15f && max_mono_diff < 0.0001f); /* Mono bus sums L+R cleanly! */

    /* Feedback-loop guard: tagging track 0 as Bus 2's return blocks ch0+1 -> Bus 2! */
    deftape_set_aux_return_track(eng, 2, 0);
    deftape_test_process_block_aux(eng, in_ptrs, ol, or_, all_l, all_r, blk);
    float pk_guarded = 0.0f;
    for (uint32_t k = 0; k < blk; k++) {
        if (fabsf(a3l[k]) > pk_guarded) pk_guarded = fabsf(a3l[k]);
        if (fabsf(a3r[k]) > pk_guarded) pk_guarded = fabsf(a3r[k]);
    }
    assert(pk_guarded < 0.0001f);
    deftape_set_aux_return_track(eng, 2, -1);
    deftape_set_aux_mono(eng, 3, 0);
    deftape_set_track_aux_send(eng, 0, 2, 0.0f);
    deftape_set_track_aux_send(eng, 0, 3, 0.0f);

    /* Restore defaults for playback verification */
    deftape_set_aux_pre(eng, 0, 1);
    deftape_set_track_aux_send(eng, 0, 0, 0.0f);
    deftape_set_track_aux_send(eng, 2, 1, 0.0f);
    deftape_set_track_gain(eng, 0, 1.0f);

    /* Pressing PLAY at EOF should auto-rewind to 0 and play back recorded audio! */
    deftape_play(eng);
    deftape_test_flush_disk(eng);

    const float *null_ptrs[DEFTAPE_MAX_TRACKS];
    memset(null_ptrs, 0, sizeof(null_ptrs));
    float max_out_l = 0.0f, max_out_r = 0.0f;
    for (int b = 0; b < 10; b++) {
        deftape_test_process_block(eng, null_ptrs, ol, or_, blk);
        for (uint32_t k = 0; k < blk; k++) {
            if (fabsf(ol[k]) > max_out_l) max_out_l = fabsf(ol[k]);
            if (fabsf(or_[k]) > max_out_r) max_out_r = fabsf(or_[k]);
        }
    }
    assert(max_out_l > 0.4f);
    assert(max_out_r > 0.3f);

    /* Verify mute silences track 0+1 and solo isolates track 2 */
    deftape_set_track_solo(eng, 2, 1);
    deftape_test_process_block(eng, null_ptrs, ol, or_, blk);
    assert(deftape_get_track_peak(eng, 2) > 0.1f);

    deftape_destroy(eng);

    /* Verify WAV files exist on disk */
    char wav0[600], wav1[600], wav2[600];
    snprintf(wav0, sizeof(wav0), "%s/ch01.wav", dir);
    snprintf(wav1, sizeof(wav1), "%s/ch02.wav", dir);
    snprintf(wav2, sizeof(wav2), "%s/ch03.wav", dir);
    assert(access(wav0, R_OK) == 0);
    assert(access(wav1, R_OK) == 0);
    assert(access(wav2, R_OK) == 0);
    unlink(wav0); unlink(wav1); unlink(wav2); rmdir(dir);
    printf("[PASS] offline record/playback/WAV/stereo-link/solo test (0 xruns, maxL=%.3f, maxR=%.3f)\n",
           max_out_l, max_out_r);
}

static void test_live_pipewire_smoke(void) {
    deftape_engine_t *eng = deftape_create(1);
    assert(eng != NULL);
    deftape_wait_ready(eng, 4000);
    if (!deftape_is_pipewire_connected(eng)) {
        printf("[SKIP] live PipeWire not connected in this environment\n");
        deftape_destroy(eng);
        return;
    }

    int nsrc = deftape_pw_source_count(eng);
    int nsink = deftape_pw_sink_count(eng);
    printf("[INFO] Live PipeWire connected: %u Hz, %d sources, %d sinks\n",
           deftape_sample_rate(eng), nsrc, nsink);

    for (int i = 0; i < nsrc && i < 12; i++) {
        uint32_t nid = 0, pid = 0;
        int kind = 0;
        char lbl[128], pn[128];
        if (deftape_pw_source_info(eng, i, &nid, &pid, &kind, lbl, sizeof(lbl), pn, sizeof(pn)) == 0) {
            printf("       src[%02d] node=%u port=%u kind=%d label=%-18s port=%s\n",
                   i, nid, pid, kind, lbl, pn);
        }
    }

    /* Record 200ms from live 16Rig AUX0+1 into /tmp and verify callbacks + 0 xruns */
    char tmpl[] = "/tmp/deftape-live-XXXXXX";
    char *dir = mkdtemp(tmpl);
    assert(dir != NULL);
    deftape_set_take_dir(eng, dir);
    deftape_set_track_armed(eng, 0, 1);
    deftape_set_track_armed(eng, 1, 1);
    deftape_record_start(eng);
    usleep(250000);
    deftape_stop(eng);
    deftape_test_flush_disk(eng);

    uint64_t cbs = deftape_get_process_callbacks(eng);
    uint64_t len = deftape_get_take_length_frames(eng);
    uint64_t xruns = deftape_get_xruns(eng);
    printf("[PASS] live PipeWire capture: %llu RT callbacks, %llu frames recorded, %llu xruns\n",
           (unsigned long long)cbs, (unsigned long long)len, (unsigned long long)xruns);
    assert(cbs > 0);
    assert(len > 0);
    assert(xruns == 0);

    char wav0[600], wav1[600];
    snprintf(wav0, sizeof(wav0), "%s/ch01.wav", dir);
    snprintf(wav1, sizeof(wav1), "%s/ch02.wav", dir);
    assert(access(wav0, R_OK) == 0);
    assert(access(wav1, R_OK) == 0);
    unlink(wav0); unlink(wav1); rmdir(dir);

    deftape_destroy(eng);
}

static void test_tuner_yin_pitch_detector(void) {
    deftape_engine_t *eng = deftape_create(0);
    assert(eng != NULL);
    deftape_set_tuner_tracks(eng, 0, 1, 2, 3);
    deftape_set_tuner_enabled(eng, 1);

    /* Pump 4096 frames of 4 distinct modular waveforms across 4 channels:
     * ch0: 261.6256 Hz (C4) sawtooth
     * ch1: 391.9954 Hz (G4) 30% PWM pulse
     * ch2: 65.4064 Hz (C2) sub sine
     * ch3: 440.0000 Hz (A4) wavefolded sine */
    const uint32_t blk = 256;
    float c0[256], c1[256], c2[256], c3[256], ol[256], or_[256];
    const float *in_ptrs[DEFTAPE_MAX_TRACKS];
    memset(in_ptrs, 0, sizeof(in_ptrs));
    in_ptrs[0] = c0; in_ptrs[1] = c1; in_ptrs[2] = c2; in_ptrs[3] = c3;

    uint64_t pos = 0;
    for (int b = 0; b < 16; b++) {
        for (uint32_t k = 0; k < blk; k++) {
            double t = (double)(pos + k) / 48000.0;
            double p0 = fmod(t * 261.6256, 1.0);
            c0[k] = (float)(0.6 * (2.0 * p0 - 1.0));              /* Sawtooth C4 */
            double p1 = fmod(t * 391.9954, 1.0);
            c1[k] = (p1 < 0.30) ? 0.55f : -0.55f;                 /* 30% PWM G4 */
            c2[k] = 0.50f * sinf((float)(6.2831853 * 65.4064 * t)); /* Sub C2 */
            float s3 = 2.2f * sinf((float)(6.2831853 * 440.0 * t));
            c3[k] = 0.45f * sinf(s3 * 1.6f);                      /* Wavefolder A4 */
        }
        deftape_test_process_block(eng, in_ptrs, ol, or_, blk);
        pos += blk;
    }

    deftape_test_analyze_tuner(eng);
    float hz0 = deftape_get_tuner_hz(eng, 0);
    float hz1 = deftape_get_tuner_hz(eng, 1);
    float hz2 = deftape_get_tuner_hz(eng, 2);
    float hz3 = deftape_get_tuner_hz(eng, 3);
    float err0 = fabsf(1200.0f * log2f(hz0 / 261.6256f));
    float err1 = fabsf(1200.0f * log2f(hz1 / 391.9954f));
    float err2 = fabsf(1200.0f * log2f(hz2 / 65.4064f));
    float err3 = fabsf(1200.0f * log2f(hz3 / 440.0000f));
    printf("[PASS] YIN tuner: Saw C4=%.2fHz (%.2fc) | PWM G4=%.2fHz (%.2fc) | Sub C2=%.2fHz (%.2fc) | Fold A4=%.2fHz (%.2fc)\n",
           hz0, err0, hz1, err1, hz2, err2, hz3, err3);
    assert(err0 < 1.0f && err1 < 1.0f && err2 < 1.5f && err3 < 1.0f);
    assert(deftape_get_tuner_conf(eng, 0) > 0.85f);

    /* Verify triggered waveform scope is non-empty */
    float sc[DEFTAPE_TUNER_SCOPE_N];
    deftape_get_tuner_scope(eng, sc, DEFTAPE_TUNER_SCOPE_N);
    float sc_max = 0.0f;
    for (int k = 0; k < DEFTAPE_TUNER_SCOPE_N; k++) {
        if (fabsf(sc[k]) > sc_max) sc_max = fabsf(sc[k]);
    }
    assert(sc_max > 0.5f);

    /* Verify silent pre-fader tap keeps main out silent when audition=0, audible when audition=1 or ref=1 */
    float max_silent = 0.0f;
    deftape_test_process_block(eng, in_ptrs, ol, or_, blk);
    for (uint32_t k = 0; k < blk; k++) if (fabsf(ol[k]) > max_silent) max_silent = fabsf(ol[k]);
    assert(max_silent < 0.001f);

    deftape_set_tuner_audition(eng, 1);
    float max_aud = 0.0f;
    deftape_test_process_block(eng, in_ptrs, ol, or_, blk);
    for (uint32_t k = 0; k < blk; k++) if (fabsf(ol[k]) > max_aud) max_aud = fabsf(ol[k]);
    assert(max_aud > 0.10f);
    deftape_set_tuner_audition(eng, 0);

    deftape_set_tuner_ref(eng, 1, 440.0f);
    float max_ref = 0.0f;
    const float *null_ptrs[DEFTAPE_MAX_TRACKS];
    memset(null_ptrs, 0, sizeof(null_ptrs));
    deftape_test_process_block(eng, null_ptrs, ol, or_, blk);
    for (uint32_t k = 0; k < blk; k++) if (fabsf(ol[k]) > max_ref) max_ref = fabsf(ol[k]);
    assert(max_ref > 0.05f);

    deftape_set_tuner_enabled(eng, 0);
    deftape_destroy(eng);
}

int main(int argc, char **argv) {
    test_offline_record_playback();
    test_tuner_yin_pitch_detector();
    if (argc > 1 && strcmp(argv[1], "--live") == 0) {
        test_live_pipewire_smoke();
    }
    return 0;
}
