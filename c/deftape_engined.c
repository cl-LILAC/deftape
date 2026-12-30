#define _POSIX_C_SOURCE 200809L
#include "deftape_engine.h"
#include "deftape_shm.h"

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>

static volatile sig_atomic_t g_quit = 0;

static void on_sig(int sig) {
    (void)sig;
    g_quit = 1;
}

static void write_all(int fd, const char *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
        ssize_t n = write(fd, buf + off, len - off);
        if (n < 0) {
            if (errno == EINTR) continue;
            return;
        }
        off += (size_t)n;
    }
}

static void send_line(int fd, const char *line) {
    write_all(fd, line, strlen(line));
    write_all(fd, "\n", 1);
}

static void publish_shm(deftape_engine_t *eng, deftape_shm_t *shm) {
    if (!eng || !shm) return;
    uint32_t flags = 0;
    if (deftape_is_pipewire_connected(eng)) flags |= DEFTAPE_FLAG_PW_CONNECTED;
    if (deftape_is_playing(eng))            flags |= DEFTAPE_FLAG_PLAYING;
    if (deftape_is_recording(eng))          flags |= DEFTAPE_FLAG_RECORDING;

    shm->sample_rate        = deftape_sample_rate(eng);
    shm->flags              = flags;
    shm->catalog_gen        = deftape_get_catalog_gen(eng);
    shm->position_frames    = deftape_get_position_frames(eng);
    shm->take_length_frames = deftape_get_take_length_frames(eng);
    shm->xruns              = deftape_get_xruns(eng);
    shm->process_callbacks  = deftape_get_process_callbacks(eng);
    shm->disk_write_mbps    = deftape_get_disk_write_mbps(eng);
    shm->master_peak_l      = deftape_get_master_peak_l(eng);
    shm->master_peak_r      = deftape_get_master_peak_r(eng);
    for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
        shm->track_peak[i]    = deftape_get_track_peak(eng, i);
        shm->track_rms[i]     = deftape_get_track_rms(eng, i);
        shm->track_clipped[i] = (uint8_t)(deftape_get_track_clipped(eng, i) ? 1 : 0);
    }
    for (int b = 0; b < DEFTAPE_MAX_AUX_BUSES; b++) {
        shm->aux_peak_l[b] = deftape_get_aux_peak_l(eng, b);
        shm->aux_peak_r[b] = deftape_get_aux_peak_r(eng, b);
    }
    shm->tuner_enabled = (uint32_t)(deftape_get_tuner_enabled(eng) ? 1 : 0);
    shm->tuner_seq     = deftape_get_tuner_seq(eng);
    for (int s = 0; s < DEFTAPE_TUNER_SLOTS; s++) {
        shm->tuner_tracks[s] = (int32_t)deftape_get_tuner_track(eng, s);
        shm->tuner_hz[s]     = deftape_get_tuner_hz(eng, s);
        shm->tuner_conf[s]   = deftape_get_tuner_conf(eng, s);
        shm->tuner_rms[s]    = deftape_get_tuner_rms(eng, s);
    }
    if (shm->tuner_enabled) {
        deftape_get_tuner_scope(eng, shm->tuner_scope, DEFTAPE_TUNER_SCOPE_N);
    }
    __sync_synchronize();
}

static void sanitize_field(char *s) {
    for (; *s; s++) {
        if (*s == '\t' || *s == '\n' || *s == '\r') *s = ' ';
    }
}

static void handle_command(deftape_engine_t *eng, deftape_shm_t *shm, int cfd, char *line) {
    /* Trim trailing CR/LF */
    size_t len = strlen(line);
    while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r')) {
        line[--len] = '\0';
    }
    if (len == 0) return;

    char resp[512];
    int track = 0, ival = 0;
    uint32_t u1 = 0, u2 = 0;
    unsigned long long u64 = 0;
    float fval = 0.0f;

    if (strcmp(line, "PING") == 0) {
        send_line(cfd, "OK PONG");
    } else if (strcmp(line, "PID") == 0) {
        snprintf(resp, sizeof(resp), "OK %d", (int)getpid());
        send_line(cfd, resp);
    } else if (strcmp(line, "SHUTDOWN") == 0) {
        send_line(cfd, "OK BYE");
        g_quit = 1;
    } else if (strncmp(line, "SET_TAKE_DIR ", 13) == 0) {
        int r = deftape_set_take_dir(eng, line + 13);
        send_line(cfd, r == 0 ? "OK" : "ERR set_take_dir");
    } else if (strcmp(line, "PLAY") == 0) {
        deftape_play(eng);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (strcmp(line, "STOP") == 0) {
        deftape_stop(eng);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (strcmp(line, "REC_START") == 0) {
        deftape_record_start(eng);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (strcmp(line, "REC_STOP") == 0) {
        deftape_record_stop(eng);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (sscanf(line, "SEEK %llu", &u64) == 1) {
        deftape_seek(eng, (uint64_t)u64);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (sscanf(line, "GAIN %d %f", &track, &fval) == 2) {
        deftape_set_track_gain(eng, track, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "TRIM %d %f", &track, &fval) == 2) {
        deftape_set_track_trim(eng, track, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "PAN %d %f", &track, &fval) == 2) {
        deftape_set_track_pan(eng, track, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "ARM %d %d", &track, &ival) == 2) {
        deftape_set_track_armed(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "MON %d %d", &track, &ival) == 2) {
        deftape_set_track_monitor(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "MUTE %d %d", &track, &ival) == 2) {
        deftape_set_track_mute(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "SOLO %d %d", &track, &ival) == 2) {
        deftape_set_track_solo(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "STEREO %d %d", &track, &ival) == 2) {
        deftape_set_track_stereo_head(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "AUX_SEND %d %d %f", &track, &ival, &fval) == 3) {
        deftape_set_track_aux_send(eng, track, ival, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "AUX_GAIN %d %f", &track, &fval) == 2) {
        deftape_set_aux_gain(eng, track, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "AUX_PRE %d %d", &track, &ival) == 2) {
        deftape_set_aux_pre(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "AUX_MONO %d %d", &track, &ival) == 2) {
        deftape_set_aux_mono(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "AUX_RETURN %d %d", &track, &ival) == 2) {
        deftape_set_aux_return_track(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "AUX_ROUTE %d %d", &track, &ival) == 2) {
        deftape_set_aux_out_pair(eng, track, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "MASTER_GAIN %f", &fval) == 1) {
        deftape_set_master_gain(eng, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "MASTER_DIM %d", &ival) == 1) {
        deftape_set_master_dim(eng, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "MASTER_MONO %d", &ival) == 1) {
        deftape_set_master_mono(eng, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "TUNER_ENABLE %d", &ival) == 1) {
        deftape_set_tuner_enabled(eng, ival);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (strncmp(line, "TUNER_TRACKS ", 13) == 0) {
        int t0 = -1, t1 = -1, t2 = -1, t3 = -1;
        if (sscanf(line + 13, "%d %d %d %d", &t0, &t1, &t2, &t3) == 4) {
            deftape_set_tuner_tracks(eng, t0, t1, t2, t3);
            publish_shm(eng, shm);
            send_line(cfd, "OK");
        } else {
            send_line(cfd, "ERR tuner_tracks");
        }
    } else if (sscanf(line, "TUNER_AUDITION %d", &ival) == 1) {
        deftape_set_tuner_audition(eng, ival);
        send_line(cfd, "OK");
    } else if (sscanf(line, "TUNER_REF %d %f", &ival, &fval) == 2) {
        deftape_set_tuner_ref(eng, ival, fval);
        send_line(cfd, "OK");
    } else if (sscanf(line, "CLEAR_CLIP %d", &track) == 1) {
        deftape_clear_track_clip(eng, track);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (strcmp(line, "CLEAR_ALL_CLIPS") == 0) {
        deftape_clear_all_clips(eng);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (sscanf(line, "PATCH %d %u %u", &track, &u1, &u2) == 3) {
        int r = deftape_patch_track_port(eng, track, u1, u2);
        send_line(cfd, r == 0 ? "OK" : "ERR patch");
    } else if (sscanf(line, "UNPATCH %d", &track) == 1) {
        deftape_unpatch_track(eng, track);
        send_line(cfd, "OK");
    } else if (sscanf(line, "SET_SINK %u", &u1) == 1) {
        int r = deftape_set_output_sink(eng, u1);
        send_line(cfd, r == 0 ? "OK" : "ERR sink");
    } else if (strcmp(line, "RESCAN") == 0) {
        deftape_request_rescan(eng);
        send_line(cfd, "OK");
    } else if (sscanf(line, "WAIT_READY %d", &ival) == 1) {
        int ok = deftape_wait_ready(eng, ival);
        publish_shm(eng, shm);
        snprintf(resp, sizeof(resp), "OK %d", ok);
        send_line(cfd, resp);
    } else if (strcmp(line, "FLUSH_DISK") == 0) {
        deftape_test_flush_disk(eng);
        publish_shm(eng, shm);
        send_line(cfd, "OK");
    } else if (strcmp(line, "STATUS") == 0) {
        char st[DEFTAPE_NAME_LEN];
        deftape_get_status_text(eng, st, sizeof(st));
        sanitize_field(st);
        snprintf(resp, sizeof(resp), "OK %s", st);
        send_line(cfd, resp);
    } else if (strcmp(line, "SINK_LABEL") == 0) {
        char sk[DEFTAPE_NAME_LEN];
        deftape_get_active_sink_label(eng, sk, sizeof(sk));
        sanitize_field(sk);
        snprintf(resp, sizeof(resp), "OK %s", sk);
        send_line(cfd, resp);
    } else if (strcmp(line, "TRACK_SOURCES") == 0) {
        snprintf(resp, sizeof(resp), "OK %d", DEFTAPE_MAX_TRACKS);
        send_line(cfd, resp);
        for (int i = 0; i < DEFTAPE_MAX_TRACKS; i++) {
            char lbl[DEFTAPE_NAME_LEN];
            deftape_get_track_source_label(eng, i, lbl, sizeof(lbl));
            sanitize_field(lbl);
            snprintf(resp, sizeof(resp), "%d\t%s", deftape_get_track_source_kind(eng, i), lbl);
            send_line(cfd, resp);
        }
    } else if (strcmp(line, "SOURCES") == 0) {
        int n = deftape_pw_source_count(eng);
        snprintf(resp, sizeof(resp), "OK %d", n);
        send_line(cfd, resp);
        for (int i = 0; i < n; i++) {
            uint32_t nid = 0, pid = 0;
            int kind = 0;
            char lbl[DEFTAPE_NAME_LEN], pn[DEFTAPE_NAME_LEN];
            if (deftape_pw_source_info(eng, i, &nid, &pid, &kind, lbl, sizeof(lbl), pn, sizeof(pn)) == 0) {
                sanitize_field(lbl);
                sanitize_field(pn);
                snprintf(resp, sizeof(resp), "%u\t%u\t%d\t%s\t%s", nid, pid, kind, lbl, pn);
                send_line(cfd, resp);
            } else {
                send_line(cfd, "0\t0\t0\t\t");
            }
        }
    } else if (strcmp(line, "SINKS") == 0) {
        int n = deftape_pw_sink_count(eng);
        snprintf(resp, sizeof(resp), "OK %d", n);
        send_line(cfd, resp);
        for (int i = 0; i < n; i++) {
            uint32_t nid = 0;
            char lbl[DEFTAPE_NAME_LEN];
            if (deftape_pw_sink_info(eng, i, &nid, lbl, sizeof(lbl)) == 0) {
                sanitize_field(lbl);
                snprintf(resp, sizeof(resp), "%u\t%s", nid, lbl);
                send_line(cfd, resp);
            } else {
                send_line(cfd, "0\t");
            }
        }
    } else {
        send_line(cfd, "ERR unknown");
    }
}

int main(int argc, char **argv) {
    const char *sock_path = NULL;
    const char *shm_path = NULL;
    int enable_pw = 1;
    int daemonize = 0;
    pid_t parent_pid = 0;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--sock") == 0 && i + 1 < argc) sock_path = argv[++i];
        else if (strcmp(argv[i], "--shm") == 0 && i + 1 < argc) shm_path = argv[++i];
        else if (strcmp(argv[i], "--offline") == 0) enable_pw = 0;
        else if (strcmp(argv[i], "--daemon") == 0) daemonize = 1;
        else if (strcmp(argv[i], "--parent-pid") == 0 && i + 1 < argc) parent_pid = (pid_t)atoi(argv[++i]);
    }
    if (!sock_path || !shm_path) {
        fprintf(stderr, "Usage: %s --sock <path> --shm <path> [--offline] [--daemon] [--parent-pid <pid>]\n", argv[0]);
        return 2;
    }

    if (daemonize) {
        setsid();
        int devnull = open("/dev/null", O_RDWR);
        if (devnull >= 0) {
            dup2(devnull, STDIN_FILENO);
            dup2(devnull, STDOUT_FILENO);
            dup2(devnull, STDERR_FILENO);
            if (devnull > 2) close(devnull);
        }
    }

    signal(SIGINT, on_sig);
    signal(SIGTERM, on_sig);
    signal(SIGPIPE, SIG_IGN);

    /* Create & map 4 KB shared-memory telemetry page */
    int shm_fd = open(shm_path, O_RDWR | O_CREAT | O_TRUNC, 0600);
    if (shm_fd < 0) {
        perror("open shm");
        return 1;
    }
    if (ftruncate(shm_fd, DEFTAPE_SHM_SIZE) != 0) {
        perror("ftruncate shm");
        close(shm_fd);
        return 1;
    }
    deftape_shm_t *shm = (deftape_shm_t *)mmap(NULL, DEFTAPE_SHM_SIZE,
                                               PROT_READ | PROT_WRITE, MAP_SHARED, shm_fd, 0);
    close(shm_fd);
    if (shm == MAP_FAILED) {
        perror("mmap shm");
        return 1;
    }
    memset(shm, 0, DEFTAPE_SHM_SIZE);
    shm->magic = DEFTAPE_SHM_MAGIC;
    shm->version = DEFTAPE_SHM_VERSION;
    shm->sample_rate = DEFTAPE_SAMPLE_RATE;

    /* Create Unix domain listening socket */
    unlink(sock_path);
    int lfd = socket(AF_UNIX, SOCK_STREAM, 0);
    if (lfd < 0) {
        perror("socket");
        return 1;
    }
    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    snprintf(addr.sun_path, sizeof(addr.sun_path), "%s", sock_path);
    if (bind(lfd, (struct sockaddr *)&addr, sizeof(addr)) != 0) {
        perror("bind");
        close(lfd);
        return 1;
    }
    chmod(sock_path, 0600);
    if (listen(lfd, 8) != 0) {
        perror("listen");
        close(lfd);
        return 1;
    }

    /* Start native PipeWire RT engine (returns <1ms, async PipeWire setup) */
    deftape_engine_t *eng = deftape_create(enable_pw);
    if (!eng) {
        fprintf(stderr, "deftape_create failed\n");
        close(lfd);
        unlink(sock_path);
        return 1;
    }
    publish_shm(eng, shm);

    /* Event loop: accept up to 8 concurrent clients (UI + REPL + CLI + MCP) & publish telemetry at ~120 Hz */
    enum { MAX_CLIENTS = 8 };
    int cfds[MAX_CLIENTS];
    char rxbuf[MAX_CLIENTS][4096];
    size_t rxlen[MAX_CLIENTS];
    for (int i = 0; i < MAX_CLIENTS; i++) { cfds[i] = -1; rxlen[i] = 0; }
    int parent_check_ticks = 0;

    while (!g_quit) {
        struct pollfd pfds[1 + MAX_CLIENTS];
        int pmap[1 + MAX_CLIENTS];
        int nfds = 0;
        pfds[nfds].fd = lfd;
        pfds[nfds].events = POLLIN;
        pmap[nfds] = -1;
        nfds++;
        for (int i = 0; i < MAX_CLIENTS; i++) {
            if (cfds[i] >= 0) {
                pfds[nfds].fd = cfds[i];
                pfds[nfds].events = POLLIN;
                pmap[nfds] = i;
                nfds++;
            }
        }

        int pr = poll(pfds, (nfds_t)nfds, 8);
        publish_shm(eng, shm);

        if (parent_pid > 1 && ++parent_check_ticks >= 60) {
            parent_check_ticks = 0;
            if (kill(parent_pid, 0) != 0 && errno == ESRCH) {
                g_quit = 1;
                break;
            }
        }

        if (pr <= 0) continue;

        if (pfds[0].revents & POLLIN) {
            int nfd = accept(lfd, NULL, NULL);
            if (nfd >= 0) {
                int slot = -1;
                for (int i = 0; i < MAX_CLIENTS; i++) {
                    if (cfds[i] < 0) { slot = i; break; }
                }
                if (slot >= 0) {
                    cfds[slot] = nfd;
                    rxlen[slot] = 0;
                } else {
                    close(nfd);
                }
            }
        }

        for (int p = 1; p < nfds; p++) {
            int slot = pmap[p];
            if (slot < 0 || cfds[slot] < 0) continue;
            if (!(pfds[p].revents & (POLLIN | POLLHUP | POLLERR))) continue;

            ssize_t n = read(cfds[slot], rxbuf[slot] + rxlen[slot], sizeof(rxbuf[slot]) - 1 - rxlen[slot]);
            if (n <= 0) {
                close(cfds[slot]);
                cfds[slot] = -1;
                rxlen[slot] = 0;
            } else {
                rxlen[slot] += (size_t)n;
                rxbuf[slot][rxlen[slot]] = '\0';
                char *start = rxbuf[slot];
                char *nl;
                while ((nl = strchr(start, '\n')) != NULL) {
                    *nl = '\0';
                    handle_command(eng, shm, cfds[slot], start);
                    start = nl + 1;
                    if (g_quit) break;
                }
                size_t rem = rxlen[slot] - (size_t)(start - rxbuf[slot]);
                if (rem > 0 && start != rxbuf[slot]) memmove(rxbuf[slot], start, rem);
                rxlen[slot] = rem;
                if (rxlen[slot] >= sizeof(rxbuf[slot]) - 1) rxlen[slot] = 0;
            }
            if (g_quit) break;
        }
    }

    for (int i = 0; i < MAX_CLIENTS; i++) {
        if (cfds[i] >= 0) close(cfds[i]);
    }
    close(lfd);
    deftape_destroy(eng);
    munmap(shm, DEFTAPE_SHM_SIZE);
    unlink(sock_path);
    unlink(shm_path);
    return 0;
}
