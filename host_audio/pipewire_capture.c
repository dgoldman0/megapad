// SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
// SPDX-License-Identifier: Apache-2.0
/* Timestamp PCM at the graph callback and deliver whole blocks to a borrowed
 * Unix sequenced-packet socket. The audio thread never waits for MegaPad. */
#include <pipewire/filter.h>
#include <pipewire/pipewire.h>
#include <spa/node/io.h>
#include <endian.h>
#include <errno.h>
#include <limits.h>
#include <math.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <time.h>

struct header {
    uint32_t clock_id, channels, rate, frames;
    uint64_t first, ready_ns, next_ns, xrun, dropped, sent_ns;
};
_Static_assert(sizeof(struct header) == 64, "capture header wire layout");

struct capture {
    struct pw_main_loop *loop;
    void **ports;
    uint32_t channels, max_frames;
    int fd, error, timing;
    uint64_t dropped;
    struct header *packet;
};

static void process(void *userdata, struct spa_io_position *pos)
{
    struct capture *c = userdata;
    const struct spa_io_clock *clock = &pos->clock;
    uint64_t n = clock->duration;
    if (n == 0) return;
    if (n > c->max_frames || clock->rate.num != 1 || clock->rate.denom == 0) {
        c->dropped += n;
        return;
    }
    struct header *h = c->packet;
    uint16_t *out = (uint16_t *)(h + 1);
    for (uint32_t ch = 0; ch < c->channels; ch++) {
        const float *src = pw_filter_get_dsp_buffer(c->ports[ch], n);
        if (!src) {
            c->dropped += n;
            return;
        }
        for (uint32_t i = 0; i < n; i++) {
            float f = src[i];
            int value = isnan(f) ? 0 : f >= 1 ? 32767 : f <= -1 ? -32768 :
                        (int)lrintf(f * 32768.f);
            if (value > 32767) value = 32767;
            out[i * c->channels + ch] = htole16((uint16_t)value);
        }
    }
    *h = (struct header){htole32(clock->id), htole32(c->channels),
        htole32(clock->rate.denom), htole32(n), htole64(clock->position),
        htole64(clock->nsec), htole64(clock->next_nsec),
        htole64(clock->xrun), htole64(c->dropped), 0};
    size_t bytes = sizeof(*h) + n * c->channels * sizeof(*out);
    if (c->timing) {
        struct timespec now;
        if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) {
            c->dropped += n;
            return;
        }
        h->sent_ns = htole64((uint64_t)now.tv_sec * 1000000000ULL + now.tv_nsec);
    }
    if (send(c->fd, h, bytes, MSG_DONTWAIT | MSG_NOSIGNAL) < 0)
        c->dropped += n;
}

static void state_changed(void *userdata, enum pw_filter_state old,
                          enum pw_filter_state state, const char *error)
{
    struct capture *c = userdata;
    (void)old;
    if (state == PW_FILTER_STATE_ERROR || state == PW_FILTER_STATE_UNCONNECTED) {
        if (error) fprintf(stderr, "capture: %s\n", error);
        c->error = 1;
        pw_main_loop_quit(c->loop);
    }
}

static void stop(void *userdata, int signal_number)
{
    (void)signal_number;
    pw_main_loop_quit(userdata);
}

static int number(const char *s, long low, long high, long *out)
{
    char *end;
    errno = 0;
    long value = strtol(s, &end, 10);
    if (errno || end == s || *end || value < low || value > high) return -1;
    *out = value;
    return 0;
}

int main(int argc, char **argv)
{
    long fd, channels, frames;
    if ((argc != 5 && (argc != 6 || strcmp(argv[5], "--timing") != 0)) || !*argv[1] || number(argv[2], 0, INT_MAX, &fd) ||
        number(argv[3], 1, UINT16_MAX, &channels) ||
        number(argv[4], 1, INT_MAX, &frames) ||
        (uint64_t)channels * frames > (INT_MAX - sizeof(struct header)) / 2) {
        fprintf(stderr, "usage: mp64-pw-capture NODE SOCKET_FD CHANNELS MAX_FRAMES [--timing]\n");
        return 2;
    }
    struct capture c = {.fd = fd, .channels = channels, .max_frames = frames, .timing = argc == 6};
    c.packet = malloc(sizeof(struct header) + (size_t)frames * channels * 2);
    c.ports = calloc(channels, sizeof(*c.ports));
    if (!c.packet || !c.ports) return 1;
    pw_init(NULL, NULL);
    c.loop = pw_main_loop_new(NULL);
    if (!c.loop) return 1;
    struct pw_loop *loop = pw_main_loop_get_loop(c.loop);
    pw_loop_add_signal(loop, SIGINT, stop, c.loop);
    pw_loop_add_signal(loop, SIGTERM, stop, c.loop);
    static const struct pw_filter_events events = {
        PW_VERSION_FILTER_EVENTS, .state_changed = state_changed, .process = process,
    };
    struct pw_filter *filter = pw_filter_new_simple(loop, argv[1],
        pw_properties_new(PW_KEY_NODE_NAME, argv[1], PW_KEY_MEDIA_TYPE, "Audio",
                          PW_KEY_MEDIA_CATEGORY, "Capture", PW_KEY_MEDIA_ROLE, "Production",
                          PW_KEY_NODE_AUTOCONNECT, "false", NULL), &events, &c);
    if (!filter) return 1;
    for (long ch = 0; ch < channels; ch++) {
        char port[32];
        snprintf(port, sizeof(port), "input_%ld", ch + 1);
        c.ports[ch] = pw_filter_add_port(filter, PW_DIRECTION_INPUT,
            PW_FILTER_PORT_FLAG_MAP_BUFFERS, 1,
            pw_properties_new(PW_KEY_FORMAT_DSP, "32 bit float mono audio",
                              PW_KEY_PORT_NAME, port, NULL), NULL, 0);
        if (!c.ports[ch]) return 1;
    }
    if (pw_filter_connect(filter, PW_FILTER_FLAG_RT_PROCESS, NULL, 0) < 0) return 1;
    pw_main_loop_run(c.loop);
    int result = c.error;
    pw_filter_destroy(filter);
    pw_main_loop_destroy(c.loop);
    pw_deinit();
    free(c.ports);
    free(c.packet);
    return result;
}
