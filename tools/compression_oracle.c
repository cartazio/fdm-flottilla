/* Native integer compression search, independently of pulse filtering/clocks.
 * Author: Carter Schonwald
 */
#include <stdio.h>
#include <stdarg.h>
#include <inttypes.h>
#include "msgblock.c"
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wsign-compare"
#include "stepcompress.c"
#pragma clang diagnostic pop

void errorf(const char *fmt, ...) {
    va_list args;
    va_start(args, fmt);
    vfprintf(stderr, fmt, args);
    va_end(args);
    fputc('\n', stderr);
}

int main(void) {
    uint64_t anchor, previous;
    unsigned error;
    int count;
    if (scanf("%" SCNu64 " %u %d", &anchor, &error, &count) != 3 || count < 1 || count > 10000) return 2;
    struct list_head messages;
    list_init(&messages);
    struct stepcompress *sc = stepcompress_alloc(&messages);
    if (!sc) return 3;
    stepcompress_fill(sc, 0, error, 1, 2);
    sc->last_step_clock = anchor;
    sc->queue = malloc((size_t)count * sizeof(*sc->queue));
    if (!sc->queue) return 4;
    sc->queue_pos = sc->queue;
    sc->queue_next = sc->queue_end = sc->queue+count;
    previous = anchor;
    for (int i = 0; i < count; ++i) {
        uint64_t tick;
        if (scanf("%" SCNu64, &tick) != 1 || tick <= previous || tick-anchor >= INT32_MAX) return 5;
        sc->queue[i].clock32 = tick;
        previous = tick;
    }
    while (sc->queue_pos < sc->queue_next) {
        struct step_move move = compress_bisect_add(sc);
        if (check_line(sc, move)) return 6;
        printf("%" PRIu64 " %u %u %d\n", sc->last_step_clock, move.interval, move.count, move.add);
        int64_t n = move.count;
        sc->last_step_clock += n*move.interval+n*(n-1)*move.add/2;
        sc->queue_pos += move.count;
    }
    stepcompress_free(sc);
    message_queue_free(&messages);
    return 0;
}
