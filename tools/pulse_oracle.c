/* Actual host pulse-filter state with exact (zero-error) compression.
 * Author: Carter Schonwald. No transport or firmware is started.
 */
#include <stdio.h>
#include <stdarg.h>
#include <inttypes.h>
#include "msgblock.c"
/* Preserve the pinned upstream signed/unsigned comparisons unchanged. */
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

static void snapshot(struct stepcompress *sc) {
    int count = 0;
    struct history_steps *h;
    list_for_each_entry(h, &sc->history_list, node) count += abs(h->step_count);
    for (struct qstep *q = sc->queue_pos; q != sc->queue_next; ++q) ++count;
    printf("%" PRIu64 " %d %d", sc->next_step_clock, sc->next_step_clock ? sc->next_step_dir : -1, count);
    list_for_each_entry_reverse(h, &sc->history_list, node) {
        for (int i = 0; i < abs(h->step_count); ++i) {
            int64_t clock = (int64_t)h->first_clock + (int64_t)i*h->interval + (int64_t)h->add*i*(i+1)/2;
            printf(" %" PRIi64 " %d", clock, h->step_count > 0);
        }
    }
    for (struct qstep *q = sc->queue_pos; q != sc->queue_next; ++q) {
        uint64_t clock = sc->last_step_clock + (uint32_t)(q->clock32-(uint32_t)sc->last_step_clock);
        printf(" %" PRIu64 " %d", clock, sc->sdir);
    }
    putchar('\n');
}

int main(void) {
    unsigned frequency;
    int count;
    if (scanf("%u %d", &frequency, &count) != 2 || !frequency || count < 1 || count > 1000) return 2;
    struct list_head messages;
    list_init(&messages);
    struct stepcompress *sc = stepcompress_alloc(&messages);
    if (!sc) return 3;
    stepcompress_fill(sc, 0, 0, 1, 2);
    stepcompress_set_time(sc, 0., frequency);
    for (int i = 0; i < count; ++i) {
        int op, direction, ret;
        uint64_t clock;
        if (scanf("%d %" SCNu64 " %d", &op, &clock, &direction) != 3) return 4;
        if (op == 0) {
            double print_time = (double)clock/frequency;
            /* Check the source conversion expression before append so this
             * experiment isolates selection from floating clock conversion. */
            uint64_t converted = sc->last_step_clock + (uint64_t)((print_time-sc->last_step_print_time)*sc->mcu_freq);
            if (converted != clock) return 5;
            ret = stepcompress_append(sc, direction, print_time, 0.);
        } else if (op == 1) {
            ret = stepcompress_commit(sc);
        } else if (op == 2) {
            ret = stepcompress_flush(sc, clock);
        } else return 6;
        if (ret) return 7;
        snapshot(sc);
    }
    stepcompress_free(sc);
    message_queue_free(&messages);
    return 0;
}
