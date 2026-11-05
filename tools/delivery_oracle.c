/* Isolated actual native move-slot synchronization. Author: Carter Schonwald */
#include <stdio.h>
#include <stdlib.h>
#include <stddef.h>
#include <inttypes.h>
#include "serialqueue.h"

/* Minimal structural views of fields touched by the extracted functions. */
struct syncemitter { struct list_node ss_node; struct list_head msg_queue; };
struct steppersync {
    struct serialqueue *sq;
    struct command_queue *cq;
    struct list_head se_list;
    uint64_t *move_clocks;
    int num_move_clocks;
};

/* Observe the boundary BEFORE serial transport's additional horizon clamp. */
void serialqueue_send_batch(struct serialqueue *sq, struct command_queue *cq,
                            struct list_head *msgs) {
    (void)sq; (void)cq;
    while (!list_empty(msgs)) {
        struct queue_message *m = list_first_entry(msgs, struct queue_message, node);
        printf("M %u %" PRIu64 " %" PRIu64 "\n", m->msg[0], m->min_clock, m->req_clock);
        list_del(&m->node);
        free(m);
    }
}

#include "delivery_reference_functions.h"

int main(void) {
    unsigned capacity, lanes, jobs;
    uint64_t flush;
    while (scanf("%u %u %" SCNu64 " %u", &capacity, &lanes, &flush, &jobs) == 4) {
        if (!capacity || capacity > 8 || !lanes || lanes > 3 || jobs > 255) return 2;
        uint64_t clocks[8] = {0};
        struct steppersync ss = {.move_clocks=clocks, .num_move_clocks=(int)capacity};
        struct syncemitter emitters[3];
        list_init(&ss.se_list);
        for (unsigned i=0; i<lanes; ++i) {
            list_init(&emitters[i].msg_queue);
            list_add_tail(&emitters[i].ss_node, &ss.se_list);
        }
        for (unsigned i=0; i<jobs; ++i) {
            unsigned lane, identifier;
            uint64_t required, release;
            if (scanf("%u %u %" SCNu64 " %" SCNu64, &lane, &identifier, &required, &release) != 4
                || lane >= lanes || identifier > 255) return 3;
            struct queue_message *m = calloc(1, sizeof(*m));
            if (!m) return 4;
            m->msg[0]=identifier; m->len=1; m->req_clock=required; m->min_clock=release;
            list_add_tail(&m->node, &emitters[lane].msg_queue);
        }
        steppersync_flush(&ss, flush);
        puts("E");
        for (unsigned i=0; i<lanes; ++i) {
            while (!list_empty(&emitters[i].msg_queue)) {
                struct queue_message *m = list_first_entry(&emitters[i].msg_queue, struct queue_message, node);
                list_del(&m->node); free(m);
            }
        }
    }
    return feof(stdin) ? 0 : 5;
}
