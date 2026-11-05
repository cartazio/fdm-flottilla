/* Native NAK/retry branches with explicit timer/ledger stubs. Author: Carter Schonwald */
#include <stdio.h>
#include <stdint.h>
#include <inttypes.h>
#define PR_NOW 0
#define PR_FUTURE 1
#define PR_NEVER 2
#define SQPT_RETRANSMIT 0
#include "retry_constants.h"
struct reactor { int alarm; };
struct serialqueue {
    struct reactor *pr;
    uint64_t send_seq, receive_seq, last_ack_seq, ignore_nak_seq, retransmit_seq;
    int sent_queue;
    double rto;
};
static int list_empty(int *pending) { return !*pending; }
static int pollreactor_get_timer(struct reactor *pr, int which) { (void)which; return pr->alarm; }
static void pollreactor_update_timer(struct reactor *pr, int which, int when) { (void)which; pr->alarm=when; }
static void ack(struct serialqueue *sq, uint64_t rseq) {
#include "retry_ack.h"
}
static void retry(struct serialqueue *sq) {
#include "retry_attempt.h"
    sq->pr->alarm=PR_FUTURE;
}
int main(void) {
    uint64_t initial;
    unsigned count;
    while (scanf("%" SCNu64 " %u", &initial, &count)==2) {
        if (!initial || initial>15) return 2;
        struct reactor pr = {.alarm=PR_NEVER};
        struct serialqueue sq = {.pr=&pr, .send_seq=initial, .receive_seq=initial,
            .last_ack_seq=initial-1, .rto=MIN_RTO};
        for (unsigned i=0; i<count; ++i) {
            unsigned operation;
            uint64_t argument;
            if (scanf("%u %" SCNu64, &operation, &argument)!=2) return 3;
            if (operation==0) {
                if (argument<1 || argument>12 || sq.send_seq-sq.receive_seq+argument>12) return 4;
                if (!sq.sent_queue) pr.alarm=PR_FUTURE;
                sq.send_seq+=argument;
                sq.sent_queue=(int)(sq.send_seq-sq.receive_seq);
            } else if (operation==1) {
                if (argument<sq.receive_seq || argument>sq.send_seq) return 5;
                if (argument!=sq.receive_seq) {
                    sq.receive_seq=argument;
                    sq.sent_queue=(int)(sq.send_seq-sq.receive_seq);
                    pr.alarm=sq.sent_queue ? PR_FUTURE : PR_NEVER;
                }
                ack(&sq,argument);
            } else if (operation==2) {
                if (!sq.sent_queue || pr.alarm==PR_NEVER) return 6;
                retry(&sq);
            } else return 7;
            int kind=pr.alarm==PR_NEVER ? 0 : pr.alarm==PR_NOW ? 2 : 1;
            printf("%d %" PRIu64 " %" PRIu64 " %.17g\n",kind,sq.ignore_nak_seq,sq.retransmit_seq,sq.rto);
        }
        puts("E");
    }
    return feof(stdin) ? 0 : 8;
}
