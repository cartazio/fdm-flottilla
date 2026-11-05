/* Extracted native estimator arithmetic, no transport. Author: Carter Schonwald */
#include <stdio.h>
#include <math.h>
#include "roundtrip_constants.h"

struct serialqueue { double srtt, rttvar, rto, last_receive_sent_time; };
static void observe(struct serialqueue *sq, double eventtime) {
    /* eventtime is the duration; the sampling guard and attribution are excluded. */
    sq->last_receive_sent_time = 0.;
#include "roundtrip_sample.h"
}
static void backoff(struct serialqueue *sq) {
#include "roundtrip_backoff.h"
}
int main(void) {
    unsigned count;
    while (scanf("%u", &count) == 1) {
        struct serialqueue sq = {.rto=MIN_RTO};
        for (unsigned i=0; i<count; ++i) {
            unsigned operation, microseconds;
            if (scanf("%u %u", &operation, &microseconds) != 2 || operation > 1) return 2;
            if (operation) backoff(&sq);
            else observe(&sq, microseconds / 1000000.);
            printf("%.17g %.17g %.17g\n", sq.srtt, sq.rttvar, sq.rto);
        }
        puts("E");
    }
    return feof(stdin) ? 0 : 3;
}
