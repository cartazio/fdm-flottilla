/* Native harness for the pinned host calculation. Author: Carter Schonwald
 * Upstream code is included from its separate checkout, not copied here.
 * Inputs describe consecutive nominal pieces; exterior support is stationary.
 */
#include <stdio.h>
#include <math.h>
#include "trapq.c"
#include "kin_extruder.c"

int main(void) {
    int count, queries;
    double width, origin;
    while (scanf("%d %lf %lf %d", &count, &width, &origin, &queries) == 4) {
        if (count < 1 || count > 128 || queries < 1 || queries > 1024 || width < 0.)
            return 2;
        struct move *moves = calloc((size_t)count + 2, sizeof(*moves));
        if (!moves) return 3;
        struct list_head head;
        list_init(&head);
        struct stepper_kinematics *sk = extruder_stepper_alloc();
        double time = 0., position = origin, margin = 1. + width;
        moves[0].print_time = -margin;
        moves[0].move_t = margin;
        moves[0].start_pos.x = origin;
        list_add_tail(&moves[0].node, &head);
        for (int i = 1; i <= count; ++i) {
            double duration, velocity, acceleration, advance;
            int eligible;
            if (scanf("%lf %lf %lf %lf %d", &duration, &velocity, &acceleration, &advance, &eligible) != 5)
                return 4;
            if (duration <= 0. || advance < 0.) return 5;
            struct move *m = &moves[i];
            m->print_time = time;
            m->move_t = duration;
            m->start_pos.x = position;
            m->start_v = velocity;
            m->half_accel = 0.5 * acceleration;
            m->axes_r.y = eligible;
            list_add_tail(&m->node, &head);
            extruder_set_pressure_advance(sk, time, advance, width);
            position += move_get_distance(m, duration);
            time += duration;
        }
        struct move *tail = &moves[count+1];
        tail->print_time = time;
        tail->move_t = margin;
        tail->start_pos.x = position;
        list_add_tail(&tail->node, &head);
        for (int q = 0; q < queries; ++q) {
            double sample_time;
            if (scanf("%lf", &sample_time) != 1) return 6;
            if (sample_time - 0.5*width < -margin || sample_time + 0.5*width >= time + margin)
                return 7;
            int i = 0;
            while (i < count+1 && sample_time >= moves[i+1].print_time) ++i;
            double value = extruder_calc_position(sk, &moves[i], sample_time-moves[i].print_time);
            if (!isfinite(value)) return 8;
            printf("%.17g\n", value);
        }
        extruder_stepper_free(sk);
        free(moves);
    }
    return feof(stdin) ? 0 : 9;
}
