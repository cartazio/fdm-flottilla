/* Native host input-shaper oracle. Author: Carter Schonwald
 * Includes the separately pinned upstream implementation, without a printer.
 */
#include <stdio.h>
#include <math.h>
#include "trapq.c"
/* Upstream checks negativity before its two int/ARRAY_SIZE comparisons. Keep
 * that source intact and suppress this warning only around its inclusion. */
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wsign-compare"
#include "kin_shaper.c"
#pragma clang diagnostic pop
#include "kin_cartesian.c"
#include "kin_corexy.c"

int main(void) {
    int count, queries;
    double origin[3];
    while (scanf("%d %d %lf %lf %lf", &count, &queries, &origin[0], &origin[1], &origin[2]) == 5) {
        if (count < 1 || count > 128 || queries < 1 || queries > 1024) return 2;
        struct stepper_kinematics *base[5], *shaped[5];
        for (int i = 0; i < 5; ++i) {
            base[i] = i < 3 ? cartesian_stepper_alloc('x'+i) : corexy_stepper_alloc(i == 3 ? '+' : '-');
            shaped[i] = input_shaper_alloc();
            if (!base[i] || !shaped[i] || input_shaper_set_sk(shaped[i], base[i])) return 3;
        }
        for (int axis = 0; axis < 3; ++axis) {
            int n;
            double a[10], t[10];
            if (scanf("%d", &n) != 1 || n < 0 || n > 10) return 4;
            for (int j = 0; j < n; ++j)
                if (scanf("%lf %lf", &t[j], &a[j]) != 2) return 5;
            for (int i = 0; i < 5; ++i)
                if (input_shaper_set_shaper_params(shaped[i], 'x'+axis, n, a, t)) return 6;
        }
        double margin = 1.;
        for (int i = 0; i < 5; ++i) {
            double before = shaped[i]->gen_steps_post_active;
            double after = shaped[i]->gen_steps_pre_active;
            if (!isfinite(before) || !isfinite(after) || before < 0. || after < 0.) return 7;
            if (before+after+1. > margin) margin = before+after+1.;
            printf("%.17g %.17g\n", before, after);
        }
        struct move *moves = calloc((size_t)count+2, sizeof(*moves));
        if (!moves) return 8;
        struct list_head head;
        list_init(&head);
        moves[0].print_time = -margin;
        moves[0].move_t = margin;
        for (int axis = 0; axis < 3; ++axis) moves[0].start_pos.axis[axis] = origin[axis];
        list_add_tail(&moves[0].node, &head);
        double time = 0.;
        for (int i = 1; i <= count; ++i) {
            struct move *m = &moves[i];
            double acceleration;
            if (scanf("%lf %lf %lf %lf %lf %lf", &m->move_t, &m->start_v, &acceleration,
                    &m->axes_r.x, &m->axes_r.y, &m->axes_r.z) != 6) return 9;
            if (m->move_t <= 0.) return 10;
            m->half_accel = acceleration/2.;
            m->print_time = time;
            for (int axis = 0; axis < 3; ++axis) {
                m->start_pos.axis[axis] = origin[axis];
                origin[axis] += m->axes_r.axis[axis] * move_get_distance(m, m->move_t);
            }
            time += m->move_t;
            list_add_tail(&m->node, &head);
        }
        moves[count+1].print_time = time;
        moves[count+1].move_t = margin;
        for (int axis = 0; axis < 3; ++axis) moves[count+1].start_pos.axis[axis] = origin[axis];
        list_add_tail(&moves[count+1].node, &head);
        for (int q = 0; q < queries; ++q) {
            double sample_time;
            if (scanf("%lf", &sample_time) != 1 || sample_time < -0.5 || sample_time > time+0.5) return 11;
            int i = 0;
            while (i < count+1 && sample_time >= moves[i+1].print_time) ++i;
            for (int k = 0; k < 5; ++k) {
                double value = shaped[k]->calc_position_cb(shaped[k], &moves[i], sample_time-moves[i].print_time);
                if (!isfinite(value)) return 12;
                printf("%.17g%c", value, k == 4 ? '\n' : ' ');
            }
        }
        for (int i = 0; i < 5; ++i) { free(shaped[i]); free(base[i]); }
        free(moves);
    }
    return feof(stdin) ? 0 : 13;
}
