/* Record raw crossing requests from the pinned host solver.
 * Author: Carter Schonwald
 * This sink deliberately does not implement the stepcompress pulse filter.
 */
#include <stdio.h>
#include <math.h>
#include "trapq.c"
#include "itersolve.c"
#include "kin_cartesian.c"

struct stepcompress { int direction, count, commits; };
int stepcompress_get_step_dir(struct stepcompress *sc) { return sc->direction; }
int stepcompress_commit(struct stepcompress *sc) { ++sc->commits; return 0; }
int stepcompress_append(struct stepcompress *sc, int sdir, double print_time, double step_time) {
    if (++sc->count > 100000 || !isfinite(print_time+step_time)) return 1;
    sc->direction = sdir;
    printf("E %d %.17g\n", sdir, print_time+step_time);
    return 0;
}

int main(void) {
    int count, initial_direction;
    double pitch, commanded, position;
    if (scanf("%d %lf %lf %lf %d", &count, &pitch, &commanded, &position, &initial_direction) != 5
        || count < 1 || count > 128 || pitch <= 0.) return 2;
    struct stepper_kinematics *sk = cartesian_stepper_alloc('x');
    if (!sk) return 3;
    sk->step_dist = pitch;
    sk->commanded_pos = commanded;
    struct stepcompress sc = {initial_direction, 0, 0};
    double time = 0.;
    for (int i = 0; i < count; ++i) {
        struct move m = {0};
        double acceleration;
        if (scanf("%lf %lf %lf", &m.move_t, &m.start_v, &acceleration) != 3 || m.move_t <= 0.) return 4;
        m.half_accel = acceleration/2.;
        m.print_time = time;
        m.start_pos.x = position;
        m.axes_r.x = 1.;
        if (itersolve_gen_steps_range(sk, &sc, &m, time, time+m.move_t)) return 5;
        position += move_get_distance(&m, m.move_t);
        time += m.move_t;
    }
    printf("F %.17g %d\n", sk->commanded_pos, sc.commits);
    free(sk);
    return 0;
}
