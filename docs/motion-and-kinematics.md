# A stationary tool tip can require moving joints

Author: Carter Schonwald

This is a worked design argument for the motion boundary, backed by an executable
comparison in `Fleetholm.Reference.HeadKinematics`. It proposes no finalized API.
The immediate question is what must change when the printer implementation is a
specialization of a machine controller rather than the definition of one.

## Three different objects

A requested tool motion, a machine's joint motion, and the time taken to perform
that motion are different objects. A machine model connects the first two; a
time law connects a path to velocities and accelerations. Conflating them is easy
on a Cartesian printer because tool translation and slide translation coincide.
The distinction becomes observable as soon as a rotary joint moves a tool with
nonzero length.

LinuxCNC's [machine-tool kinematics exposition][linuxcnc] constructs the relative
tool/work transform from the structural links of a machine. Lynch and Park's
[forward-kinematics exposition][modern-robotics] develops the corresponding
composition for serial mechanisms with prismatic and revolute joints. The shared
subject is mechanism geometry. “Machine tool” and “robot” do not need separate
kinematic foundations in Fleetholm.

## A deliberately explicit mechanism

Consider three Cartesian slides locating a rotary-head pivot at
\(r=(x,y,z)\). Three coincident rotary joints give the head orientation

\[
R(a,b,c)=R_z(c)R_y(b)R_x(a).
\]

These are active right-handed rotations; the rightmost rotation acts first.
The angles are joint coordinates. The tip is a distance \(L\) along the head's
negative local Z direction, so its world position is

\[
p=r+R(a,b,c)(0,0,-L)^T.
\]

Coincident pivots are an assumption of this example. Offset pivots, moving
workpieces, gantries with coupled drives, and closed mechanisms require their
own structural descriptions. This example is not a universal six-axis model.

For prescribed joint angles and a prescribed tip position, compensating the
slides is particularly simple:

\[
r=p-R(a,b,c)(0,0,-L)^T.
\]

This equation does not solve for the angles. It therefore makes no claim about
orientation inverse kinematics, branch selection, singularity handling, or
rotary travel limits. Those remain separate design obligations.

The executable comparison evaluates the offset in two ways. `ClosedForm`
expands the third column of the rotation matrix:

\[
R e_z=
\begin{pmatrix}
\cos c\sin b\cos a+\sin c\sin a\\
\sin c\sin b\cos a-\cos c\sin a\\
\cos b\cos a
\end{pmatrix}.
\]

`JointComposition` applies the three rotations successively to the tool vector.
Both preserve length quantities while using dimensionless rotation coefficients.
Angles have their own type. No distance is formed by adding squared millimetres
to squared radians.

## Geometry supplies derivatives; timing supplies rates

Let \(s\) be a dimensionless path parameter, and write the lifted joint path as
\(q(s)\). The reference stores its value, first derivative, and second derivative
as a `Jet`. These are derivatives, not factorial-scaled Taylor coefficients.
Because \(s\) is dimensionless, each component's derivatives retain that
component's units: length for a slide and angle for a rotary joint.

A time law \(s(t)\) then gives

\[
\dot q=q'\dot s,
\qquad
\ddot q=q''\dot s^2+q'\ddot s.
\]

The first acceleration term survives at constant progress speed. Consequently,
reusing a linear map of Cartesian acceleration is insufficient for nonlinear
kinematics. Joint limits constrain both the time law and the geometry along it.

The implementation propagates second derivatives through products and sine/cosine
using the product and chain rules. It has no finite-difference dependency in the
kinematic calculation. Finite differences are an independent test observation.

## A numerical witness with physical units

Take \(L=100\) mm, hold \(p=(200,150,50)\) mm fixed, and choose
\(a=c=0\), \(b(s)=\pi s/2\). The required slide coordinates are

\[
x=200+100\sin(\pi s/2),\quad y=150,\quad
z=50+100\cos(\pi s/2).
\]

At an instant with \(s=0\), \(\dot s=0.5\;\mathrm{s}^{-1}\), and
\(\ddot s=0.2\;\mathrm{s}^{-2}\), the implementation produces:

| Observation | Value |
|---|---:|
| Tip translation velocity and acceleration | zero |
| X slide velocity | \(25\pi\approx78.5398\) mm/s |
| X slide acceleration | \(10\pi\approx31.4159\) mm/s² |
| Z slide acceleration | \(-25\pi^2/4\approx-61.6850\) mm/s² |
| B joint velocity | \(\pi/4\) rad/s |
| B joint acceleration | \(\pi/10\) rad/s² |

This is an instantaneous kinematic witness, not a complete trajectory starting
from rest. It demonstrates why zero tip displacement cannot imply zero required
joint motion or zero duration. It also catches an implementation that drops the
curvature term from acceleration.

## What the executable evidence establishes

`cabal test numerics --offline --test-show-details=direct` runs the comparison.
It covers 15 combinations of 50–200 mm tool length and path samples with all
three angles varying. Tests compare both methods through second derivatives,
use one method's compensation with the other's forward calculation, and compare
derivatives against centered differences of positions. A separate analytic test
checks the fixed-tip witness and both terms of the retiming rule.

Numerical agreement is tested at 10⁻⁹ mm for the value/parameter-derivative
comparison. Finite-difference tolerances are looser because differencing adds
truncation and cancellation error. These thresholds are regression thresholds
for this computation, not a calibration result, physical precision claim, or a
selected production error budget. The comparison does not establish runtime
cost or the best numerical representation.

## The boundary to review

The experiment supports separating four concerns: a task request, a mechanism's
relation between joint configuration and tool/work pose, a continuous joint path,
and its time parameterization. Process behavior such as extrusion or spindle
synchronization must compose with those concerns. It cannot be defined as an
extra Euclidean coordinate in every machine's position.

The current kernel computes tip position, not a full frame-valued pose. It also
accepts local angle derivatives rather than constructing a global orientation
path. Extending either part requires a representation decision still owed to
Carter; this kernel does not settle it by naming a type `Configuration`.

The two implementations need not become competing user APIs. Joint composition
can retain the machine's structure while a compiler specializes it into a direct
kernel. They can also remain separate reference and executable implementations.
Which arrangement earns its complexity depends on the next examples and on
measured cost. Neither has been selected here.

[linuxcnc]: https://www.linuxcnc.org/docs/html/motion/5-axis-kinematics.html
[modern-robotics]: https://modernrobotics.northwestern.edu/nu-gm-book-resource/4-1-1-product-of-exponentials-formula-in-the-space-frame/
