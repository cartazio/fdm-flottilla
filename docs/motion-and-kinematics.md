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

The explicit implementation propagates second derivatives through products and
sine/cosine using the product and chain rules: it is a small second-order forward
AD implementation. Finite differences are an independent test observation.

`Fleetholm.Reference.HeadFunction` supplies the value-only geometry and thin
adapters for two AD interpretations. The numerical interpreters now live in
`Fleetholm.Reference.Differentiation`, independently of the machine model. Geometry
contains only ordinary rotations and translations, polymorphic in the scalar.
It can therefore evaluate with `Double`, or with the scalar algebra supplied by
[`ad`][ad]. Length quantities and angle wrappers remain present in the geometry;
the differentiation adapter unwraps output lengths at the library boundary and
restores their units when collecting derivatives. Its independent variable is
explicitly dimensionless progress, not time.

This is the useful connection to [SICM][sicm]: a coordinate path and the local
description of that path are related by a uniform mathematical operation. For
a mechanism map \(F\), put \(p(s)=F(q(s))\). The chain rule gives

\[
p'=DF(q)q',\qquad
p''=D^2F(q)[q',q']+DF(q)q''.
\]

Differentiating the composed single-input function obtains the needed
directional information without constructing the full Hessian. The reference
can use the first three terms of `ad`'s derivative tower, including zero completion
when a constant or polynomial produces a finite stream. A second interpreter
uses nested branded forward AD: one evaluation for value/first derivative,
another for the second derivative. Neither contains handwritten derivative
rules for the mechanism. Neither calculation chooses an inverse-kinematics
branch. The compensation example already
specifies the rotary coordinates and solves only for slides.

There is a representation limitation worth keeping explicit: `Jet Configuration`
uses the same record shape for coordinates and their derivatives. In this local
slide/angle chart, differentiating with respect to dimensionless progress keeps
the units unchanged. That does not make a configuration and a tangent vector
the same geometric object. A general mechanism interface still owes that
distinction, together with the transformation rule for second derivatives.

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
three angles varying. Tests compare the four derivative evaluators through second derivatives,
cross the two explicit methods' compensation and forward calculations, and compare
derivatives against centered differences of positions. A separate analytic test
checks the fixed-tip witness and both terms of the retiming rule. AD also
differentiates the value-only compensation function and a constant path.
The full matrix-frame pose is checked against the direct head calculation on
the same fifteen samples, through second derivatives.

Numerical agreement is tested at 10⁻⁹ mm for the value/parameter-derivative
comparison. Finite-difference tolerances are looser because differencing adds
truncation and cancellation error. These thresholds are regression thresholds
for this computation, not a calibration result, physical precision claim, or a
selected production error budget.

## Coordinate actions and moving frames

The separate `Fleetholm.Reference.Frame` candidate gives transforms nominal
source and destination frame types. With column vectors, a transform is an
action \(x\mapsto Rx+t\). Composition and inverse are

\[
(R,t)(S,u)=(RS,Ru+t),\qquad
(R,t)^{-1}=(R^T,-R^Tt).
\]

If \(T\) places the tool frame in a common world and \(W\) places the work
frame there, the tool-to-work transform is \(W^{-1}T\). This is unchanged by
a shared rigid placement \(G\), since \((GW)^{-1}(GT)=W^{-1}T\).
The tests check composition, inverse, relative point action, and rejection of
three frame/point/vector type mistakes by GHC.

The scalar parameter of points, vectors, and transforms is now polymorphic, so
the same operations compose over `Double` or the AD scalar algebras. Frame
labels and physical dimensions remain nominal roles. `rotation` is the smooth
mathematical map; `checkedRotation` rejects nonfinite concrete input angles.
The former is not a certificate that an evaluated transform has finite entries.
This separation avoids putting a validation branch inside the model merely to
make the scalar parameter satisfy `RealFloat`.

Each frame action evaluates coordinate values at one instant. Its vector
action \(v\mapsto Rv\) must not be confused with differentiating a moving
point in a moving frame. If \(x(t)=R(t)y(t)+a(t)\), then

\[
\dot x=\dot R y+R\dot y+\dot a,
\qquad
\ddot x=\ddot R y+2\dot R\dot y+R\ddot y+\ddot a.
\]

The moving-frame test differentiates the complete relative map. Consider a head
whose pivot translates as \((100+10s,20s,30)\) mm, with a 50 mm tool and head
tilt \(\theta(s)=0.4s+0.1s^2\) radians. Let the workpiece origin translate as
\((5s,10s^2,0)\) mm and rotate about Z by \(\phi(s)=0.6s\) radians.
Here \(s\) is dimensionless progress. Subtracting the workpiece origin from
the tool tip in world coordinates gives

\[
u(s)=\begin{pmatrix}
100+5s-50\sin\theta(s)\\
20s-10s^2\\
30-50\cos\theta(s)
\end{pmatrix}\ \mathrm{mm},
\qquad p(s)=R_z(-\phi(s))u(s).
\]

At \(s=0\), \(u=(100,0,-20)\), \(u'=(-15,20,0)\), and
\(u''=(-10,-20,8)\), all in millimetres because the parameter is dimensionless.
The differentiated relative position is

\[
p=(100,0,-20),\qquad p'=(-15,-40,0),\qquad p''=(-22,-2,8).
\]

Omitting \(2R'u'\) would give \((-46,-20,8)\) for the second derivative.
This is an analytic witness independent of the AD implementation. Five samples
also compare the composed frame expression with independently expanded point
coordinates, using different AD modes. A further test changes the common
observer with a progress-dependent translation and noncommuting rotations.
Relative position and its first two derivatives agree before and after that
change: the cancellation \((GW)^{-1}(GT)=W^{-1}T\) survives differentiation.

## A point path retains its frame through differentiation and retiming

These are parameter derivatives. `Fleetholm.Reference.PointPath` now proposes a
boundary that distinguishes the point value from its derivative vectors:

```haskell
data Sample frame = Sample
    { pointValue       :: Point frame Double
    , firstDerivative  :: Vector frame Length Double
    , secondDerivative :: Vector frame Length Double
    }

data Motion frame = Motion
    { position     :: Point frame Double
    , velocity     :: Vector frame Speed Double
    , acceleration :: Vector frame Acceleration Double
    }
```

`sample` consumes a scalar-polymorphic point path and a dimensionless progress
value. The numerical AD layer temporarily operates on scalar coordinates; the
adapter restores the same frame label and the appropriate point/vector roles.
`retime` takes a sample, a progress rate in inverse seconds, and a progress
acceleration in inverse seconds squared. It applies the chain rule without
changing the coordinate frame. Both rate types are newtypes, shared with the
head witness through `Fleetholm.Reference.TimeLaw`.

For the moving-frame sample above, take \(\dot s=0.5\;\mathrm{s}^{-1}\) and
\(\ddot s=0.2\;\mathrm{s}^{-2}\). Then

\[
\dot p=(-7.5,-20,0)\ \mathrm{mm/s},\qquad
\ddot p=(-8.5,-8.5,2)\ \mathrm{mm/s^2}.
\]

The test checks these values and independently differentiates the composition
with \(s=0.5\tau+0.1\tau^2\), where \(\tau=t/(1\ \mathrm{s})\). Both AD
modes pass. It also checks zero progress rate with nonzero acceleration and
reversed progress: velocity reverses sign, while the curvature contribution
depends on the square of the rate. These local operations do not certify that
a whole time law satisfies a machine's bounds.

GHC compilation probes reject coercing either result into another frame,
returning a derivative as a point, returning velocity as acceleration, and
passing a linear speed where a progress rate is required. Each probe has a
compiling positive control. The types do not prove smoothness or the accuracy
of a physical model; they preserve the distinctions the calculation needs.

This candidate is a Cartesian point-path interface. The local `Jet Configuration`
witness remains a coordinate calculation, not a selected general
configuration-space interface. None of these reference APIs is finalized.

## Angular motion comes from a pose derivative

`Fleetholm.Reference.PosePath` proposes a rigid-pose counterpart. Write a pose as
\((R(s),t(s))\), mapping source coordinates into destination coordinates. Its
angular derivative expressed in the destination frame is defined by

\[
[\omega]_{\times}=R'R^T,\qquad
[\omega']_{\times}=R''R^T+R'R'^T.
\]

Here \([w]_{\times}v=w\times v\). Orthogonality makes \(R'R^T\) skew-symmetric;
it therefore represents three angular components rather than nine unrelated
matrix entries. [Lynch and Park's angular-velocity exposition][angular-velocity]
develops this representation and its body-frame counterpart \(R^TR'\).
The two vectors obey \(\omega_{body}=R^T\omega\).

The second term \(R'R'^T\) is symmetric. Consequently, extracting the skew part
of \(R''R^T\) suffices for \(\omega'\). The implementation uses
\((M-M^T)/2\) before extracting the three components; this discards symmetric
rounding residue. It does not repair an invalid rotation model or certify its
conditioning. Matrix and translation coordinates are read-only observations of
the frame representation; there is no new arbitrary-matrix pose constructor.

The candidate retains \(t'\), \(t''\), \(\omega\), and \(\omega'\) as vectors
in the destination frame. Angular quantities now use the same nominal-dimension
quantity representation as linear ones. Radians are dimensionless in SI; the
semantic angular tags distinguish an angle from a length or a plain numeric
coefficient. The head witness uses these same quantities rather than a parallel
family of angular wrappers.

Retiming gives \(\omega_t=\omega\dot s\) and
\(\alpha_t=\omega'\dot s^2+\omega\ddot s\), in radians per second and radians
per second squared. For the moving-head/workpiece example,

\[
\omega=(\theta'\sin\phi,\theta'\cos\phi,-0.6).
\]

At zero progress, \(\omega=(0,0.4,-0.6)\) and
\(\omega'=(0.24,0.2,0)\). The nonzero X component of \(\omega'\) comes from
the changing orientation of the tilt axis. With the time law above, the tested
angular velocity is \((0,0.2,-0.3)\) rad/s and angular acceleration is
\((0.06,0.13,-0.12)\) rad/s². A vector of Euler-coordinate derivatives does not
supply those components.

The linear fields are explicitly called `originVelocity` and
`originAcceleration`. They describe the moving origin. In a spatial twist,
the translational component would instead be \(t'-\omega\times t\); silently
calling the pair \((t',\omega)\) a spatial twist would change its meaning.

An attached point supplies a check of the whole construction. If its source
coordinates \(p_0\) are fixed and \(r=Rp_0\), then

\[
p=t+r,\quad
p'=t'+\omega\times r,\quad
p''=t''+\omega'\times r+\omega\times(\omega\times r).
\]

`attachedPoint` implements these equations and produces the typed point-path
sample. Tests compare it with directly differentiating the point action, for
three points (including an off-axis point and the source origin), five progress
samples, and both AD methods. An independent analytic body-frame expression
\((0.6\sin\theta,\theta',-0.6\cos\theta)\) checks the frame conversion.
Compilation probes reject attaching a point from the wrong frame and confusing
angular derivatives or rates with linear ones.

This chooses destination-frame angular vectors for one executable candidate,
not the final tangent API. Its pose value is evaluated separately from the AD
coordinate observations so that constructing it does not require exposing a
raw-matrix constructor. No performance conclusion has been drawn for this
candidate. Global orientation interpolation and inverse-kinematics branch
selection remain separate obligations.

## What the joints permit at a path sample

Geometry alone does not choose a time law. `Reference.JointLimits` is a
provisional bridge: at one path sample and a proposed progress rate, it computes
the progress accelerations consistent with symmetric joint speed and acceleration
bounds. Linear joints carry length derivatives and linear limits; rotary joints
carry angle derivatives and angular limits. We never add a millimetre to a radian
or invent a common Euclidean norm for the six coordinates.

Write \(u=\dot s\), \(a=\ddot s\). For joint \(i\), the chain rule gives

\[
\dot q_i=q'_i u,\qquad \ddot q_i=q'_i a+q''_i u^2.
\]

Its speed limit \(V_i\) first requires \(|q'_i u|\le V_i\).
Its acceleration limit \(A_i\) then requires

\[
-A_i\le q'_i a+q''_i u^2\le A_i.
\]

For nonzero \(q'_i\), subtract the curvature term and divide by \(q'_i\).
Sorting the two resulting endpoints handles both signs of the derivative:

\[
\ell_i=\min\left\{\frac{-A_i-q''_i u^2}{q'_i},
                         \frac{ A_i-q''_i u^2}{q'_i}\right\},\qquad
h_i=\max\left\{\frac{-A_i-q''_i u^2}{q'_i},
                         \frac{ A_i-q''_i u^2}{q'_i}\right\}.
\]

Both endpoints have units of inverse seconds squared. If \(q'_i=0\), division
is inappropriate: the joint either rejects this speed because
\(|q''_i u^2|>A_i\), or imposes no constraint on \(a\) at this sample. This
is a physical distinction. At an extremum of a slide's displacement, changing
the progress acceleration cannot cancel its instantaneous curvature acceleration.

Intersect the remaining intervals. The common lower endpoint is the maximum
of their lower endpoints; the common upper endpoint is the minimum of their
upper endpoints. An inverted pair demonstrates incompatibility. The result
retains the joints responsible for both boundaries, including in the conflict
diagnostic. If every joint is unconstraining, the result explicitly represents
an unbounded range rather than substituting a large number. Independent input
and joint violations accumulate; a nonfinite global rate prevents the query.

This is the kinematic instance of a broader path-restricted constraint method.
[Modern Robotics, section 9.4][time-scaling] derives acceleration bounds from
actuator force and torque limits after substituting a path into the dynamics.
Our candidate implements only the speed/acceleration inequalities above. It
does not yet implement that dynamics model or solve the minimum-time problem.

### A fixed tip can still require substantial joint motion

Use the earlier 100 mm head, keep its tip at \((200,150,50)\) mm, and prescribe
\(A=C=0\), \(B(s)=\pi s/2\). The compensating slides are

\[
X=200+100\sin(\pi s/2),\quad Y=150,\quad Z=50+100\cos(\pi s/2)
\quad\text{(millimetres)}.
\]

At \(s=0\), \(X'=50\pi\), \(X''=0\), \(Z'=0\),
\(Z''=-25\pi^2\), and \(B'=\pi/2\). Assume illustrative limits of
100 mm/s on the slides; 200 mm/s² on X/Y and 100 mm/s² on Z; and 1 rad/s,
0.5 rad/s² on each rotary joint. These are test assumptions, not a machine profile.

At \(u=0.5\ \mathrm{s}^{-1}\), B supplies both limiting endpoints:
\(a\in[-1/\pi,1/\pi]\ \mathrm{s}^{-2}\), approximately
\([-0.3183,0.3183]\ \mathrm{s}^{-2}\). The earlier time-law sample with
\(a=0.2\ \mathrm{s}^{-2}\) lies inside. At \(u=0.7\ \mathrm{s}^{-1}\),
three failures accumulate: X speed, Z curvature acceleration, and B speed.
In particular, Z exceeds its acceleration bound regardless of the chosen \(a\).

`JointLimitLaws` checks this witness using the explicit derivative kernel. It
also differentiates the value-only head with both AD methods at five path samples.
For four rates and five accelerations, it compares interval admission with
directly differentiating the composition with a quadratic time law: 200 checks
connecting geometry, differentiation, and constraint evaluation. Another 1,200
substitution checks cover signed slopes, zero slopes, and curvature in linear
and rotary units. Compiler probes reject mixing angular limits with a slide or
supplying length derivatives to a rotary joint.

These are local numerical checks. Sampling does not establish behavior between
samples; a feasible acceleration at one state does not establish a complete time
law with feasible endpoints. Travel, jerk, load, and actuator dynamics remain
outside this query. The implementation uses ordinary `Double` arithmetic, not
directed interval arithmetic: its computed interval is not a numerical enclosure
certificate. It rejects nonfinite inputs and unrepresentable intermediate results.
The mathematics describes the chosen mechanism model, with physical accuracy
still depending on its parameters and validity.

## Carrying rotary coordinates to firmware commands

`Motion.Steps` now parameterizes `Pitch`, `Grid`, `Cursor`, `Crossing`, and
`PolynomialPhase` by their coordinate dimension. An angular phase therefore
consumes an angular cursor and grid. The actuator identity is a separate nominal
parameter: two axes with the same physical units still cannot exchange cursors
by coercion. The existing printer paths explicitly use `Length`; this change
does not reinterpret extrusion or invent an XYZABC frontend.

An angular grid uses an unwrapped joint coordinate. Orientations separated by
a full turn can agree as rigid transformations while requiring different motor
motion. Choosing the turn or inverse-kinematics branch belongs before step
generation; this layer neither wraps angles nor infers the shorter rotation.

The mathematical boundary is small. For a coordinate polynomial \(q(u)\),
grid origin \(o\), and positive pitch \(h\), define

\[
r(u)=\frac{q(u)-o}{h}.
\]

The numerator and denominator have the same units. The scalar polynomial root
solver receives dimensionless step coordinates and seeks half-integer planes
\(r(u)=k+1/2\). It already handles reversals, stationary crossings, tangent
touches, and endpoint ties. Generalizing the coordinate dimension leaves this
algorithm unchanged. Crossing positions retain their physical units; clock
quantization consumes their time enclosures and preserves the typed crossing as
payload. Compression and the firmware command language operate on ticks,
directions, and pulse counts.

`test/integration/Rotary.hs` supplies an angular cubic
\(q(u)=0.2(3u^2-2u^3)\) rad over two seconds, a quarter-second dwell, and a
two-second return. With an illustrative pitch of 0.01 rad per step, it emits
20 forward pulses and 20 backward pulses and ends in its initial cell. The
test quantizes at a synthetic 1 MHz clock, compresses with zero tick tolerance,
encodes and decodes the firmware queue commands, and checks every expanded tick
and direction. Direction commands are separately encoded and decoded. A
0.25 mm linear cubic with pitch 1/80 mm has exactly the same normalized curve;
the two produce identical crossing traces. Compile probes reject mixed-unit
starts, mixed-unit phases, and coercions between angular and linear grids or
crossings.

This integrates a supplied angular polynomial with the existing backend. It
does not fit an arbitrary smooth kinematic path to polynomials, establish the
fit's error, or construct a coordinated six-joint time law. The specialized
quadratic velocity/acceleration entry point remains linear; the polynomial
entry point supports both kinds of coordinates. Rational arithmetic specifies
the reference curve and root enclosures, not a physically exact motor pitch.
The synthetic clock and arithmetic tolerance also make no hardware accuracy
claim.

## Admitting the polynomial that will actually be lowered

`Motion.JointPath` connects whole-interval bounds to the step compiler. Its
input is a nonempty sequence of coordinate polynomials with positive durations,
position bounds, speed and acceleration magnitudes, and signed entry/exit
velocities. Its opaque `Admitted` result retains those exact phases and the
supplied constraints. The lowering function consumes this result, so checking
one polynomial and silently stepping another is not an operation of this API.

The units relation is an explicit GADT witness with two constructors:
`Linear :: Units Length Speed Acceleration` and
`Rotary :: Units PlaneAngle AngularSpeed AngularAcceleration`. This is a
candidate for the small derivative vocabulary currently needed. It does not
select a general units library, and the witness's `Rotary` constructor does not
encode a mechanism or inverse-kinematics branch. It only ties a coordinate to
the units of its first two time derivatives.

For a phase of duration \(T>0\), let \(u=t/T\), with local
\(t\in[0,T]\), and write its coordinate polynomial as \(p(u)\). Then

\[
v(u)=\frac{p'(u)}{T},\qquad a(u)=\frac{p''(u)}{T^2}.
\]

Each bound becomes a nonnegativity question on the closed unit interval:
\(p-L\), \(H-p\), \(V-v\), \(V+v\), \(A-a\), and \(A+a\).
The existing scalar polynomial engine first tries the Bernstein coefficient
hull. When that hull does not establish nonnegativity, root isolation and sign
analysis decide whether a negative region exists. A rejection supplies a
rational point in that region and its typed value; it does not claim to locate
the extremum or the first time of failure. Equality with a limit is accepted.
The [polynomial admission notes](reference-notes.md#admission-of-pressure-transformed-motion)
describe the sign-partition argument and its existing verification corpus.
The unit conversions occur at the scalar polynomial boundary, with duration
in seconds and matching canonical position, velocity, and acceleration units.

Adjacent phases must agree in position and velocity. Entry and exit velocities
must equal the caller's supplied values; rest is an explicit choice rather
than a hidden rule. Position and velocity jumps have distinct diagnostics, and
independent failures accumulate. Acceleration may have a finite jump at a join:
the admitted object is a piecewise polynomial C1 path whose one-sided
accelerations satisfy the bounds. No jerk bound is implied.

The rotary firmware test now runs its cubic/dwell/return through this admission
boundary before quantization. The cubic's maximum speed is 0.15 rad/s and its
maximum acceleration magnitude is 0.3 rad/s²; both exact boundary values pass.
A 0.14 rad/s speed cap rejects the interior peak in either direction despite
zero endpoint velocities. Separate witnesses exercise:

- \(p(u)=3.2u^2(1-u)^2\) rad: zero endpoint positions and velocities,
  but an interior position of 0.2 rad exceeds a 0.19 rad cap.
- \(p(u)=0.2(10u^3-15u^4+6u^5)\) rad over two seconds: zero endpoint
  accelerations, but an interior acceleration magnitude exceeds 0.28 rad/s².
- A line meeting a dwell: position agrees while velocity jumps.
- Displaced lines with equal velocities: velocity agrees while position jumps.

Linear and rotary accepted curves both feed step generation. GHC probes reject
linear speed limits on a rotary admission and coercion of an admitted linear
path into an angular one. These are checks of supplied polynomial models and
their bounds. The API does not establish that six independently admitted
curves follow a requested tool path, that their timelines agree, or that the
physical actuators can realize them. Those require mechanism composition,
shared timing, and the relevant actuator model.

## A shared timeline and a fixed-tip compilation witness

`Motion.Polynomial.Phase coefficient` now holds a positive duration and a
nonempty sequence of coefficients in increasing powers of normalized time.
The coefficient can be a whole record of joint coordinates. A coordinate
projection selects each joint's coefficients while retaining the same duration
and coefficient order. The step compiler's `PolynomialPhase dimension` is a
type synonym for this representation with one quantity per coefficient; there
is no second time representation to reconcile.

The relevant law is linearity. For a coordinate projection \(\pi_i\),

\[
\pi_i\left(\sum_k c_k u^k\right)=\sum_k\pi_i(c_k)u^k.
\]

The `Functor` instance maps coefficients while preserving duration and order.
This is not a promise that arbitrary functions commute with polynomial
evaluation: squaring every coefficient does not square the represented curve.
The current integration
example uses ordinary field projections from a record containing three linear
and three angular coordinates. That concrete head record lives in the test;
it does not become a universal machine configuration type.

### From a geometric request to executable polynomials

The request is to hold a 100 mm tool's tip at \((200,150,50)\) mm while tilting
B from zero to 0.1 rad. A and C remain zero. For normalized path progress
\(u\in[0,1]\), the exact compensating geometry is

\[
B=0.1u,\qquad X=200+100\sin B,\qquad
Y=150,\qquad Z=50+100\cos B.
\]

Use \(\sin B\approx B-B^3/6\) and
\(\cos B\approx1-B^2/2+B^4/24\), from the
[sine and cosine series in DLMF §4.19](https://dlmf.nist.gov/4.19).
The resulting joint polynomials are

\[
X=200+10u-\frac{u^3}{60},\quad Y=150,\quad
Z=150-\frac{u^2}{2}+\frac{u^4}{2400},\quad
A=C=0,\quad B=\frac{u}{10}.
\]

The series terms decrease in magnitude on \(0\le B\le0.1\), so their
alternating remainders are bounded by the first omitted terms. With these
compensating slides and the exact rotation model, the tip residual satisfies

\[
\lVert e_{\rm approximation}\rVert_2
\le \lVert e_{\rm approximation}\rVert_1
\le100\left(\frac{0.1^5}{120}+\frac{0.1^6}{720}\right)\mathrm{mm}
=\frac{61}{7200000}\mathrm{mm}.
\]

This is about 0.00847 micrometres. It bounds only this polynomial approximation
on this angular interval. It is not the machine's positioning accuracy.

The test admits each projected curve against travel, speed and acceleration
bounds, lowers all six on the same print-clock origin, and encodes/decodes their
queue and direction commands. X emits 1,997 forward pulses, Z emits 100 backward
pulses, and B emits 1,000 forward pulses. Y/A/C emit none but retain the full
five-second duration under the rest-to-rest law below. All six finish at the
same print time, with zero entry and exit velocity.

The witness enters the host library through `Host.jointChannel`: an admitted
coordinate path, a dimension-matching step grid, an initial step index, clock
and lowering choices, and caller-owned attribution. `Host.Output` retains both
the coordinate dimension and attribution type. The printer's nominal and shaped
entry points specialize those parameters to linear distance and printer source
evidence; programmatic joint paths need no fabricated G-code span. All three
entry points share quantization, compression and instruction emission.

The firmware test decodes the emitted reset, direction and queue commands and
interprets them from a fresh zero clock epoch. It reconstructs time and direction
from that command sequence, rather than borrowing them from compression chunks.
The head witness compares every resulting pulse against independently quantized
joint crossings. A separate rotary out-and-back witness exercises direction
changes and an interior hold through the same host entry. Coarse crossing
enclosures that straddle device ticks are rejected with caller attribution.
This is offline channel compilation: coordinating publication across channels,
live transport ownership and general machine planning remain separate work.

### Rest-to-rest timing by polynomial substitution

`Motion.TimeLaw.restToRest` validates a supplied sequence of dimensionless
progress polynomials. Progress must start at zero, end at one, be continuous
with continuous physical rate at joins, and have zero endpoint rates. Each
phase's derivative must be nonnegative throughout its interval. These facts
together establish that the complete law stays in \([0,1]\); an interior hold
is permitted. The validator accumulates endpoint, join, and reversal failures.
It does not choose a fastest law or infer machine limits.

The witness uses three phases. Writing \(r\in[0,1]\) for each phase's local
normalized time, they are

| Duration | Progress polynomial |
|---|---|
| 1 s | \(r^2/8\) |
| 3 s | \(1/8+3r/4\) |
| 1 s | \(7/8+r/4-r^2/8\) |

The first phase accelerates progress from rest to 0.25/s; the second cruises
at 0.25/s; the third returns to rest. The joins agree in both progress and
physical rate, where differentiating a local polynomial requires division by
that phase's duration. The overall duration is five seconds.

`Motion.Polynomial.substitute` composes a coordinate polynomial \(q\) with a
timed dimensionless polynomial \(s\), producing \(q\circ s\). Horner
substitution uses scalar multiplication and addition of same-dimension
coordinate coefficients; it introduces no fitting error. `TimeLaw.apply`
applies the retained law to a coordinate's geometric coefficients. A source
phase's nominal duration is not carried into this operation: the input is its
coefficient sequence, and the new law supplies the execution durations.

The curved X and Z paths become degree-six and degree-eight polynomials on
the accelerating and decelerating phases. The joint admission rechecks every
composed phase and join, with zero boundary velocities. The fixture uses
3 mm/s and 3 mm/s² slide limits, and 0.1 rad/s and 0.1 rad/s² rotary limits.
A valid progress law alone would not establish those joint bounds.

The integration checks substitution against independent nested evaluation at
phase endpoints and interior points. Rejection tests include an endpoint-resting
law with an interior reversal, progress jumps with matching rates, a rate jump
caused by differing durations, incorrect progress endpoints, and nonzero endpoint
rates. A separate law stops at progress 0.5, holds there, and resumes, checking
that monotonicity is not confused with strict increase.

### Accounting for the commanded lattice and clock

The fixture selects 0.005 mm linear pitch, 0.0001 rad angular pitch, and a
synthetic 1 MHz clock. Half-step crossing semantics keep each ideal commanded
coordinate within half a pitch of its continuous coordinate. Nearest-tick
rounding shifts a crossing by at most \(\delta=0.5\) microseconds. Unique tick
quantization of the root enclosure establishes that the chosen tick is the
rounded true crossing time for the reference polynomial.

Only X/Z/B move. For the slides, use \(\sqrt2<3/2\) to combine their coordinate
errors. A B error \(\Delta B\) moves a point at radius \(L\) by
\(2L|\sin(\Delta B/2)|\le L|\Delta B|\). The admitted bounds of 3 mm/s and
0.1 rad/s give the conservative tool-position budget

\[
E\le\frac32(0.0025+3\delta)
 +100(0.00005+0.1\delta)+\frac{61}{7200000}
 \quad\text{millimetres},
\]

where \(\delta\) is expressed in seconds. The contributions are 3.75 micrometres
from the linear cells, 5 from the angular cell, 0.00725 from tick rounding,
and approximately 0.00847 from polynomial approximation: **8.766 micrometres**
in total. `test/integration/Head.hs` reconstructs commanded joint positions
from the decoded pulse traces at 258 clock samples and checks the forward
kinematics against this budget. Another 101 samples check the continuous
approximation separately. These samples test implementation; the inequalities
above supply the interval-wide model argument.

This budget concerns commanded geometry under the stated rigid mechanism,
pitch and clock assumptions. It excludes pitch calibration error, compliance,
backlash, microstep nonlinearity, and tracking dynamics. It therefore does not
establish physical 10-micrometre accuracy. Its purpose is to make the distinct
error contributions inspectable and to exercise geometry, shared timing,
whole-interval joint admission, and firmware lowering in one example. General
adaptive approximation and scheduling of arbitrary mechanism paths remain open.

## Measuring the derivative interpretation

The `head-kinematics` Cabal benchmark compares the explicit closed formula,
explicit composition, tower AD, and nested forward AD. Tests and benchmark share
a workload module in `test/support`; machine-library code does not depend on that fixture.
Run:

```text
cabal bench head-kinematics --offline --enable-optimization=2 --benchmark-options=200000
```

Each evaluation consumes all nine scalar results: position, first derivative,
and second derivative. Progress cycles through 1001 values from zero to one,
with a 100 mm tool and all three rotary coordinates varying quadratically.
Four trials alternate implementation order. Each case warms up, measures
elapsed time with the monotonic clock, and observes allocated bytes through
GHC's RTS statistics. Forced collection brackets the allocation measurement;
the final collection is outside the elapsed-time interval. The harness disables
full laziness and common-subexpression elimination to prevent benchmark-result
sharing, while the library builds with `-O2`.

This measures the present evaluators, including path derivative construction.
It is not a comparison of every AD mode, a test of a staged derivative compiler,
or a bound on controller latency. A cost difference can justify investigating
specialization; it cannot by itself choose the public semantic interface.

At checkpoint `1a705e1` on 2026-11-05, native Windows, AMD Ryzen 9 5950X,
GHC 9.14.1, `ad` 4.5.6,
the command above gave the following four trial times. Allocation is per
evaluation, rounded to the nearest byte; the small amortized harness allocation
is included. Dependencies used Cabal's existing store builds; the local package
was compiled with `-O2`.

| Evaluator | Time per evaluation, four trials (µs) | Allocated bytes/evaluation |
|---|---|---:|
| Explicit closed formula | 0.0827, 0.0763, 0.0778, 0.0785 | 312 |
| Explicit composition | 0.0897, 0.0908, 0.0925, 0.0959 | 312 |
| AD tower composition | 12.7833, 12.8492, 12.6621, 13.0827 | 69,072 |
| Nested forward AD composition | 14.3992, 14.2563, 14.3070, 14.0844 | 51,840 |

All sixteen checksums were `4.683086884809755e7`. This is a forcing and gross
consistency check; the componentwise numerical tests supply the stronger
correctness evidence. The explicit implementations include handwritten path
derivatives, while the AD versions obtain them from the value-only path.

An additional experiment marked the geometry, differentiation adapters, and
fixture path `INLINE`. Tower allocation fell by only 16 bytes per evaluation,
as did nested forward allocation; their times remained approximately 12–15 µs.
Those annotations were removed. This experiment did not substantiate the
hypothesis that exposing these functions for inlining would by itself remove
the evaluator overhead. Generated-code analysis or an explicitly specialized
derivative representation remains future work; no cause of the remaining cost
has been established here.

## The boundary to review

The experiment supports separating four concerns: a task request, a mechanism's
relation between joint configuration and tool/work pose, a continuous joint path,
and its time parameterization. Process behavior such as extrusion or spindle
synchronization must compose with those concerns. It cannot be defined as an
extra Euclidean coordinate in every machine's position.

`HeadFunction.pose` now computes a full frame-valued pose for this explicit
head. The explicit derivative kernel still accepts local angle derivatives;
neither implementation constructs a global orientation path or selects an
inverse-kinematics branch. Those representation decisions remain owed to Carter;
this example does not settle them by naming a type `Configuration`.

The closed formula and joint composition need not become competing user APIs. Composition
can retain the machine's structure while a compiler specializes it into a direct
kernel. They can also remain separate reference and executable implementations.
Which arrangement earns its complexity depends on the next examples and on
measured cost. Neither has been selected here.

[linuxcnc]: https://www.linuxcnc.org/docs/html/motion/5-axis-kinematics.html
[modern-robotics]: https://modernrobotics.northwestern.edu/nu-gm-book-resource/4-1-1-product-of-exponentials-formula-in-the-space-frame/
[sicm]: https://mitp-content-server.mit.edu/books/content/sectbyfn/books_pres_0/9579/sicm_edition_2.zip/chapter001.html
[ad]: https://github.com/ekmett/ad
[angular-velocity]: https://modernrobotics.northwestern.edu/nu-gm-book-resource/3-2-2-angular-velocities/
[time-scaling]: https://modernrobotics.northwestern.edu/nu-gm-book-resource/9-4-time-optimal-time-scaling-part-1-of-3/
