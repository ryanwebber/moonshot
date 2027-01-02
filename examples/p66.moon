// P66, the rate of descent phase of the landing, after Luminary099's
// LUNAR_LANDING_GUIDANCE_EQUATIONS.agc: GUILDENSTERN and STARTP66 (page 800), RODTASK and RODCOMP
// (pages 816-819), with SERVICER's navigation and the landing radar beside it.
//
// Both programs list SERVICER, which navigates every 2 s from the pad load's state vector, the
// PIPAs and the landing radar (examples/servicer.moon, where it is described), LRREAD, which reads
// the radar, and the DAP, the attitude hold. P64's guidance is a stub, GUILD: it holds the
// throttle at about the hover thrust and, as GUILDENSTERN does, selects P66 once the ROD switch has
// been clicked with the mode control in ATT HOLD. A select stops and starts only what the two
// programs don't share, so navigation goes on through it. P66's `ROD` starts by holding the rate
// the LM is descending at (STARTP66), then every second, as RODCOMP: moves the commanded rate
// 1 ft/s for each click since its last pass, brings SERVICER's vertical rate up to date from the
// PIPA's pulses and gravity since its pass, works out the acceleration that takes the rate to the
// command in TAUROD (1.5 s), compensates for the engine's lag from the acceleration the PIPA
// measured, and commands the thrust that gives it at the LM's mass, which it then lowers by the
// propellant that burnt. The hardware is the stdlib's: `$pipa::read` for the PIPA and the time it
// was read, `$lr` for the radar, `$lm` for the ROD switch, ATT HOLD and the RHC, `$rcs` for the
// jets and the isolation valves, and `$dps` for the engine and the throttle.
//
// descent.moon flies P63 and P64 to this same P66: the code between each `// shared: NAME` line
// and its `// end shared: NAME` (the units, navigation with SERVICER and LRREAD, ROD, the DAP and
// the trim) is in both files word for word, as the language has no way for two programs to share
// a module but the stdlib (p66_and_descent_share_their_code in crates/moonshot/tests/programs.rs
// checks it). Change it here and copy each block to descent.moon.
//
// It uses the language where the real P66 needs it. LRREAD's `heard` asks `read_beam`, a state
// with exits (docs/semantics.md 6.7), for the last reading by its kind, and handles each in an
// arm of `goto … then`, as Luminary's LRHJOB and LRVJOB are two paths; the range's arm passes
// `next` on unchanged with `..`. ROD's rodcomp `requires` the mass above DRY_MASS (6.5): each
// pass's goto checks it, and `else` aborts to P71 (`goto abort`, 6.6), which SAFE stands in for
// (p66_aborts_when_rods_mass_runs_out). The DAP's tasks share what DAPREAD found as an enum,
// `Mode`. Left out, as P66 has no use for them: `once` and `commit` (6.4), as all it drives is
// set outright each time (the throttle, the trim drive, the jets each cycle); `goto restart`, as
// no fault it finds is one a rerun clears; phases (6.3), as each job's steps are states of their
// own; `$dsky::flash` (9.4), as P66 asks the crew nothing; `alarm` and `check` (10.1), as its
// only failure of its own is the abort.
//
// Simplified against Luminary, until the language and the test world have what they need:
//   - the thrust axis is vertical, stable-member X, as the harness's world flies it at the site:
//     ROD takes PIPA X for the vertical between SERVICER's passes, and the DAP holds the attitude
//     at zero gimbal angles;
//   - no MINFORCE / MAXFORCE beyond the throttle's range, and P66 starts from a constant mass:
//     GUILD hands ROD LM_MASS as P64's;
//   - SERVICER's simplifications, listed in examples/servicer.moon; here the altitude reading is
//     always tested for reasonableness, as Luminary does past high gate, which is before P64;
//   - the GTS trim is simpler than Luminary's, which works out the gimbal from the DAP's
//     estimate of the offset torque: LRREAD drives the gimbal from how the DAP's jets fire
//     (the GTS trim, below). Trimmed, the thrust passes through the centre of gravity, tilted
//     from the attitude the DAP holds when the centre of gravity is off the thrust axis, so the
//     LM drifts sideways: 3.8 m/s by touchdown with it 3.6 cm off (docs/nassp.md 3);
//   - the landing analog displays are left out. P66's horizontal nulling is the crew's, on the
//     RHC's rate command, as Luminary's P66 leaves it to them (the harness's world flies it in
//     p66_trims_an_off_axis_cog). At touchdown the crew stops the engine, as on the LM after the
//     contact light: the test disarms it (channel 30).
//
// This file is the flight program: `moonshot build --rope p66.bin examples/p66.moon` builds the
// rope NASSP flies, with no test code in it. Its test is p66.test.moon, the test side, which the
// test build adds to this same code (docs/testing.md): the harness's world, the pad load, the
// crew's inputs and the check.
//
// In its test (docs/nassp.md 10c), the flight build flies from low gate to touchdown against the
// harness's world: from 152 m (500 ft), pad-loaded, descending at 1.5 m/s, with NASSP's thrust
// drain and RADARUPT, the DAP holding the attitude, SERVICER on the PIPAs and the radar, and the
// crew's clicks taking P66 down at 1 m/s to touchdown at about 59 s, 1.0 m/s down and 0.6 m/s
// sideways. tests/programs/restart/p66_touchdown.moon flies the touchdown across restarts. The
// selects (P64's start, the handover to P66 and SAFE's) run with interrupts off for at most 441
// mct (5.2 ms) in that flight, and DAPREAD's 100 ms cycle runs at most 351 mct (4.1 ms) late,
// 89 of it across a select (p66_selects_hold_the_dap_at_most_one_stretch in
// crates/moonshot/tests/programs.rs): within the load check's longest stretch, 1428 mct in the
// test build, and DAPREAD's response below. The downlist loses no word pair in flight
// (p66_downlist_loses_no_pair_in_flight), though the load check's bound on DOWNRUPT's latency,
// below, says one may be lost. `moonshot report examples/p66.moon`, the flight build:
//
//     Erasable: 559 of 582 words, 2908 before overlay (−68%): 150 in workspaces, 186 for the scheduler, 221 for vars and their working copies, 0 for tests, 2 for SPSIN
//     Switched erasable, for jobs' workspaces: E3 215 of 255, E4 171 of 256 words
//       MAIN: 11 words: 1 in workspaces (states 1 of 1), 10 for the scheduler, 0 for working copies
//       DSKY: 40 words: 30 in workspaces (states 5 of 10, subs 30 of 61), 10 for the scheduler, 0 for working copies
//       SERVICER: 299 words: 194 in workspaces in E4 (states 50 of 65, subs 188 of 1098), 62 for the scheduler, 43 for working copies
//       LRREAD: 322 words: 233 in workspaces in E3 (states 112 of 196, subs 213 of 594), 62 for the scheduler, 27 for working copies
//       GUILD: 56 words: 46 in workspaces (states 18 of 29, subs 32 of 94), 10 for the scheduler, 0 for working copies
//       ROD: 92 words: 83 in workspaces (states 50 of 128, subs 40 of 174), 9 for the scheduler, 0 for working copies
//       SAFING: 15 words: 6 in workspaces (subs 6 of 7), 9 for the scheduler, 0 for working copies
//       tasks (DAPREAD, DAPFIRE): 69 words: 59 in workspaces (runs 49 of 98, subs 28 of 112), 10 for the scheduler, 0 for working copies
//       program P64 (SERVICER, LRREAD, GUILD): 435 words in workspaces, 2058 before overlay (−79%), 47 of them shared with other programs' jobs
//       program P66 (SERVICER, LRREAD, ROD): 469 words in workspaces, 2182 before overlay (−79%), 44 of them shared with other programs' jobs
//       program SAFE (SAFING): 6 words in workspaces, 7 before overlay (−14%), 6 of them shared with other programs' jobs
//     Fixed: 9853 of 27696 words of code, in 12 banks (05 1007, 06 889, 07 999, 10 952, 11 861, 12 944, 13 949, 14 957, 15 612, 16 622, 17 442, 20 619); 120 in bank 03 for the tables (9 left), 60 in bank 02 (7 left)
//       bank 05: 1007 of 1023: the fresh start 188, MAIN 64 (3 states), DSKY 473 (5 states, 8 subs), the jobs' shared subs 253 (5 subs), constants 16, CADRs 13
//       bank 06: 889 of 1023: the jobs' shared subs 248 (6 subs), SERVICER 606 (6 states), constants 11, CADRs 6, far pairs 18
//       bank 07: 999 of 1023: SERVICER 980 (6 subs), constants 11, far pairs 8
//       bank 10: 952 of 1023: SERVICER 938 (6 subs), constants 6, far pairs 8
//       bank 11: 861 of 1023: SERVICER 845 (5 subs), constants 12, far pairs 4
//       bank 12: 944 of 1023: SERVICER 531 (2 subs), LRREAD 378 (5 states), constants 15, CADRs 6, far pairs 14
//       bank 13: 949 of 1023: LRREAD 922 (2 states, 9 subs), constants 9, CADRs 2, far pairs 16
//       bank 14: 957 of 1023: LRREAD 928 (8 subs), constants 21, far pairs 8
//       bank 15: 612 of 1023: LRREAD 121 (2 subs), GUILD 292 (5 states, 2 subs), ROD 140 (1 state), constants 36, CADRs 7, far pairs 16
//       bank 16: 622 of 1023: ROD 575 (3 states, 1 sub), SAFING 10 (1 state), constants 16, CADRs 3, far pairs 18
//       bank 17: 442 of 1023: the tasks 438 (1 state, 4 subs), constants 1, CADRs 3
//       bank 20: 619 of 1023: the tasks 597 (1 state, 8 subs), constants 20, CADRs 2
//       far transfers: 60 calls, 5 gotos
//     Load (worst case, of the CPU):
//       P00: 26.7% of its load_limit 100%
//         MAIN        job    1780 mct a start                                                                                                                     0.0%
//         DSKY        job    1313 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, V37 each 3000 cs, a select each 3000 cs, 4935 a round each 96 cs     10.1%
//         interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                                                                  16.6%
//         at interrupt level: 16.6%, busy period 2156 mct
//       P64: 81.4% of its load_limit 100%
//         MAIN        job    1780 mct a start                                                                                                                     0.0%
//         DSKY        job    1313 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, V37 each 3000 cs, a select each 3000 cs, 4935 a round each 96 cs     10.1%
//         SERVICER    job    18937 mct a start, 21502 mct a wake, every 200 cs                                                                                   13.8%
//         LRREAD      job    4538 mct a start, 10489 mct a wake, every 100 cs                                                                                    13.4%
//         GUILD       job    3020 mct a start, 2993 mct a wake, every 200 cs                                                                                      2.6%
//         DAPREAD     task   1135 mct every 10 cs                                                                                                                13.4%
//         DAPFIRE     task   998 mct every 10 cs                                                                                                                 11.7%
//         interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                                                                  16.6%
//         at interrupt level: 42.2%, busy period 6122 mct
//       P66: 84.6% of its load_limit 100%
//         MAIN        job    1780 mct a start                                                                                                                     0.0%
//         DSKY        job    1313 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, V37 each 3000 cs, a select each 3000 cs, 4935 a round each 96 cs     10.1%
//         SERVICER    job    18937 mct a start, 21502 mct a wake, every 200 cs                                                                                   13.8%
//         LRREAD      job    4538 mct a start, 10489 mct a wake, every 100 cs                                                                                    13.4%
//         ROD         job    4538 mct a start, 3953 mct a wake, every 100 cs                                                                                      5.9%
//         DAPREAD     task   1135 mct every 10 cs                                                                                                                13.4%
//         DAPFIRE     task   998 mct every 10 cs                                                                                                                 11.7%
//         interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                                                                  16.6%
//         at interrupt level: 42.3%, busy period 6122 mct
//       SAFE: 26.7% of its load_limit 100%
//         MAIN        job    1780 mct a start                                                                                                                     0.0%
//         DSKY        job    1313 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, V37 each 3000 cs, a select each 3000 cs, 4935 a round each 96 cs     10.1%
//         SAFING      job    428 mct a start                                                                                                                      0.0%
//         interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                                                                  16.6%
//         at interrupt level: 16.6%, busy period 2156 mct
//       responses: blocking 1363 mct
//         DAPREAD   run         2963 mct  within every 10 cs
//         DAPFIRE   run         2826 mct  within every 10 cs
//         MAIN      start     459788 mct
//         SERVICER  start     125454 mct
//         SERVICER  wake      130969 mct  within period 200 cs
//         LRREAD    start     458390 mct
//         LRREAD    wake      466747 mct
//         GUILD     start      64430 mct
//         GUILD     wake       64403 mct  within period 200 cs
//         ROD       start      55428 mct
//         ROD       wake       54589 mct  within period 100 cs
//         SAFING    start      14302 mct
//       rupt lock: longest stretch 1235 mct of 2464, longest interrupt 1282 mct of 11861
//       night watchman: longest run 33869 mct of 54527 (SERVICER)
//       latency: T5RUPT 1382 mct, T3RUPT 2672 mct of 10240, T4RUPT 3613 mct of 10240, DOWNRUPT 4109 mct (over its 1706: word pairs lost)

// shared: units
type Rate     = sp<B9, m/s>;                  // HDOTDISP, VDGVERT
type Vel      = dp<B9, m/s>;                  // the vertical rate ROD works with
type Altitude = dp<B14, m>;
type Accel    = sp<B4, m/s2>;
type Thrust   = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Mass     = sp<B15, kg>;
type Cmd      = Rate in -10.0m/s .. 3.0m/s;   // the commanded rate's limits
type Step     = sp<B2, s>;                    // the time between two passes

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a click
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;      // 1 / TAUROD, 1.5 s
const LAG_TAU:  sp<B0>      = 0.25;           // LAG/TAU: the engine's lag over the response time
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;    // the DPS's exhaust velocity
const DRY_MASS: Mass        = 6_750.0kg;      // the descent stage's tanks dry, the ascent stage's full
const ALM_NO_FUEL: int      = 0o1410;         // ours: ROD's mass says the descent propellant is gone
// end shared: units

const LM_MASS:  Mass        = 7_500.0kg;      // P64 is a stub, so P66 starts with this mass

// shared: navigation
// ── Navigation: SERVICER ────────────────────────────────────────────────────

type Position = vec<dp<B21, m>>;           // ±2097 km, to 1/128 m (see advance)
type Velocity = vec<dp<B13, m/s>>;         // ±8192 m/s
type Gravity  = vec<dp<B2, m/s2>>;          // two of them summed stay under 4 m/s2
type DeltaV   = dp<B8, m/s>;                // one axis's velocity change over a pass

// The state vector the ground loads, in the reference frame (Luminary's RN, VN and the time).
type StateVector = { position: Position, velocity: Velocity, at: time };

pad var REFSMMAT: mat<dp<B1>>;              // the reference frame to stable-member axes
pad var sv: StateVector;
pad var PBIAS: vec<sp<B-5, m/s2>>;          // PBIASX-Z: each PIPA's bias
pad var PIPASCF: vec<sp<B-9>>;              // PIPASCFX-Z: each PIPA's scale-factor error

const KPIP: dp<B-6, m/s> = ~0.01m/s;        // a PIPA pulse
const MU: dp<B43, m3/s2> = ~4_902_777_900_000.0m3/s2;   // the Moon's GM
const MOON_R: dp<B24, m> = 1_737_400.0m;    // the surface, from the centre

// Navigation's state, in stable-member axes about the Moon's centre: position, velocity, the
// gravity at the position, and the PIPA counts and time it's valid at.
type Nav = { r: Position, v: Velocity, g: Gravity, pipas: vec<int>, at: time, past: sp<B0, cs> };

// Through sp<B14, cs> first: a dp<B28, cs> times 0.01 s/cs would keep dp<B22, s>, whose last bit
// is 1/64 s, and lose up to that every pass.
sub elapsed(from: time, to: time) -> Step {
    return saturate(saturate(wrap(to - from) as sp<B14, cs>) as Step);
}

// Navigation's interval, from the two readings' times and `past`s, the fraction of a cs each
// was read past its tick. Not `elapsed`: its cs-to-s factor is an sp 2.3e-5 over, a relative
// error in every integral, and a Step drops what's below its last bit, 0.24 ms, toward zero, so
// that both add up: 10 m or more over descent.moon's 770 s at 1700 m/s. So the whole cs count as
// a plain number, times a dp 0.01 s, plus the difference of the `past`s; the Step it's cut to
// leaves navigation valid a little short of the reading, at `past` the less, and the next
// interval makes up the difference.
type Interval = { dt: Step, past: sp<B0, cs> };
const CS: dp<B-6, s> = ~0.01s;

sub interval(from: time, from_past: sp<B0, cs>, to: time, to_past: sp<B0, cs>) -> Interval {
    let n: sp<B14> = saturate((wrap(to - from) / 1cs) as sp<B14>);
    let frac: dp<B-5, s> = ((to_past - from_past) as sp<B1, cs>) as dp<B-5, s>;
    let span: dp<B2, s> = saturate((CS * n + frac) as dp<B2, s>);
    let dt: Step = saturate(span as Step);
    return Interval { dt: dt, past: saturate(to_past - ((span - dt) as sp<B0, cs>)) };
}

// The vertical at a position, and its distance from the Moon's centre.
type Vertical = { up: vec<dp<B1>>, d: dp<B24, m> };

// Gravity at `at`: GM / d^2 towards the Moon's centre.
sub gravity(at: Vertical) -> Gravity {
    let d2: dp<B42, m2> = saturate(at.d * at.d);
    let g: dp<B2, m/s2> = MU / d2;
    return -((at.up * g) as Gravity);
}

// The pulses a PIPA counted from `before` to `now`. A counter at +16383 overflows to +0
// (yaAGC's CounterPINC, as the AGC), and −16383 to −0, losing 2^14 from the difference; Luminary
// zeroes the PIPAs at each read, the stdlib reads without zeroing, so the 2^14 goes back here.
// Fewer than 8192 pulses a pass is 80 m/s in 2 s.
sub counted(now: int, before: int) -> int {
    let d = wrap(now - before);
    if d > 8191 {
        return d - 16383 - 1;
    } else if d < -8191 {
        return d + 16383 + 1;
    }
    return d;
}

// 1/PIPA: an axis's pulses, less their scale-factor error and the bias over the time.
sub compensate(pulses: int, scale: sp<B-9>, bias: sp<B-5, m/s2>, dt: Step) -> DeltaV {
    let dv = KPIP * pulses;
    return (dv + dv * scale - bias * dt) as DeltaV;
}

// Navigation's state: SERVICER's alone to write.
var nav: Nav = Nav {
    r: [0.0m, 0.0m, 0.0m], v: [0.0m/s, 0.0m/s, 0.0m/s], g: [0.0m/s2, 0.0m/s2, 0.0m/s2],
    pipas: [0, 0, 0], at: 0cs, past: 0.0cs,
};

// The velocity and its time the pass before: `pass` keeps it, for VELUPDAT to interpolate. In the
// state, not `sensed`: a var a sub stores to keeps a working copy, 8 words more of erasable.
type Was = { v: Velocity, at: time };
var was: Was = Was { v: [0.0m/s, 0.0m/s, 0.0m/s], at: 0cs };

// The vertical at `nav`'s position, which `settle` finds for the gravity, and the altitude update
// and `publish` read rather than find again. An altitude update moves the position along `up`,
// so `up` still holds after it, and it moves `d` by as much.
var vert: Vertical = Vertical { up: [0.0, 0.0, 0.0], d: 0.0m };

// Working memory: SERVICER's job must fit a switched erasable bank (256 words), and a sub's
// words stack on those of every body that calls it, so the navigation is split into siblings
// that each write `nav` and return, not one chain of big subs passing records up.

// Average-G, first half: `nav` over `dt`, with the velocity change `dv` the PIPAs sensed, to the
// counts `pipas` at `at`, `past` the fraction of a cs past its tick, with the gravity at the old
// position only. `settle` adds the new one. Position is B21, not Luminary's B24: each `as
// Position` drops the increment's bits below the last toward zero, and in a steady descent
// that fraction is nearly the same every pass, so at B24 (1/16 m) it added up to 24 m over
// descent.moon's 770 s, by code layout. At 1/128 m it adds up to 3.
sub advance(dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs>) {
    // A dp over a number is DV's sp quotient, so halve the time instead.
    let n = nav;
    let half: Step = dt / 2;
    let vg = n.v + n.g * half;
    nav = Nav {
        r: (n.r + (vg + dv * 0.5) * dt) as Position,
        v: (vg + dv) as Velocity,
        g: n.g, pipas: pipas, at: at, past: past,
    };
}

// Average-G, second half: the gravity at the new position, and `half` a pass of it.
sub settle(half: Step) {
    let n = nav;
    let up = unit(n.r);
    let at = Vertical { up: up, d: saturate(dot(up, n.r) as dp<B24, m>) };
    vert = at;
    let g = gravity(at: at);
    nav = Nav { r: n.r, v: (n.v + g * half) as Velocity, g: g, pipas: n.pipas, at: n.at, past: n.past };
}

sub integrate(dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs>) {
    advance(dv: dv, dt: dt, pipas: pipas, at: at, past: past);
    settle(half: dt / 2);
}

// READACCS: the PIPAs' velocity change since `nav`, compensated, and the time it took.
type Sensed = { dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs> };

sub sensed() -> Sensed {
    let n = nav;
    let p = $pipa::read();
    let i = interval(from: n.at, from_past: n.past, to: p.at, to_past: p.past);
    let dt = i.dt;
    let dv: Velocity = [
        compensate(pulses: counted(now: p.x, before: n.pipas[0]), scale: PIPASCF[0], bias: PBIAS[0], dt: dt),
        compensate(pulses: counted(now: p.y, before: n.pipas[1]), scale: PIPASCF[1], bias: PBIAS[1], dt: dt),
        compensate(pulses: counted(now: p.z, before: n.pipas[2]), scale: PIPASCF[2], bias: PBIAS[2], dt: dt),
    ];
    return Sensed { dv: dv, dt: dt, pipas: [p.x, p.y, p.z], at: p.at, past: i.past };
}

// CALCRVG: integrate `nav` up to the PIPAs.
sub navigate() {
    let s = sensed();
    integrate(dv: s.dv, dt: s.dt, pipas: s.pipas, at: s.at, past: s.past);
}

// Coasting: gravity alone, from `nav` to `to`.
sub coast(to: time) {
    let n = nav;
    let i = interval(from: n.at, from_past: n.past, to: to, to_past: 0.0cs);
    integrate(dv: [0.0m/s, 0.0m/s, 0.0m/s], dt: i.dt, pipas: n.pipas, at: to, past: i.past);
}

// The pad load's state vector, in stable-member axes, with the PIPAs' counts now, and the
// gravity there.
sub pad_loaded() {
    let m = REFSMMAT;
    let s = sv;
    let p = $pipa::read();
    nav = Nav {
        r: (m * s.position) as Position, v: (m * s.velocity) as Velocity, g: [0.0m/s2, 0.0m/s2, 0.0m/s2],
        pipas: [p.x, p.y, p.z], at: s.at, past: 0.0cs,
    };
    settle(half: 0.0s);
}

// ── Landing radar incorporation ─────────────────────────────────────────────

// The weights and the reasonableness tests: Apollo 11's pad load (NASSP's Apollo 11 PDI
// scenario: DELQFIX, LRVMAX, LRVF, LRWVZ-LRWVFF in E5 1520-1536, LRHMAX and LRWH in E7 1420-1421).
const DELQFIX: sp<B8, m> = ~60.96m;         // 200 ft
const H_MAX:   dp<B24, m> = 15_240.0m;      // LRHMAX, 50 000 ft: no altitude update above it
const W_H:     sp<B0> = ~0.35;               // LRWH
const V_MAX:   sp<B10, m/s> = ~609.6m/s;    // LRVMAX, 2000 ft/s: no velocity update above it
const V_F:     sp<B10, m/s> = ~60.96m/s;    // LRVF, 200 ft/s: below it, the weight is W_VF
const W_V:     sp<B0> = ~0.3;               // LRWVX-Z
const W_VF:    sp<B0> = ~0.2;               // LRWVFX-Z
const V_TOL:   sp<B2, m/s> = ~2.286m/s;     // 7.5 ft/s
const LR_BELOW: sp<B2, m> = 3.0m;           // the radar, down the LM's −X from its reference

type Beam = vec<dp<B1>>;                    // a unit vector along a beam

// The LR's beams in navigation-base axes, as NASSP's LEM_LR and harness::world turn them with
// the antenna (LRALPHA −6° about X, the antenna tilted 24° at position 1 and 0° at 2; the range
// beam 20.38° from the antenna's −X towards its −Z): Luminary's HBEAMNB and VXBEAMNB-VZBEAMNB.
sub range_beam(antenna: $lr::Antenna) -> Beam {
    if antenna == $lr::Antenna::One {
        return [~-0.714717, ~-0.073109, ~-0.695582];
    }
    return [~-0.937404, ~-0.036401, ~-0.346337];
}

sub velocity_beam(antenna: $lr::Antenna, beam: $lr::Beam) -> Beam {
    if beam == $lr::Beam::VelY {
        return [0.0, ~0.994522, ~-0.104528];
    }
    if antenna == $lr::Antenna::One {
        if beam == $lr::Beam::VelX {
            return [~0.913545, ~0.042516, ~0.404508];
        }
        return [~-0.406737, ~0.095492, ~0.908541];
    }
    if beam == $lr::Beam::VelX {
        return [1.0, 0.0, 0.0];
    }
    return [0.0, ~0.104528, ~0.994522];
}

// The reasonableness tests: an altitude reading `dh` off the estimate `h` is believed within
// DELQFIX + h/8, and a velocity reading `dv` off the estimate within 7.5 ft/s + |v|/8.
sub altitude_reasonable(dh: dp<B24, m>, h: dp<B24, m>) -> bool {
    return abs(dh) < (DELQFIX + h * 0.125) as dp<B24, m>;
}

sub velocity_reasonable(dv: dp<B15, m/s>, speed: dp<B13, m/s>) -> bool {
    return abs(dv) < (V_TOL + speed * 0.125) as dp<B15, m/s>;
}

// The last readings the LR job heard, with their clocks and CDUs: LRREAD's alone to write.
var range_in: Option<Ground> = None;
var velocity_in: Option<Along> = None;

// The clocks of the last readings SERVICER took in, so it takes each once: SERVICER's to write.
// A reading comes in up to a second after the radar made it, maybe past the pass it fell in, so
// a new one is any newer than the last, not one between two passes.
var range_heard: time = 0cs;
var velocity_heard: time = 0cs;

// A reading turned to stable-member axes by the CDUs it was made at. A range reading is where
// the beam meets the ground from the LM's reference, less the radar's offset down the LM's −X,
// and SERVICER needs only its component along the vertical: the altitude it measures. A velocity
// reading is its beam's direction and the speed along it, with the LM's speed as the estimate
// had it when LRREAD heard the reading, which sets the update's weight.
type Slant = { rise: dp<B17, m>, at: time };
type Along = { beam: vec<dp<B2>>, speed: dp<B14, m/s>, lm: dp<B13, m/s>, at: time };

// A range reading in stable-member axes: from the LM's reference to where the beam meets the
// ground. LRREAD turns each as it hears it, at the CDUs the radar made it at, so that SERVICER's
// pass needs only its component along the vertical.
type Ground = { to: vec<dp<B17, m>>, at: time };

sub ground(m: $lr::Range) -> Ground {
    let smnb = $att::smnb(cdus: m.cdus);
    let beam = transpose(smnb) * range_beam(antenna: m.antenna);
    return Ground { to: saturate((beam * (m.ft as dp<B17, m>) - smnb[0] * LR_BELOW) as vec<dp<B17, m>>), at: m.at };
}

// NASSP's LR truncates each count (its `(int16_t)` casts), so a reading is on average half a
// count off the beam's speed: half of VXSCAL-VZSCAL puts it back. Left in, over a descent's
// 200 s of updates the bias walked navigation 60 m off across and downrange.
sub half_count(beam: $lr::Beam) -> dp<B15, ft/s> {
    if beam == $lr::Beam::VelX {
        return ~-0.321983ft/s;
    }
    if beam == $lr::Beam::VelY {
        return ~0.605988ft/s;
    }
    return ~0.433404ft/s;
}

sub along(m: $lr::Velocity) -> Along {
    let beam = transpose($att::smnb(cdus: m.cdus)) * velocity_beam(antenna: m.antenna, beam: m.beam);
    let speed = (m.fps + half_count(beam: m.beam)) as dp<B14, m/s>;
    return Along { beam: beam, speed: speed, lm: abs(nav.v), at: m.at };
}

// The range reading SERVICER hasn't taken in yet, if there's one, along the vertical `vert`.
sub new_range() -> Option<Slant> {
    var out: Option<Slant> = None;
    match range_in {
        Some(m) => {
            if m.at > range_heard {
                range_heard = m.at;
                out = Some(Slant { rise: saturate(-dot(m.to, vert.up) as dp<B17, m>), at: m.at });
            }
        }
        None => {}
    }
    return out;
}

sub new_velocity() -> Option<Along> {
    var out: Option<Along> = None;
    match velocity_in {
        Some(m) => {
            if m.at > velocity_heard {
                velocity_heard = m.at;
                out = Some(m);
            }
        }
        None => {}
    }
    return out;
}

// POSUPDAT: the altitude reading `m`, against the estimate's altitude at the reading's time (the
// position `here` and velocity `v` at `at`), says how far to move the position up: W_H (1 − h /
// H_MAX) of the difference.
sub altitude_update(m: Slant, v: Velocity, at: time, here: Vertical) -> dp<B24, m> {
    let up = here.up;
    let h = here.d - MOON_R;
    if h >= H_MAX {
        return 0.0m;
    }
    // The estimate at the reading, back along the vertical rate.
    let estimate = h + dot(up, v) * elapsed(from: at, to: m.at);
    let dh = saturate((m.rise - estimate) as dp<B24, m>);
    if not altitude_reasonable(dh: dh, h: h) {
        return 0.0m;
    }
    let w: sp<B0> = saturate((W_H - W_H * saturate((h / H_MAX) as sp<B1>)) as sp<B0>);
    return saturate((dh * w) as dp<B24, m>);
}

// VELUPDAT: the velocity reading `m` along its beam, against the estimate's along it at the
// reading's time (`v` at `at`, and `was`, the pass before's, in a line), moves `v` along the
// beam by the weight: W_VF below V_F, W_V (1 − |v| / V_MAX) up to V_MAX, none above it, |v| the
// LM's speed when LRREAD heard the reading.
sub velocity_update(m: Along, v: Velocity, at: time) -> Velocity {
    let before = was;
    let now = dot(m.beam, v);
    let earlier = dot(m.beam, before.v);
    // The reading is at most 3 s old, a pass 2 s long.
    let back: sp<B2> = saturate(elapsed(from: at, to: m.at) / elapsed(from: before.at, to: at));
    let estimate = now + (now - earlier) * back;
    let dv = saturate((m.speed - estimate) as dp<B15, m/s>);
    let speed = m.lm;   // LRREAD's: the speed when it heard the reading, up to a pass old
    if not velocity_reasonable(dv: dv, speed: speed) or speed >= V_MAX {
        return v;
    }
    var w: sp<B0> = W_VF;
    if speed >= V_F {
        w = saturate((W_V - W_V * saturate((speed / V_MAX) as sp<B1>)) as sp<B0>);
    }
    return (v + m.beam * (dv * w)) as Velocity;
}

// `nav` with the LR's new readings in. `pass` turns each to stable-member axes, in a sub beside
// these, not under them, so the attitude matrix's words and the update's overlay.
sub correct_altitude(reading: Option<Slant>) {
    match reading {
        Some(m) => {
            let n = nav;
            let here = vert;
            let up = altitude_update(m: m, v: n.v, at: n.at, here: here);
            nav = Nav { r: (n.r + here.up * up) as Position, v: n.v, g: n.g, pipas: n.pipas, at: n.at, past: n.past };
            vert = Vertical { up: here.up, d: saturate(here.d + up) };
        }
        None => {}
    }
}

sub correct_velocity(reading: Option<Along>) {
    match reading {
        Some(m) => {
            let n = nav;
            nav = Nav { r: n.r, v: velocity_update(m: m, v: n.v, at: n.at), g: n.g, pipas: n.pipas, at: n.at, past: n.past };
        }
        None => {}
    }
}

// What the rest of the rope reads of navigation, each pass: the vertical rate and the altitude,
// and the PIPA X count and the time they're valid at, which ROD goes on from. SERVICER's alone to
// write.
type Fix = { hdot: Vel, h: Altitude, pulses: int, at: time };
var fix: Fix = Fix { hdot: 0.0m/s, h: 0.0m, pulses: 0, at: 0cs };

// Noun 60's horizontal rate, LRREAD's to write: it works it out from the navigation each second.
var vh: Rate = 0.0m/s;

sub publish() {
    let n = nav;
    let up = vert.up;
    let vz = dot(up, n.v);
    fix = Fix {
        hdot: saturate(vz as Vel),
        h: saturate((vert.d - MOON_R) as Altitude),
        pulses: n.pipas[0],
        at: n.at,
    };
}

// Above the DSKY job (24): below it, the DSKY's keys and rounds in a 2 s window hold
// SERVICER's wake past its period (E1008). A key waits behind the passes instead.
job SERVICER (priority: 26, period: 200cs) {
    // The pad load, coasted to the first PIPA reading.
    state start () {
        pad_loaded();
        let now = $clock::now();
        coast(to: now);
        publish();
        goto next(due: now + 200cs);
    }
}

// One sleep for the start and every pass: the load check counts a wake for each sleep a start
// can reach.
state next (due: time) {
    goto wait_until(time: due) then goto pass(due: due);
}

// READACCS, then POSUPDAT and VELUPDAT with the readings that are new. Luminary recomputes the
// gravity after moving the position (MUNGRAV); this keeps the one at the integrated position,
// less than 0.0002 m/s2 off for the ~100 m a first update moves it.
state pass (due: time) {
    let n = nav;
    was = Was { v: n.v, at: n.at };
    navigate();
    goto correct(due: due);
}

// The corrections and the publish, past a switch point: a pass runs longer than the Night Watchman
// allows without one, so it yields here, as Luminary's SERVICER does between its jobs.
state correct (due: time) {
    correct_altitude(reading: new_range());
    correct_velocity(reading: new_velocity());
    publish();
    goto next(due: due + 200cs);
}

// LRHJOB and LRVJOB: each second, the reading asked for the second before, and a request for
// the next: the range, then a velocity beam, X, Y and Z in turn, so a range and one velocity each
// 2 s pass, as Luminary reads them. A reading lands about 9 cs after its request; one wake a
// second, doing both, keeps the job's load low (the load check counts a wake each least gap).
job LRREAD (priority: 19) {
    state start () {
        $lr::request(beam: $lr::Beam::Range);
        goto heard(asked: $lr::Beam::Range, next: $lr::Beam::VelX);
    }
}

// Each second: noun 60's horizontal rate and the GTS trim (below), a second's sleep, and the
// reading `asked` for, which read_beam hands back by its kind. The range's arm asks for the
// velocity beam `next` and the velocity's for the range, so a range and one velocity each 2 s.
// One sleep for the start and every second, as the load check counts a wake for each sleep a
// start can reach. Each arm turns its reading to stable-member axes in a run of its own: in
// read_beam's run, ground() or along() would make it too long for SERVICER's wake (E1008).
state heard (asked: $lr::Beam, next: $lr::Beam) {
    let n = nav;
    let up = vert.up;
    vh = saturate(abs(n.v - up * dot(up, n.v)) as Rate);
    trim();
    goto wait(for: 100cs) then {
        elapsed => {
            goto read_beam(asked: asked) then {
                range(m) => {
                    $lr::request(beam: next);
                    match m {
                        Some(m) => { range_in = Some(ground(m: m)); }
                        None => { range_in = None; }
                    }
                    goto heard(asked: next, ..);
                },
                velocity(m) => {
                    $lr::request(beam: $lr::Beam::Range);
                    match m {
                        Some(m) => { velocity_in = Some(along(m: m)); }
                        None => { velocity_in = None; }
                    }
                    goto heard(asked: $lr::Beam::Range, next: following(beam: asked));
                },
            }
        },
    }
}

// The reading of the beam `asked`, the last request's, by its kind.
state read_beam (asked: $lr::Beam) exits {
    range(m: Option<$lr::Range>),
    velocity(m: Option<$lr::Velocity>),
} {
    if asked == $lr::Beam::Range {
        exit range(m: $lr::range());
    }
    exit velocity(m: $lr::velocity());
}

// The velocity beams in turn: X, Y, Z.
sub following(beam: $lr::Beam) -> $lr::Beam {
    if beam == $lr::Beam::VelX {
        return $lr::Beam::VelY;
    }
    if beam == $lr::Beam::VelY {
        return $lr::Beam::VelZ;
    }
    return $lr::Beam::VelX;
}

// end shared: navigation

// ── P64, stubbed: the switch to P66 ─────────────────────────────────────────

var p64_clicks: int = 0;      // GUILD's: the switch's total when P64 began
var handover_mass: Mass = 0.0kg;   // GUILD's: the mass P66 starts with

// P63 left the engine on and the throttle at 12 000 N, about the hover thrust. Above SERVICER:
// below it, a pass and the DSKY's keys hold GUILD's wake past its period (E1008).
job GUILD (priority: 27, period: 200cs) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 12_000.0N);
        p64_clicks = $lm::rod_clicks();
        handover_mass = LM_MASS;
        commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
        let now = $clock::now();
        goto guild(due: now);
    }
}

// Every 2 s: the valves for the DAP, then as GUILDENSTERN does, enter P66 in ATT HOLD once the
// switch has been clicked.
state guild (due: time) {
    gp = $att::gimbal_to_body(cdus: $imu::cdus());
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
    if $lm::att_hold() and $lm::rod_clicks() != p64_clicks {
        goto $program::select(next: P66);
    }
    goto wait_until(time: due + 200cs) then goto guild(due: due + 200cs);
}

// shared: rod
// ── P66 ─────────────────────────────────────────────────────────────────────

var vdg: Rate = 0.0m/s;      // ROD's: VDGVERT, the commanded rate, for the downlink

// SERVICER's vertical rate, `f`, brought up to the PIPA reading `p` with PIPA X's pulses since and
// gravity.
sub vertical(f: Fix, p: $pipa::Reading) -> Vel {
    let dv = KPIP * counted(now: p.x, before: f.pulses);
    return saturate(f.hdot + dv - LUNAR_G * elapsed(from: f.at, to: p.at));
}

// Above the DSKY job (24): below it, a key's work and DOWNRUPT's 5% hold ROD's wake past its
// 100 cs period (E1008).
job ROD (priority: 27, period: 100cs) {
    // STARTP66: hold the rate it's descending at. The click that entered P66 counts, since
    // RODCOMP adds RODCOUNT, which P64 didn't zero. The first pass runs now, on the PIPA since
    // SERVICER's last fix: a sleep first would be a wake more a start. P64 hands over its mass,
    // and one already dry aborts as a pass does.
    state start () {
        let p = $pipa::read();
        let hdot = vertical(f: fix, p: p);
        commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
        goto rodcomp(
            vdgvert: saturate((hdot as Rate) as Cmd), clicks_seen: p64_clicks, mass: handover_mass,
            pulses: fix.pulses, at: fix.at, due: p.at,
        ) else {
            goto abort(alarm: ALM_NO_FUEL);
        }
    }
}

// RODCOMP, every second. `pulses` and `at` are the PIPA X count and time of the last pass's
// reading.
state rodcomp (
    vdgvert: Cmd,
    clicks_seen: int,
    mass: Mass,
    pulses: int,
    at: time,
    due: time,
) requires {
    mass > DRY_MASS,
} {
    // The crew's clicks since the last pass move the commanded rate.
    let clicks = $lm::rod_clicks();
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let p = $pipa::read();
    let hdot = vertical(f: fix, p: p);
    let dt = elapsed(from: at, to: p.at);

    // The acceleration that brings the rate to the command in TAUROD, along the thrust axis.
    let afc = saturate(((cmd - hdot) * INV_TAU) as Accel) + LUNAR_G;
    // Lag compensation, from the acceleration the PIPA measured.
    let measured = saturate((KPIP * counted(now: p.x, before: pulses) / dt) as Accel);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    // Mass times acceleration, into the throttling range (Luminary clamps the acceleration to
    // MINFORCE / MASS .. MAXFORCE / MASS, the same thing).
    let f: Thrust = saturate(mass * lagged);
    $dps::set_thrust(value: f);
    // The propellant the last second burnt.
    let m = saturate(mass - (f / VE * dt) as Mass);

    vdg = cmd;
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
    gp = $att::gimbal_to_body(cdus: $imu::cdus());

    // Out of propellant, by the mass, P66 can't go on: the crew would abort on the ascent engine,
    // P71, and the rope does it for them.
    goto wait_until(time: due + 100cs) then {
        reached => {
            goto rodcomp(
                vdgvert: cmd, clicks_seen: clicks, mass: m, pulses: p.x, at: p.at, due: due + 100cs,
            ) else {
                goto abort(alarm: ALM_NO_FUEL);
            }
        },
    }
}

// The abort program, which a failed check in P64 or P66 selects: it holds the throttle at about
// the hover thrust, the least harm with no guidance, and ends. The alarm shows on the DSKY, and
// with every job ended the rope goes to P00.
job SAFING (priority: 30) {
    state start () {
        $dps::set_thrust(value: 12_000.0N);
        done;
    }
}
// end shared: rod

// ── The DAP ─────────────────────────────────────────────────────────────────

// What the DAP (below) works from, which guidance writes: here P64 and P66 both hold the thrust
// axis vertical, stable-member X, as the simplifications above need. GUILD reads the valves and
// works out the gimbal-to-body elements every 2 s and ROD each second, as Luminary's RCSMON reads
// the valves every 480 ms and T4RUPT works out GPMATRIX, since the attitude changes slowly next
// to a DAP cycle: decoding them in the DAP every cycle, or in a task of its own, would take ROD's
// wake past its second.
var commanded: Cdus = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };   // GUILD's in P64, ROD's in P66
var jets5: int = 0o377;       // GUILD's in P64, ROD's in P66
var jets6: int = 0o377;
var gp: Gp = Gp { m11: 0.0, m21: ~0.99994, m31: 0.0, m22: 0.0, m32: ~0.99994 };   // GUILD's in P64, ROD's in P66

// shared: dap
// The digital autopilot's attitude hold, every 100 ms in two T5 tasks that every flying program
// lists (tests/programs/dap_hold.moon tests it in one, and says how it works): DAPREAD reads the
// CDUs and works out the rates and the attitude error, and DAPFIRE, which the T5 round runs 5 cs
// later, picks the jets and fires them. Neither runs longer than DOWNRUPT's 20 ms period, as the
// two in one task did, so the downlist loses no word pair in flight. Guidance commands the
// attitude, `commanded`, and keeps the gimbal-to-body elements `gp` and the jets the crew's
// isolation valves leave (channel 32), `jets5` and `jets6`, up to date. With the RHC out of
// detent the crew commands a rate instead, a fixed one about each axis the stick is pushed
// along, as Luminary's ATT HOLD does with the stick's switches (its proportional rate reads the
// RHC's counters, which we don't), and once it is let go the DAP holds the attitude it was at.
// It fires only the jets the isolation valves leave: a U or V pair with a jet closed fires the
// other alone.

type Angle = $imu::Angle;
type Cdus  = $imu::Cdus;
type Jets  = $rcs::Jets;
type Turn  = sp<B-4, rev/s>;
type Gain  = sp<B7, s2/rev>;
type Fire  = $rcs::Torque;

const PER_CYCLE: sp<B4, Hz> = 10.0Hz;
// How far ahead `decide` looks along the rate: 0.3 s, where one task that read and fired at once
// got by with 0.2, as DAPFIRE fires 5 cs after DAPREAD read the attitude (0.25 lands marginally).
const LEAD:      sp<B0, s> = ~0.3s;
const HALF:      sp<B0> = 0.5;
// P: 4 jets, a kick of 1.06 deg/s a firing; U and V: 2 jets, 0.46 deg/s. MAX_RATE is 2 deg/s,
// and OVER and UNDER are it plus and less half a kick. BRAKE is 1/(2 · the kick's deg/s²).
const P_BAND:    Angle = ~1.0deg;
const P_OVER:    Turn  = ~2.53deg/s;
const P_UNDER:   Turn  = ~1.47deg/s;
const P_BRAKE:   Gain  = ~33.6s2/rev;
const UV_BAND:   Angle = ~0.5deg;
const UV_OVER:   Turn  = ~2.23deg/s;
const UV_UNDER:  Turn  = ~1.77deg/s;
const UV_BRAKE:  Gain  = ~78.3s2/rev;
// The RHC commands 2 deg/s about P, and about U and V 1 deg/s for each of pitch and roll (halved,
// as U and V are), held to within half a kick.
const P_RHC:     Turn  = ~2.0deg/s;
const P_SLACK:   Turn  = ~0.53deg/s;
const UV_RHC:    Turn  = ~1.0deg/s;
const UV_SLACK:  Turn  = ~0.23deg/s;

var last_x: Angle = 0.0rev;   // DAPREAD's: this cycle's CDUs and time
var last_y: Angle = 0.0rev;
var last_z: Angle = 0.0rev;
var last_at: time = 0cs;
// What DAPREAD found this cycle, for DAPFIRE: the crew steering, the RHC out of detent; the
// attitude error to hold; or no rates, as the cycle didn't come 9 to 11 cs after the last (the
// first, or after a restart), so DAPFIRE fires nothing.
enum Mode { Steering, Holding, Unsteady }
var mode: Mode = Mode::Unsteady;   // DAPREAD's
var ep: Angle = 0.0rev;       // DAPREAD's: the attitude error in body axes, P, U and V
var eu: Angle = 0.0rev;
var ev: Angle = 0.0rev;
var fired_p: Fire = Fire::None;   // DAPFIRE's: which way each axis fired last cycle
var fired_u: Fire = Fire::None;
var fired_v: Fire = Fire::None;
var shots_u: int = 0;          // DAPFIRE's: the U and V firings, + less −, wrapping, for the GTS trim
var shots_v: int = 0;
var hold_x: Angle = 0.0rev;   // DAPREAD's: the CDUs where the crew last let the RHC go
var hold_y: Angle = 0.0rev;
var hold_z: Angle = 0.0rev;
var manual: bool = false;     // DAPREAD's: whether the crew has steered, so the DAP holds there
var rate_p: Turn = 0.0rev/s;  // DAPREAD's: the body rates, for DAPFIRE and the downlist
var rate_q: Turn = 0.0rev/s;
var rate_r: Turn = 0.0rev/s;

// The gimbal-to-body elements the DAP turns CDUs with, Luminary's GPMATRIX.
type Gp = $att::Gp;

sub decide(e: Angle, w: Turn, over: Turn, under: Turn, brake: Gain, band: Angle) -> Fire {
    if w > over {
        return Fire::Minus;
    }
    if w < -over {
        return Fire::Plus;
    }
    let braked = saturate(e - saturate((w * abs(w) * brake) as Angle));
    let ahead = saturate(braked - saturate((w * LEAD) as Angle));
    if ahead > band and w <= under {
        return Fire::Plus;
    }
    if ahead < -band and w >= -under {
        return Fire::Minus;
    }
    return Fire::None;
}

// The RHC's rate command: fire to bring the rate `w` to `n` times `rate`, once it is more than
// `slack` off.
sub chase(w: Turn, n: int in -2 .. 2, rate: Turn, slack: Turn) -> Fire {
    var want: Turn = 0.0rev/s;
    if n > 0 {
        want = rate;
    }
    if n < 0 {
        want = -rate;
    }
    if n > 1 or n < -1 {
        want = saturate(want + want);
    }
    let off = saturate(w - want);
    if off > slack {
        return Fire::Minus;
    }
    if off < -slack {
        return Fire::Plus;
    }
    return Fire::None;
}

task DAPREAD (every: 10cs, timer: Timer::T5) {
    sub run() {
        let c = $imu::task_cdus();
        let at = $clock::now();
        let gap = wrap(at - last_at);
        let moved = Cdus { x: wrap(c.x - last_x), y: wrap(c.y - last_y), z: wrap(c.z - last_z) };
        last_x = c.x;
        last_y = c.y;
        last_z = c.z;
        last_at = at;
        let now_steady = gap >= 9cs and gap <= 11cs;
        if not now_steady {
            mode = Mode::Unsteady;
            return;
        }
        let m = gp;
        let d = $att::to_body(m: m, d: moved);
        rate_p = saturate((d.p * PER_CYCLE) as Turn);
        rate_q = saturate((d.q * PER_CYCLE) as Turn);
        rate_r = saturate((d.r * PER_CYCLE) as Turn);
        if $lm::rhc_out() {
            mode = Mode::Steering;
            hold_x = c.x;
            hold_y = c.y;
            hold_z = c.z;
            manual = true;
            return;
        }
        mode = Mode::Holding;
        var want = commanded;
        if manual {
            want = Cdus { x: hold_x, y: hold_y, z: hold_z };
        }
        let e = $att::to_body(m: m, d: Cdus { x: wrap(want.x - c.x), y: wrap(want.y - c.y), z: wrap(want.z - c.z) });
        let eq: Angle = (e.q * HALF) as Angle;   // U and V: body Y and Z turned 45°, halved
        let er: Angle = (e.r * HALF) as Angle;
        ep = e.p;
        eu = er + eq;
        ev = er - eq;
    }
}

task DAPFIRE (every: 10cs, timer: Timer::T5) {
    sub run() {
        if mode == Mode::Unsteady {
            fired_p = Fire::None;
            fired_u = Fire::None;
            fired_v = Fire::None;
            $rcs::off();
            return;
        }
        let wp = rate_p;
        let hq: Turn = (rate_q * HALF) as Turn;
        let hr: Turn = (rate_r * HALF) as Turn;
        let wu: Turn = hr + hq;
        let wv: Turn = hr - hq;
        var p = Fire::None;
        var u = Fire::None;
        var v = Fire::None;
        if mode == Mode::Steering {
            let s = $lm::rhc();
            if fired_p == Fire::None {
                p = chase(w: wp, n: s.yaw, rate: P_RHC, slack: P_SLACK);
            }
            if fired_u == Fire::None {
                u = chase(w: wu, n: clamp(s.pitch + s.roll, lo: -2, hi: 2), rate: UV_RHC, slack: UV_SLACK);
            }
            if fired_v == Fire::None {
                v = chase(w: wv, n: clamp(s.roll - s.pitch, lo: -2, hi: 2), rate: UV_RHC, slack: UV_SLACK);
            }
        } else {
            if fired_p == Fire::None {
                p = decide(e: ep, w: wp, over: P_OVER, under: P_UNDER, brake: P_BRAKE, band: P_BAND);
            }
            if fired_u == Fire::None {
                u = decide(e: eu, w: wu, over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
            }
            if fired_v == Fire::None {
                v = decide(e: ev, w: wv, over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
            }
        }
        var du: int in -1 .. 1 = 0;
        if u == Fire::Plus {
            du = 1;
        } else if u == Fire::Minus {
            du = -1;
        }
        var dv: int in -1 .. 1 = 0;
        if v == Fire::Plus {
            dv = 1;
        } else if v == Fire::Minus {
            dv = -1;
        }
        fired_p = p;
        fired_u = u;
        fired_v = v;
        shots_u = wrap(shots_u + du);
        shots_v = wrap(shots_v + dv);
        $rcs::fire_axes(jets: Jets { ch5: jets5, ch6: jets6 }, p: p, u: u, v: v);
    }
}

// end shared: dap

// shared: trim
// ── The GTS trim ────────────────────────────────────────────────────────────

// The trim gimbal (GTS, docs/nassp.md 1b). With the CoG off the thrust axis the DPS torques the
// LM and the DAP's U and V jets fire against it, more to one side than the other. The DAP counts
// them (shots_u, shots_v: + less −), and each second LRREAD's `trimmed` adds the last second's to
// each axis's net, body pitch from U less V and roll from U plus V (wu = r + q, wv = r − q): net
// + firings mean a − torque the jets hold against, which a + drive trims out. Past GTS_NET a
// drive turns the gimbal for the second to the next pass, 0.2 deg, about 70 Nm, and clears that
// axis's net; the pass after a drive only stops it, and drops what the jets fired while the
// gimbal moved. The limit cycle alone, with the CoG on the axis, nets less than GTS_NET.
//
// In LRREAD and not the DAP or a job of its own, for the load: each DAP mct costs SERVICER's
// wake one for each DAP run in its response bound, so examples/trim.moon's law in the DAP is
// far over it (E1008), and a job of its own costs SERVICER its switch and blocking. A restart
// stops the drive (GOJAM clears channel 12) until the next pass.
const GTS_NET: int = 6;
var seen_u: int = 0;      // LRREAD's: shots_u and shots_v at the last pass
var seen_v: int = 0;
var net_p: int = 0;       // LRREAD's: the pitch and roll firings since each axis's last drive
var net_r: int = 0;
var drove: bool = false;  // LRREAD's: the last pass drove the gimbal

sub drive(n: int) -> $dps::Drive {
    if n > GTS_NET {
        return $dps::Drive::Plus;
    }
    if n < -GTS_NET {
        return $dps::Drive::Minus;
    }
    return $dps::Drive::Hold;
}

// Each second, in LRREAD: the last second's U and V firings into each axis's net, and a drive
// of the axes past GTS_NET, or, the pass after a drive, the stop.
sub trim() {
    let u = wrap(shots_u - seen_u);
    let v = wrap(shots_v - seen_v);
    seen_u = shots_u;
    seen_v = shots_v;
    if drove {
        drove = false;
        $dps::trim(pitch: $dps::Drive::Hold, roll: $dps::Drive::Hold);
        return;
    }
    net_p = wrap(net_p + u - v);
    net_r = wrap(net_r + u + v);
    let pitch = drive(n: net_p);
    let roll = drive(n: net_r);
    if pitch != $dps::Drive::Hold {
        net_p = 0;
        drove = true;
    }
    if roll != $dps::Drive::Hold {
        net_r = 0;
        drove = true;
    }
    $dps::trim(pitch: pitch, roll: roll);
}

// end shared: trim

program P64 (number: 64, abort: SAFE) { SERVICER, LRREAD, GUILD, DAPREAD, DAPFIRE }
program P66 (number: 66, abort: SAFE) { SERVICER, LRREAD, ROD, DAPREAD, DAPFIRE }
program SAFE (number: 71) { SAFING }

// What the DAP puts on the LM descent list (semantics 9.5), a word each: the attitude it holds
// and the body rates it measured. OMEGAP and OMEGAQ share a slot but not a var, so the
// compiler sends them through a stub of its own.
downlist {
    CDUXD: commanded.x,
    CDUYD: commanded.y,
    CDUZD: commanded.z,
    OMEGAP: rate_p,
    OMEGAQ: rate_q,
    OMEGAR: rate_r,
}

// ── The DSKY ────────────────────────────────────────────────────────────────

const TENTHS_FT_S: sp<B6, s/m> = ~32.8084s/m;   // m/s to tenths of a ft/s: XXXX.X
const FT_PER_M:    sp<B2>      = ~3.28084;      // XXXXX ft

// V06 N60 and V16 N60, as Luminary's noun 60: R1 the horizontal rate, R2 the altitude rate, both
// in tenths of a ft/s, R3 the altitude in feet. N63 is Luminary's too, less R1, the landing
// radar's altitude less navigation's, which is blank: SERVICER doesn't keep it.
sub noun(number: $dsky::NounNumber) -> bool {
    let n = fix;
    if number == 60 {
        // From LRREAD, once a second: up to 1 s behind the last pass.
        $dsky::set(register: 1, value: Some((vh * TENTHS_FT_S) as $dsky::Digits));
    } else if number == 63 {
        $dsky::set(register: 1, value: None);
    } else {
        return $dsky::standard(number: number);
    }
    $dsky::set(register: 2, value: Some((saturate(n.hdot as Rate) * TENTHS_FT_S) as $dsky::Digits));
    $dsky::set(register: 3, value: Some(((n.h / 1m) as sp<B14> * FT_PER_M) as $dsky::Digits));
    return true;
}

// Noun 60 and 63 are navigation's, so the crew loads nothing.
sub load(number: $dsky::NounNumber) -> bool {
    return false;
}

// No extended verbs.
sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

// V37 64 or 66 selects that program; any other lights OPR ERR. Pinball runs a V37 at most once
// each 30 s after any select: one keyed sooner waits, its verb and noun held on the DSKY.
state change_program (number: $dsky::ProgramNumber) {
    if number == 64 { goto $program::select(next: P64); }
    if number == 66 { goto $program::select(next: P66); }
    $dsky::oper_err();
    done;
}

state main () {
    goto $program::select(next: P64);
}
