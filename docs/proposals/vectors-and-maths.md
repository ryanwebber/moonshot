# Proposal: vectors and guidance maths, on Luminary's interpreter and beside it

Status: **draft, revision 2, questions decided (29 Dec 2026)**, design step 5d of the toolchain effort.
Phases 5 (timing) and 6 (the interpreter) build on it. It refines semantics 3.1, 3.4 and 5.2, and
proposes different scales for `cross` and `m * v` in 3.1 (section 11). None of that is edited
until Ryan approves the proposal. Section 13 records the decisions on its questions.

Revision 2 folds in the end-to-end review (t:5d-review-vectors-maths-proposal, of 6d5fbb7). The
main changes: a job switch must carry the interpreter's state, which today's runtime doesn't
(section 8); the interpreter rounds in places and keeps a third word in MPAC, so the bits are its
own (12.1); an interpretive job costs 53 more words of erasable than a compiled one, and the
interpreter takes banks 00 and 01 as well as fixed-fixed (5.1); and the SERVICER sample is rescaled as Luminary scaled it (3.3).

**Headline: the types choose the maths, and a job's header chooses its code.**
- A value's precision decides how it is computed. `sp` and `vec<sp>` work is basic code
  everywhere. `dp` products, `vec<dp>`, `mat` and the maths functions go through Luminary's
  interpreter by default.
- A job whose header says `maths: Maths::Basic` gets basic code for every operation that has a
  basic form. That is faster and larger. An operation with no basic form is then an error, so
  that job needs no interpreter area and a 6-word slot, and saves the 53 extra words of erasable
  an interpretive job costs.
- Interrupt code is always basic.
- The compiler never switches lowering on its own. The build report shows every interpretive
  region's cost both ways, in words and in MCT, and the developer chooses.

Ryan, 29 Dec: memory is going to be the hard limit. The interpreter is how Luminary fitted, so
it stays the default.

Sources: Luminary099 in Virtual AGC 0cfe36b (kb: virtual-agc-is-the-primary-resource). File names
below are Luminary099's; `SRV` is SERVICER.agc, `LLGE` LUNAR_LANDING_GUIDANCE_EQUATIONS.agc, and
`INTERP` INTERPRETER.agc. Figures marked *inferred* come from counting instructions, not from a
statement in the source. Phase 6 measures them on yaAGC.

## Contents

1. What the landing actually computes
2. The decisions, in short
3. The surface: types, operations and their scales
4. Literals, constants and conversions
5. Interpretive or basic code
6. Basic forms, and which contexts may use them
7. The push-down list and where temporaries live
8. Restarts
9. Tasks, abort programs and the stretch after a commit
10. Facilities and policies: intrinsics, runtime and stdlib
11. Changes to semantics and the other documents
12. Testing, the model and the cost table
13. Questions and decisions
14. What changes in the repo
15. The samples, and how they were checked

## 1. What the landing actually computes

P63 to P66 and SERVICER use a small set of operations, each at scales the programmers chose by hand:

| Work | Operations | Where | Code |
|---|---|---|---|
| Average-G update of r and v | `VXSC`, `VAD`, `PUSH`, `PDDL`, `DDV`, `STCALL` | SRV:1052-1086 (MUNRVG), SRV:987-1012 (CALCRVG) | interpretive |
| Gravity | `UNIT`, `DOT`, `DSQ`, `BDDV`, `DMP`, `VXSC`, `NORM` | SRV:1087-1097 (MUNGRAV), SRV:948-985 (CALCGRAV) | interpretive |
| Altitude and altitude rate | `ABVAL`, `DSU`, `UNIT`, `DOT`, `SL1` | SRV:1072-1085 | interpretive |
| Frame changes | `MXV`/`VXM` with REFSMMAT, CG and XNBPIP, then `VSL1`/`VSR4`/`VSL6` | SRV:465-477, SRV:836-843, LLGE:459-471, LLGE:610-611 | interpretive |
| Landing-radar updates | `VXM`, `DOT`, `DMP`, `VXSC`, `ABS`; weights by `MP`/`DV` | SRV:1121-1383 | mixed |
| Guidance frame CG | `UNIT`, `VXV`, `NORMUNIT`, `VSL1` | LLGE:670-691 | interpretive |
| Guidance (quadratic) | `VXSC`, `VSU`, `V/SC`, `VSR2`, `VAD` | LLGE:590-609 | interpretive |
| Thrust command and limit | `VXM`, `BVSU`, `ABVAL`, `DSQ`, `DDV`, `SQRT` | LLGE:610-637 | interpretive |
| TTF cubic | coefficients interpretive; Newton root solver ROOTPSRS basic | LLGE:499-532, LLGE:1282-1380 | mixed |
| Look angle | arcsine in basic code: `SPARCSIN` | LLGE:483-490 | basic |
| CDU sines and cosines | QUICTRIG: `SPSIN`/`SPCOS`, "10 TIMES AS FAST AS CD*TR*GS" | POWERED_FLIGHT_SUBROUTINES.agc:126-160 | basic |
| Throttle, analog displays | `MP`, `DV`, `DAS`, `DCA` | THROTTLE_CONTROL_ROUTINES.agc:43-222, LANDING_ANALOG_DISPLAYS.agc:40-93 | basic |

What this shows:
- **Scales are B(a+b) for products, and the programmer shifts.** Luminary pre-scales an operand
  so a product needs no shift: `VAD VSR2 V # RESCALE TO UNITS OF 2(9)`, then `MXV CG # NO SHIFT
  SINCE ANGTERM IS DOUBLE SIZED` (LLGE:456-460). Otherwise it shifts after: `MXV VSL1 CG`
  (LLGE:471). Rotation matrices and unit vectors are held at half scale (B1): `MXV REFSMMAT` is
  always followed by `VSL1` (SRV:473-477). The type system can do this bookkeeping, and the
  developer still decides where the shifts go, with `as`.
- **The interpreter carries the vector and double-precision work. Basic code carries what is
  single precision, what must be fast, and what reads hardware.** SERVICER is about a quarter
  interpretive by line, landing guidance about 30% (*inferred*). The throttle and the displays
  are entirely basic.
- **The push-down list stays shallow.** The deepest examples are CALCRVG→CALCGRAV and MUNRVG at
  18 words (SRV:993-997, SRV:948, SRV:1055-1059), VELUPDAT at about 14, QUADGUID at 12 and P66's
  RODCOMP at 8. That is against 34 usable words. Programmers also keep values at fixed VAC-area
  addresses: QUADGUID's 26D-30D (LLGE:556-585), RODCOMP's 14D-30D, and CALCGRAV's 31D-37D.
- **No task or interrupt runs the interpreter.** LANDISP, a task, does its dot product in basic
  code with `MP`, on single-precision half-unit vectors that SERVICER prepared
  (LANDING_ANALOG_DISPLAYS.agc:59-81).
- **Restarts recompute; nothing interpretive is checkpointed.** SERVICER computes into
  temporaries (RN1, VN1 …) and commits them under `INHINT` in COPYCYC (SRV:503-515). A restart
  before the copy redoes the whole step from the unchanged state.

## 2. The decisions, in short

1. **The surface**: `vec<T>`, `mat<T>`, operators and a handful of intrinsics. Each result has
   the scale the interpreter gives it, which is B(a+b) for every product, `dot`, `cross` and
   `m * v` alike. The developer narrows with `as` (section 3).
2. **The default lowering comes from the types.** The interpreter does `vec<dp>`, `mat`, D×D,
   D/D and the dp maths functions. Everything else is basic (section 5).
3. **A job's header can choose basic code**, with `maths: Maths::Basic`. Interrupt code is always
   basic, and an operation with no basic form there is an error. There is no automatic choice
   (section 5).
4. **The interpreter's bits are the meaning**, rounding and the third word of MPAC included,
   modelled exactly in `agc::interp`. The basic forms call the same subroutines and the same
   rounding, so each operation gives the same bits in both lowerings. Where a value crosses a
   `let`, it is stored as its type, so a split can change the last bits of a later `sqrt`
   (12.1, question 3).
5. **The compiler measures the push-down list.** An expression deeper than the job's area is an
   error that says where to split. A `let` an interpretive region uses lives in the job's
   interpreter area when there's room, and costs no erasable (section 7).
6. **Restarts need nothing new; job switches do.** The interpreter area is dead at every save, so
   a GOJAM mid-expression resumes the job at its state's entry and recomputes. But a job switched
   out mid-region must take FIXLOC, OVFIND and its place in the interpretive code with it, which
   the runtime's job switch doesn't do yet (section 8).
7. **The compiler knows the interpreter as it knows the instruction set**: encoding, scales,
   costs and VAC layout. It does not know the maths built on it: gravity, conics and guidance
   are program code, and the helpers are stdlib (section 10).

## 3. The surface: types, operations and their scales

### 3.1 Types

| Type | Words | Notes |
|---|---|---|
| `vec<sp<Bk, u>>` | 3 | basic everywhere (today) |
| `vec<dp<Bk, u>>` | 6 | the interpreter's vector layout: x, y, z, each two words |
| `mat<dp<Bk, u>>` | 18 | three row vectors, row by row, as REFSMMAT, CG and XNBPIP are laid out (ERASABLE_ASSIGNMENTS.agc:969, 1418, 1076-1078) |

One scale and one unit cover every component. A matrix is its rows: `m[i]` is a `vec`, and
`m[i][j]` an element. Both can be assigned, which is how CGCALC builds CG a row at a time
(LLGE:670-691). `mat<sp>` doesn't exist, because Luminary has no use for it, and nor does an
interpreter op. A rotation matrix is dimensionless at B1, and its elements are in [-1, 1].

### 3.2 Operations

Here a and b are the operands' scales. "Checked" means a failed check (semantics 3.2) unless range
analysis proves it can't happen. For interpretive code the check is the interpreter's overflow
indicator: `BOV` straight after the operation, which costs 1 to 2 words.

| Expression | Result | Interpreter op | Checked |
|---|---|---|---|
| `a + b`, `a - b` on `vec<dp>`, `mat` rows | the larger scale; the other operand shifted | `VAD`, `VSU`, `BVSU` | overflow (OVFIND, INTERP:770-830) |
| `-v` | same | `VCOMP` | no |
| `v * s`, `s * v` (s a `dp` or `sp`) | `vec<dp<B(a+b)>>`, units multiply; each component rounded (`VROUND`, INTERP:1203-1240) | `VXSC` | no: a product at B(a+b) can't overflow |
| `v / s` | `vec<dp>`, scale from context, as scalar quotients (semantics 3.1); B(a−b) without. When s is a constant power of two, 2ⁿ, it is a shift: `vec<dp<Ba>>`, each component rounded (INTERP:1471) | `VSRn`, or `V/SC` for any other s | the division guard; none for a power of two |
| D `*` D | `dp<B(a+b)>`; MPAC+2 keeps a third word (12.1) | `DMP` | no |
| D `/` D | `dp`, scale from context | `DDV`, `BDDV` | the division guard; DVOVF saturates and sets OVFIND (INTERP:1824-1829) |
| `dot(a, b)` | `dp<B(a+b)>`, units multiply; a third word in MPAC+2 | `DOT`; `VSQ` for `dot(v, v)` | overflow: of the x+y partial sum or of the total. A carry out of x+y goes to OVFIND and is dropped from the sum (INTERP:983-987, 2486-2491) |
| `cross(a, b)` | `vec<dp<B(a+b)>>` | `VXV` | overflow: each component is a difference of two products (INTERP:1267-1317) |
| `m * v` | `vec<dp<B(a+b)>>` | `MXV` | overflow: three `DOT`s (INTERP:1150-1189) |
| `transpose(m) * v` | the same | `VXM`, with no data moved | the same |
| `transpose(m)` alone | `mat`, same scale | an 18-word move | no |
| `abs(v)` (length) | `dp<Bk>`, same unit | `ABVAL` | overflow: the length is up to √3 times the largest component |
| `unit(v)` | `vec<dp<B1>>`, dimensionless | `UNIT` | two ways: \|v\|² overflows (INTERP:2214), or v is zero or too small (2227). (0.75, 0.75, 0) at B0 fails the first |
| `sqrt(x)` | `dp<Bk>` from `dp<B2k>`. An odd scale is shifted by one first. Units take their square root, and must have one. | `SQRT`, which reads MPAC+2 (INTERP:2365-2370) | x < 0: the compiler's own test before `SQRT` (below) |
| `sin(x)`, `cos(x)` on `dp` | `dp<B1>`, dimensionless. x must be in `rev`. | `SIN`, `COS` | no |
| `asin(x)`, `acos(x)` on `dp` | `dp<B0, rev>`. x is dimensionless. | `ASIN`, `ACOS` | \|x\| > 1: the compiler's own test (below) |
| `sin`, `cos` on `sp` | `sp<B0>` | basic `SPSIN`/`SPCOS` (section 6) | no |
| `asin`, `acos` on `sp` | `sp<B-1, rev>`, ±5 bits only for \|x\| ≤ 0.94 (below) | basic `SPARCSIN` (section 6) | none: an `sp<B0>` can't exceed 1 |
| `x as T`, `v as vec<…>` | `T` | `SL`, `SR`, `VSL`, `VSR`, or a load in the other precision | a narrowing shift that can overflow |

What the developer says, and where:
- **Products need no annotation.** Their result is B(a+b), which never overflows. It keeps the
  top 28 bits of that scale, so its lsb is 2^(a+b-28): B7 times B28 is B35, whose lsb is 128 m.
  A product assigned to a wider place widens implicitly, as `sp` products do today. Narrowing
  needs `as`, which is a visible shift and a visible check, and can't restore bits the product
  never had. So **the developer scales the operands so the product lands where it is wanted**,
  as Luminary did by dividing Δt by `SHIFT11` before multiplying (SRV:1059-1061; section 3.3).
  Question 16 asks for a warning when a product's lsb is coarser than its target's.
- **Quotients take their scale from context**, as today. That is how Luminary chose them
  (`PDDL DDV PGUIDE SHIFT11`, SRV:1059).
- **`unit` is always B1**, so its components fit even when they are ±1. The type says what the
  value is, a true unit vector; B1 is only how it is held.
- **Trigonometry is in revolutions.** A `rev` value at any scale goes to `sin` and is wrapped to
  the op's scale, B0 for `SIN` and B-1 for `SPSIN`. A revolution is a power of two, so dropping
  whole revolutions is exact, but each wrap needs care:
  - to B0: shift left, dropping the bits above B0. In interpretive code the shift (`TSSL`)
    leaves OVFIND set (INTERP:1561), so the wrap is followed by a `BOV` that skips to the next
    op and clears it; otherwise a later check would fire on an overflow that never happened.
  - to B-1, for `SPSIN`: wrap to B0 first, then fold [½, 1) rev to [−½, 0) by subtracting
    sign·1 rev before doubling. Doubling alone loses half a revolution: 0.75 rev would become
    0.25 rev, and `sin` would give +1 instead of −1.

  `rad` and `deg` aren't binary-periodic, so they are a unit error, with help to convert the
  literal or the constant to `rev`.
- **The domain checks are the compiler's.** Luminary's own handling bypasses `on_error`. `SQRT`
  returns 0 for small negatives and aborts with 1302 only below about −1.2×10⁻⁴, and that abort
  skips `on_error` and the abort program (INTERP:2378, 2542-2544; runtime.md:252-253). `ASIN`
  and `ACOS` clamp silently up to about 1+2⁻¹², then `ALARM` 1301 and return (INTERP:2806-2816).
  None of it reaches `BOV`. So the compiler tests the argument itself before `SQRT`, `ASIN` and
  `ACOS` (a `BMN`, or a `DSU` and `BPL`), and the runtime's copy of the interpreter is patched so
  `SQRTABRT` and `ACOSABRT` can't be reached. A failed test is a failed check, and
  `saturate(e)` opts in to Luminary's clamp instead (question 15).
- **`sp` arcsine is ±5 bits only for |x| ≤ 0.94** (FINDCDUW_-_GUIDAP_INTERFACE.agc:637-640). Its
  error is 0.69° at 0.97, 2.6° at 0.99 and 7.76° at 0.9999, and `SPARCSIN` of −1 clamps silently.
  The trusted list states both bounds, and the compiler warns (a new W code) when range analysis
  can't keep the argument within ±0.94. The developer then uses `dp`; the compiler doesn't switch.
- **`on_error` policies other than Fail need a substitute per component.** `VAD` and `VSU` wrap
  each component and set one OVFIND for all three (INTERP:784-850), so Continue, Saturate and Wrap
  (semantics 10.2) aren't defined for a vector check yet. Question 14 proposes a rule.

Range analysis gives each component an interval. It learns three things that make most checks
go away:
- `x * x` and `dot(v, v)` of the same place are ≥ 0, so a `sqrt` of either has no check. The
  compiler lowers them to `DSQ` and `VSQ` (INTERP:2348, 2421), which read the place once: two
  reads of a place a task writes could see different values.
- `unit(v)`'s components are in [-1, 1];
- `sin` and `cos` results are in [-1, 1].

Its facts must follow the ops' real checks: for `dot` and `VSQ` the x+y partial sum as well as the
total, and for `unit` |v|² as well as v ≠ 0.

It has no norms. So `cross(unit(a), unit(b)) as vec<dp<B1>>` keeps its check, because each
component's interval is [-2, 2] even though the true length is at most 1. That is the same
over-approximation Luminary's programmers handled with `VSL1` after `VXV` (LLGE:688-691,
FINDCDUW_-_GUIDAP_INTERFACE.agc:233-256). Question 9 asks whether to go further.

### 3.3 A sample

This is SERVICER's average-G step in the stable-member frame (MUNRVG and MUNGRAV,
SRV:1052-1097), with Luminary's scales:

```moonshot
type Pos  = vec<dp<B24, m>>;        // R1S: SCALED AT 2(24) M (SRV:1065)
type Vel  = vec<dp<B7, m/cs>>;      // V1S, GDT/2: 2(7) M/CS (SRV:1071, 1096)
type Dt   = dp<B28, cs>;            // PGUIDE, a PIPTIME difference
type Step = dp<B17, cs>;            // PGUIDE / SHIFT11 (SRV:1059-1061)
type Alt  = dp<B24, m>;             // HCALC (SRV:826)
type Rate = dp<B7, m/cs>;           // HDOTDISP (SRV:1077)

const HALF_MU: dp<B28, m3/cs2> = 245_140_000.0m3/cs2;   // mu/2, exact
const LAND_RADIUS: Alt = 1_738_090.0m;

// Half of gravity times the step: -mu dt / (2 |r|^2) along r (MUNGRAV).
sub half_g_dt(r: Pos, dt: Step) -> Vel {
    let k: dp<B7, m/cs> = HALF_MU * dt / dot(r, r);     // B45 m3/cs over B48 m2, scale from k's type
    return -(unit(r) * k) as Vel;                       // B1 times B7 is B8; as Vel shifts left 1
}

job SERVICER (priority: 20) {
    state start () {
        goto cycle(r: [1_738_090.0m, 0.0m, 15_000.0m], v: [0.0m/cs, -16.0m/cs, -0.25m/cs],
            gdt2: [0.0m/cs, 0.0m/cs, 0.0m/cs]);
    }

    state cycle (r: Pos, v: Vel, gdt2: Vel) {
        let dv: Vel = [0.0m/cs, 0.0078125m/cs, 0.0m/cs]; // from the PIPAs, in the real thing
        let dt: Dt = 200cs;
        let step = dt as Step;                           // left 11, checked: SHIFT11

        // r1 = r + (v + dv/2 + gdt/2) dt: B7 times B17 is B24, a Pos with no shift.
        let r1 = r + (v + dv / 2 + gdt2) * step;
        let g1 = half_g_dt(r: r1, dt: step);
        let v1 = v + dv + gdt2 + g1;

        let h: Alt = abs(r1) - LAND_RADIUS;
        let hdot = dot(unit(r1), v1) as Rate;            // B1 times B7 is B8; as Rate shifts left 1
        goto wait(for: 2s) then goto cycle(r: r1, v: v1, gdt2: g1);
    }
}
```

The scales are Luminary's, and they are where the precision is:
- **Δt is narrowed before it multiplies.** At B28, `v * dt` would land at B35, whose lsb is
  128 m, and `VXSC`'s rounding would make a 50 m step 0. At B17 the product is a `Pos` at B24
  with no shift. That is Luminary's `SHIFT11`.
- **The ½ is in the constant.** μ/2 is exact at B28, and `HALF_MU * dt` is at B45, keeping about
  19 significant bits of μΔt/2. Folding Δt into a constant at B57 instead would keep 8 (182 lsbs,
  0.35% low, about 4.1 m/s over a 12-minute descent). Writing `/ 2` on a `dp` would be D/S, whose
  result is `sp`.

The `r1` line is one interpretive region, and its push-down depth is 0. The compiler loads `dv`,
shifts it right one (`VSR1`), adds `v` and `gdt2`, multiplies by `step` (`VXSC`) and adds `r`,
all in MPAC. That is 6 ops and about 11 words (*inferred*). Luminary's MUNRVG uses 18 words of
push-down for the step (SRV:1055-1059), but 12 of them are values it keeps for reuse later in
the routine; only 6 come from dividing by `SHIFT11` with `DDV`.

## 4. Literals, constants and conversions

- **Literals are exact, as now** (kb: moonshot-literals-must-be-exact-opts-in), and `~` opts in
  to rounding. A vector literal puts its unit on each component. Working the samples turned up
  two things:
  - The moon's μ is 4.9028×10¹² m³/s², which needs B43 in `m3/s2`. In `m3/cs2` it is
    4.9028×10⁸, which fits B29, and μ/2 is exact at B28 (`HALF_MU`, 3.3). Luminary's own
    −MUDTMUN has Δt folded in, at B38 (its "2(38)", CONTROLLED_CONSTANTS.agc:272). Folding a
    factor into a constant is how a program keeps a product's precision (3.2).
  - A rate like 0.2 m/cs is not exact at B7; that is the literal rule working.
- **Vector and matrix constants are new.** Today a `const` or a module-level `var`'s first
  value can't be a vector literal (E0125). Guidance needs both: the landing site (`LAND`), zero
  vectors (`ZEROVECS`, LLGE:464), and identity for CG at P63 entry (THE_LUNAR_LANDING.agc:104-109).
  Phase 6 allows a vector or matrix literal of literals and constants in both places.
- **`as`** between `vec<sp>` and `vec<dp>` already works (checked in the samples, section 15). On
  `vec<dp>` and `mat` it lowers to `VSL n`/`VSR n` (or `SL`/`SR` for a scalar), checked when it
  narrows. Changing precision is a load in the other mode (`VLOAD` of a `vec<sp>` is `SLOAD`
  three times in practice, *inferred*; phase 6 picks the cheapest).
- **Constant arithmetic is out of scope.** `const HALF_MU_DT = HALF_MU * 200cs` would be E0125
  today. It is a general feature, not a maths one. Luminary's pre-folded constants (−MUDTMUN)
  suggest programs will want it; question 10.

## 5. Interpretive or basic code

### 5.1 The trade

| | Interpretive | Basic |
|---|---|---|
| Code per op | 1 to 1.5 words: half an op-pair word plus an address word, or none for a push-down operand (INTERP:100-131) | 4 to 6 words for a `dp` add; about 15 for a `dot` calling DOTSUB; about 60 inline (*inferred*) |
| Time per op | 50 to 60 MCT of fetch and decode (0.6-0.7 ms), plus the arithmetic: `DAD` about 12, `DOT` about 210, `VXV` about 370 MCT (*inferred*) | the arithmetic alone: DMPSUB is 49 MCT (INTERP:912) |
| Fixed memory | the interpreter, once: about 2,080 words. 937 of them are in fixed-fixed, 989 in bank 00 (all of it) and 157 in bank 01 (from the listing) | none |
| Erasable | 53 more words a job that reaches it: a 43-word area, and a 16-word slot where a compiled job has 6 (7.1) | workspace temporaries for what the interpreter keeps in MPAC and the push-down list |
| Yields | between op pairs (`DANZIG` tests `NEWJOB` only when the pair's second op is done, INTERP:86-91; `STODL`/`STCALL` run as one) | only at state entries and loop heads, so a whole state segment blocks higher-priority jobs |

Dispatch costs depend on the operand's address mode and on whether the op is the first or second
of its pair (from the listing, *inferred*; yaAGC measurement in phase 6 is the authority):

| Operand | First op | Second op |
|---|---|---|
| work area (`nD`) | about 50 MCT | about 37 MCT |
| general erasable or fixed | about 60 | about 47 |
| push-down (address omitted) | about 56 | about 43 |
| unary op or short shift | about 36 | about 23 |

The fixed-memory trade favours the interpreter as soon as a program has more than about 200
interpretive ops (*inferred*, about 10 words saved per op). That is far less than guidance needs.
That break-even counts fixed memory only: each interpretive job also costs 53 more words of the
program's 626 words of erasable, so three take 159, a quarter of the pool. The time trade favours
basic code most for cheap ops: a `DAD` is about five times slower interpreted, a `DOT` only about
1.3 times. Basic code pays in pre-emption instead: it yields only at state entries and loop heads,
so a `Maths::Basic` job's longest state segment is time a higher-priority job may wait.

**The interpreter's fixed memory is pinned.** It dispatches from fixed-fixed and switches `FBANK`
to banks 00 and 01 itself (INTERP:281, 290, 1379), so its code must sit exactly there:
- **Fixed-fixed:** 937 of 2,048 words. They don't fit beside today's runtime: memory.md (e8bfd81,
  3.1 and its decision 8.2) counts the runtime's 1,259 words plus 4b's additions, a five-job
  program 244-276 words short. Moving `SELECTP` and the abort path behind stubs frees about 104;
  the rest comes from moving hot-path scheduler code (dispatch, the T3 interrupt body) to bank 01
  behind stubs, as Luminary did, in step 6a. A harness test reports fixed-fixed's free words, and
  6a turns it into a check for the 937.
- **Bank 00:** all of it, lost to programs.
- **Bank 01:** 157 words. memory.md gives programs the rest of the runtime's bank 01, 580 words
  less these 157, before 6a's hot-path move takes its share.

A program that links the interpreter has those banks reserved; the bank-overflow error (phase 4b)
counts them.

### 5.2 The default comes from the types

- **Interpretive**: anything on `vec<dp>` or `mat`; D `*` D; D `/` D; `dot`, `cross`, `abs`,
  `unit` and `transpose` on `vec<dp>`/`mat`; `sqrt`; `dp` trigonometry.
- **Basic**: everything on `sp`, `int` and `vec<sp>` (including `dot` and `cross` of `vec<sp>`,
  which are `MP`s and adds); D `±` D; D `*` S; D `/` S; `sp` trigonometry.

This is the main knob, and it is the developer's: **precision chooses the code.** Luminary made
the same choice. Its speed-critical work, QUICTRIG, the throttle, LANDISP and the radar weights,
is single precision in basic code. Its vector maths is double precision in the interpreter.

A run of interpretive operations is one **interpretive region**: `TC INTPRET`, the ops, and
`EXIT` back to basic. Neighbouring statements share a region when nothing basic comes between
them. Within a region, values stay in MPAC or on the push-down list instead of going back to
erasable. An op that would be basic on its own, such as D `±` D, stays in the region (`DAD`,
`DSU`) when its operand is already in MPAC: `abs(r1) - LAND_RADIUS` is `ABVAL` then `DSU`, as
Luminary writes it (SRV:1081-1085), not an `EXIT` and a re-entry. The compiler forms regions;
that is code layout, not a policy.

**Control flow inside a region.** An `if` or `match` on an interpretive value, and a loop whose
body is interpretive, stay in the region: the compiler emits the interpreter's branches, `BPL`,
`BMN`, `BZE`, `BHIZ`, `BOV` and `GOTO`, as Luminary does (LLGE:626-634). A failed check's path
(`BOV` to the check's handler) is a branch like any other. A region's worst-case time is its
**longest path**, not the sum of its ops; a loop inside one needs the bound phase 5 already asks
of loops.

### 5.3 A job's header can choose basic code

```moonshot
enum Maths { Interpreter, Basic }       // crates/compiler/src/stdlib/job.moon, beside OnError

job THROTTLE (priority: 30, maths: Maths::Basic) { … }
```

- `Maths::Interpreter`, the default, is section 5.2.
- `Maths::Basic` lowers every operation that has a basic form (section 6) to it. An operation
  with none is an error, E0920, which names the operation and the job. Such a job reaches no
  interpretive code, so it needs no 43-word interpreter area and its slot is 6 words, not 16
  (7.1; memory.md 4.5): 59 words of erasable become 6. Some of the 53 saved go back to workspace
  temporaries for what the interpreter kept in MPAC and on the push-down list. And if no job
  reaches interpretive code, the program links no interpreter at all, and banks 00 and 01 are
  the program's, apart from the routines a basic `sqrt` or `abs(v)` calls (section 6).
- Basic code yields only at state entries and loop heads, so the job's longest state segment
  blocks every higher-priority job for its whole length (5.1, 12.3). The report shows it.
- A sub reached from both kinds of job is lowered once per context. The compiler already makes
  a copy per context (semantics 5.1, 8.4), so this costs nothing new in the design. It does cost
  fixed memory: two copies of the code.

**Why a header and not an annotation, a block or a budget:**
- "Headers configure jobs, tasks and programs; annotations only make claims about code"
  (jobs-and-scheduler, headline). Choosing a lowering is configuration.
- A job is the unit that owns an interpreter area, so it is the unit that can give one up.
- A finer grain, per sub or per block, is question 1. The case for it is SERVICER, which is one
  job, mostly interpretive, with a fast basic prologue. That prologue is `sp` work, which
  section 5.2 already makes basic.
- **A budget doesn't choose.** If `@budget` or a full bank made the compiler switch lowerings,
  that would be an optimiser deciding where time and memory go. It would be a policy, and builds
  would change shape when an unrelated sub grew. Instead the `@budget` error (phase 5) and the
  bank-overflow error (phase 4b) each list the interpretive regions on the path, with both costs
  from section 12's table. The developer then moves a job to `Maths::Basic`, or narrows a value to
  `sp`.

### 5.4 What the report shows

The build report gets a **Maths** section:

```
Maths: 3 interpretive regions, 41 ops, 46 words; basic would be 380 words, saving 9.1 ms
  SERVICER (Interpreter): 2 regions, 35 ops, 39 words, 31.2 ms; basic 320 words, 23.5 ms
    erasable: 43-word area + 10 more slot words = 53; Basic would need 6 + 24 of workspace
    kept on the interpreter by: unit (servicer.moon:14:14), dp / (13:27)
    longest stretch without a yield: 1,040 MCT (servicer.moon:34:20, UNIT then DOT)
    servicer.moon:29:18  6 ops, push-down 0 of 34
    servicer.moon:13:27  9 ops, push-down 6 of 34, 1 let in the area (6 words)
  THROTTLE (Basic): longest state segment 4.2 ms
  …
  interpreter: linked, 2080 words: 937 fixed-fixed, 989 bank 00 (all), 157 bank 01
```

The figures above are illustrative. Section 12's cost table gives the real ones. Per job, the
report shows the erasable the interpreter costs it, the operations that keep it on the
interpreter (those with no basic form, which `Maths::Basic` would reject), and the longest time
it runs without a yield: between op pairs for an interpretive job, a whole state segment for a
basic one.

## 6. Basic forms, and which contexts may use them

Which operations have a basic form, and where each one may run:

| Operation | Basic form | Uses | Jobs (`Basic`) | Interrupt code |
|---|---|---|---|---|
| `sp`, `vec<sp>`, D±D, D×S, D/S | inline, as today | A, L, workspace | yes | yes |
| `dot`, `cross` on `vec<sp>` | inline `MP` and adds | A, L | yes | yes |
| D `*` D | `DMPSUB`, 49 MCT (INTERP:912-937) | MPAC, ADDRWD | yes | **no** |
| `v * s` on `vec<dp>` | three `DMPSUB`s, each followed by `VROUND` (INTERP:945), as `VXSC` does | MPAC, ADDRWD | yes | no |
| `dot`, `m * v`, `transpose(m) * v` | `DOTSUB` (INTERP:966-1002) | MPAC, BUF, DOTINC | yes | no |
| `dot(v, v)`, `abs(v)` | `VSQSUB` (INTERP:2475), then `SQRTSUB` for `abs` | MPAC | yes, through a bank-00 stub | no |
| `sqrt` | `SQRTSUB` (INTERP:2503; returns with `TC Q`, 2590) | MPAC | yes, through a bank-00 stub | no |
| `cross` on `vec<dp>` | six `DMPSUB`s and `DAS` | MPAC | yes | no |
| `vec<dp>` `±`, `-`, `as` | inline `DCA`/`DAS`/shifts | A, L | yes | yes |
| `sin`, `cos` on `sp` | `SPSIN`/`SPCOS` (SINGLE_PRECISION_SUBROUTINES.agc:39-70) | TEMK, SQ | yes, under `INHINT` | yes |
| `asin`, `acos` on `sp` | `SPARCSIN` (FINDCDUW_-_GUIDAP_INTERFACE.agc:627-640), "±5 BITS" within ±0.94 | SR, TEM1 | yes, under `INHINT` | phase 6 checks TEM1 |
| D `/` D, `unit`, `dp` trigonometry | **none** | | E0920 | E0921 |

`DMPSUB` and `DOTSUB` are in fixed-fixed. `VSQSUB` and `SQRTSUB` are in bank 00, so a basic
caller reaches them through a stub that sets `FBANK`, about 4 words, as memory.md's stubs do.
`unit` stays interpretive-only: `UNIT` is an opcode body that ends in `DANZIG`, not a
subroutine. So do `dp` `sin` and `cos`: `SINE`'s argument reduction ends in `DANZIG` too
(INTERP:2656-2710), and only the polynomial, `POLY` (1037), is callable. A basic `dp` sine
would be new code around `POLY`, and is left out.

Two rules come out of this table.

**MPAC belongs to the job that's running.** The interpreter's subroutines keep their state in
MPAC and the exec temporaries. Those are "EXEC TEMPORARIES WHICH MAY BE USED BETWEEN CCS NEWJOBS"
(ERASABLE_ASSIGNMENTS.agc:245), and MPAC is in the core set, which is swapped on a job switch
(EXECUTIVE.agc:217-282). So a job may call them between yields, which basic code always has.
Interrupt code may not: it would overwrite the interrupted job's MPAC. So interrupt code gets
only the inline forms.

**Shared temporaries need `INHINT`.** `SPSIN` keeps its state in TEMK and SQ, which T4RUPT's code
uses too (T4RUPT_PROGRAM.agc:1336-1354). QUICTRIG calls it from a job with `INHINT # INHINT SINCE
DAP USES THE SAME TEMPS` (POWERED_FLIGHT_SUBROUTINES.agc:132). The compiler emits the `INHINT`
around a job's call, and a task already runs inhibited. That is a concurrency fact only the
compiler can check, so it belongs in the compiler (section 10). `SPSIN` costs about 25 MCT, so
the inhibited time is small. It is still counted against the blocking limit.

**The basic forms use the interpreter's own routines and its rounding**: `DMPSUB`, `DOTSUB`,
`VSQSUB`, `SQRTSUB` and `VROUND`, in the order the interpretive op calls them. A basic sequence
leaves the third word in MPAC+2 where the op would, so a basic `sqrt(dot(v, v))` reads it as the
region does. So each operation gives a `Maths::Basic` job the same bits as an interpretive one,
and phase 6's differential test holds the compiler to that (12.2). Where a value crosses a `let`
or a state, both lowerings store it as its type and lose MPAC+2 alike. These routines are part
of the interpreter's code, so a program whose jobs are all `Basic` still links about 150 words
of it (*inferred*), not the whole interpreter; with a `sqrt` or `abs(v)` it links those
routines' bank-00 words too.

A task sample, in the shape of LANDISP. It compiles today with `dot` written out by hand (section 15):

```moonshot
type Half  = vec<sp<B1>>;             // RUNIT, UHZP: half-unit vectors
type VVect = vec<sp<B5, m/cs>>;       // VVECT: M/CS * 2(-5) (LANDING_ANALOG_DISPLAYS.agc:206-216)
type Rate  = sp<B5, m/cs>;
type Angle = sp<B-1, rev>;            // SPSIN's argument, SCALED AT PI

var runit_x: sp<B1> = 0.0;            // written by the guidance job
var altrate: Rate = 0.0m/cs;          // LANDISP's

task LANDISP (every: 20cs) {
    sub run() {
        let r: Half = [runit_x, 0.0, 0.0];
        let v: VVect = [0.0m/cs, -1.0m/cs, 0.0m/cs];
        altrate = dot(r, v) as Rate;  // three MPs and adds at B6; as Rate shifts left 1
        let c = sin(0.0rev as Angle); // SPSIN, under the INHINT a task already has
    }
}
```

## 7. The push-down list and where temporaries live

### 7.1 The area

Each job that reaches interpretive code has a 43-word interpreter area, words 0D to 42D
(Luminary's `VACn ERASE +42D`, ERASABLE_ASSIGNMENTS.agc:441-452). The job switch and the restart
walk point FIXLOC and PUSHLOC at it, in place of FINDVAC (section 8).
- Words 0-33 are the push-down list and the region's temporaries.
- Words 34-42 are the interpreter's: LVSQUARE and LV (34D-37D), X1 and X2 (38D, 39D), S1 and S2
  (40D, 41D), and QPRET (42D) (ERASABLE_ASSIGNMENTS.agc:153-159).
- There is no spare word. Luminary's use flag, `VACnUSE`, is the word *before* each area, and
  the slot has no need of it. The compiler never emits `43D` or `44D`: the interpreter takes any
  address below 45 as FIXLOC-relative (`-ENDVAC`, INTERP:134, 270), so those two would reach past
  the area into whatever follows it.
- The area must be in **unswitched erasable**: the interpreter adds FIXLOC to an `nD` address
  without setting EBANK (INTERP:136-140). So it comes from the program's 626 words (kb:
  program-erasable-633-words-e0818-and), as the slot does.

Nothing in the area survives a save: the job resumes at its state's entry (jobs-and-scheduler
4.2). The area does survive a job switch, since each job has its own, once the job switch
carries FIXLOC (section 8).

The area is the job's, not the program's. Phase 4b's memory.md (e8bfd81, 4.5) shrinks the slot of
a compiled job to 6 words and gives each job its slot size through JOBTAB. A job that reaches
interpretive code keeps the full 16-word slot, with its 12-word core set, as well as its area: it
can be switched out in the middle of a region, with its value in MPAC and MODE, and the executive
must save them (EXECUTIVE.agc:247-271). That is **59 words of erasable a job**, 53 more
than a compiled job's 6. Two jobs of one program cannot share an area either: the interpreter can switch jobs
between op pairs, at DANZIG (`CCS NEWJOB` / `TCF CHANG2`, INTERPRETER.agc:86-91), so another job
can run in the middle of a region and enter interpretive code of its own. Only jobs that can
never be live together, those in different programs (jobs-and-scheduler 2.4), may overlay their
areas, for the same reason they may overlay their slots. Making regions that never yield, so a
program could share one area, would need a non-yielding interpreter entry (question 12).
Interrupt code never runs the interpreter (section 9), so the interrupt context has no area.

### 7.2 The depth check

- A push costs the width of MPAC's value: 2 words for a `dp`, 3 for a triple, 6 for a vector
  (INTERP:232-262). A pop, an omitted address, frees it.
- The compiler evaluates each expression with the left operand in MPAC. It pushes only when the
  right operand is itself an expression, not a place it can address.
- To push less, it swaps the operands of a commutative op, and uses the reversed ops, `BDSU`,
  `BVSU` and `BDDV`, when the left operand is the simple one (Sethi–Ullman). It never
  reassociates: `(a + b) + c` overflowing at `a + b` is a check that must stay where the
  developer wrote it.
- An expression's **depth** is the most words pushed at once. For example:

  ```
  let a = cross(cross(r, v), cross(u, w)) + cross(cross(r, w), cross(u, v)) * k;
  ```

  The left `cross` of crosses is 6 deep: `cross(r, v)` in MPAC, pushed while `cross(u, w)` is
  formed. The right term, `cross(cross(r, w), cross(u, v)) * k`, is also 6 deep, and runs while the left term's 6 words wait
  on the list, so the whole is **12 words**. A balanced tree of vector operations needs 6 words
  a level below the top, so passing 34 takes about 7 levels; `dp` values, 2 words a push, take
  about 19.
- The limit is 34 words. The region's `let`s share the area with the list (7.3), but the compiler
  places them only in what the region's deepest push leaves free, and moves the rest to the
  workspace; they never make an expression too deep.
- **Too deep is an error, E0919**, at the expression. It says how deep it is, and which
  subexpression to split out with a `let` to fit:

  ```
  error[E0919]: this expression needs 36 words of push-down; 34 fit in GUIDANCE's interpreter area
    --> guide.moon:52:17
     |
  52 |     let a = …;
     |             ^^^ 36 words deep
     = help: split out the deepest subexpression (30 words deep, 52:40) with a `let` above
  ```

  **A split can change the result's last bits**, not only its cost. A `let` stores the value as
  its type, and a `dp` drops the third word that `DOT`, `DMP`, `MXV` and `VXV` leave in MPAC+2,
  which a following `SQRT` reads (INTERP:2365-2370, 2507-2511). So the help says so when the
  split is above a `sqrt`, `abs` or `unit`.
- The depth is reported per region (5.4). Phase 6's checkpoint G names this error. Two tests keep
  it honest: a harness check that the measured PUSHLOC never passes FIXLOC plus the static depth
  at any op, over every interpretive program test; and a program whose expression is exactly 34
  words deep, which compiles and runs, beside one 36 deep that gets E0919.

Luminary never checks the depth (INTERP:232-262), and never needed more than about 18 words in
landing (section 1). So E0919 will be rare. It is a safety net, not a constraint on the developer.

### 7.3 What "split it with a let" costs, and where the let lives

A `let` of an interpretive value costs a store word (`STORE` takes its address in the same word,
INTERP:413-449) and an address word to load it back, where a pop would cost nothing. That is about
2 words of fixed memory, and about 100 MCT for the store and the reload (*inferred*).

Where it lives:
- **In the interpreter area, if it fits**, at a fixed offset above the region's deepest push,
  addressed FIXLOC-relative (`nD`), as Luminary keeps QUADGUID's coefficients at 26D-30D. This
  costs no erasable.
- **Otherwise in the workspace**, 2, 3 or 6 words, as any `let`.
- **Always in the workspace when an arm reads it.** An arm (`goto … then`) reads its captures in
  place after the save (`InPlace`; kb: exits-and-arms-hidden-mir-params-the), and the area is
  dead at a save. In the 3.3 sample, `r1`, `v1` and `g1` are the arm's arguments, so they stay in
  the workspace: 18 words.

The compiler packs the region's `let`s into the area by lifetime, in a single pass. Basic code
reaches the area only through `INDEX FIXLOC`, about one more word per access, so a `let` that basic
code reads more often than interpretive code stays in the workspace.

**Calls inside a region.** Today every call ends the region (ir.md:648-655), so a value in MPAC
goes to erasable first. Phase 6 adds an interpretive calling convention for an interpretive sub
called from a region, as Luminary uses it:
- `CALL` (or `STCALL`, which stores MPAC first) puts the return address in QPRET (42D) and
  enters the callee's interpretive code; `RVQ` returns through QPRET. A callee that calls again
  saves QPRET with `STQ` into its own workspace first.
- Arguments go where the callee's parameters live, its workspace, before the `CALL`; the result
  comes back in MPAC, with its mode. MPAC+2 is not carried across a call.
- The callee's pushes sit above the caller's PUSHLOC, so the depths add: a call site's depth is
  the caller's depth at the call plus the callee's own, and E0919 checks the sum.
- A callee reached from regions keeps its `let`s in its workspace, not the area, since the area's
  offsets above the caller's push are the caller's.
- A call to a basic sub, or to a `once` sub, leaves the region (`RTB`, or `EXIT` and re-entry),
  as today.

**This is phase 4b's business too.** The interpreter area is one more overlay region whose
lifetime is "between two saves of one job". This proposal assumes, and docs/proposals/memory.md
(phase 4b, e8bfd81, 4.5) agrees:
1. each job that reaches interpretive code has an area of its own, live across its yields, and a
   16-word slot (7.1), overlaid only with jobs of other programs;
2. nothing in it is live across a save;
3. the compiler may place interpretive temporaries at FIXLOC-relative offsets in it, and the
   overlay verifier counts them as the area's words;
4. `vec` and `mat` values outside it are ordinary erasable, overlaid like any other.

The stand-in sample (section 15) shows what is at stake, with a caveat. With each operation a
sub, its parameters get a workspace of their own, and SERVICER's workspaces come to 370 of the
program's 626 words of erasable. That is a stand-in's cost: real intrinsics take no workspace,
and only real user subs called from a region pay for theirs. The interpretive form keeps those
values in MPAC and the push-down list instead.

### 7.4 One copy of interpretive code for several jobs

FIXLOC-relative addressing makes interpretive code independent of which job runs it. An
interpretive sub whose operands are all in the interpreter area, in its parameters, or read-only
could have **one copy for all the jobs that reach it**, instead of one per context. That would
save fixed memory. It needs parameters passed in the area, and it changes semantics 5.1's
copy-per-context rule. Question 6 decides to measure it in phase 6 first. FIXLOC is,
in effect, the base register memory.md says the AGC lacks, so 4m's layout should leave room for
it rather than rule it out.

## 8. Restarts

**A GOJAM mid-interpretive-expression loses everything the interpreter holds:** MPAC, LOC, the
push-down list, X1/X2/S1/S2 and QPRET. Luminary frees every core set and VAC area at restart and
checkpoints none of it (FRESH_START_AND_RESTART.agc:514-536). That fits the restart model as it is.
- The job resumes at its last save, its current state's entry (semantics 6), and computes the
  state again from its parameters. The restart walk points FIXLOC/PUSHLOC at the slot's area and
  clears OVFIND.
- **An interpretive `STORE` can't publish anything half-done.** It writes only to places the
  state stages: locals, working copies of `var`s, and the next state's arguments. Publishing
  happens in the save routine (semantics 6.1; kb: module-level-var-one-writer-its-working). So
  the interpreter needs no restart points, phases or `PHASCHNG` of its own. Luminary needed them
  (QUIKFAZ5, FASTCHNG, LLGE:1433-1439) because it published in place.
- **What a restart costs is one state's work, again.** A long interpretive computation that
  shouldn't repeat is split into states, which is the restart model's tool for it. That is
  SERVICER's pattern: compute into RN1/VN1, then COPYCYC (SRV:503-515). Here the next state's
  parameters are RN1 and VN1, and the save routine is COPYCYC.
- **Saves get bigger.** A `vec<dp>` state parameter is 6 words that the save routine copies under
  `INHINT`, a `mat` is 18 (kb: a-save-routine-must-not-test-a-word-it). COPYCYC copies 20 words
  with interrupts off. The report's blocking time already counts this. Phase 5 should check it
  against the 1-ms-class limits.
- **The restart sweep covers interpretive code.** Phase 6 adds restart programs with GOJAMs inside
  interpretive regions, including inside an interpretive op and between a `STORE`'s `DXCH`s
  (INTERP:476-500). That checks the claims above.

What the restart model needs: **nothing new**, beyond the walk setting FIXLOC/PUSHLOC and
clearing OVFIND. Section 6.4's effects don't change either. Interpretive maths is pure. An
interpretive region calling a `once` sub through `RTB` is the same as a basic call.

**The job switch needs real work, though.** Luminary's `CHANJOB` folds OVFIND into the sign of
the saved PUSHLOC, sets FIXLOC from the job's core set, and resumes an interpretive job through
`CHANG2` and `INTRSM` (EXECUTIVE.agc:79-84, 247-289). Moonshot's `JOBOUT`/`JOBIN`
(runtime/sched/sched.agc:77-127) copy MPAC to MPAC+7, LOC and the PUSHLOC pair, and nothing
else; nothing in runtime/ sets FIXLOC or saves OVFIND, and `CHJSTART` enters a new job without
`JOBIN`. With two interpretive jobs, one would resume with the other's FIXLOC and write into its
area, and a pending overflow would be taken by the wrong job's `BOV`. Step 6a adds:
- **`CHANG2` and an interpretive resume**: `DANZIG`'s `TCF CHANG2` saves the job mid-region, and
  `CHANJOB` resumes it through `INTRSM` (restoring BANKSET and LOC and re-entering `DANZIG`)
  rather than as basic code;
- **OVFIND saved in PUSHLOC's sign** by `JOBOUT`, and restored by `JOBIN`, as Luminary does;
- **FIXLOC loaded by `JOBIN`** from the job's area address, which `JOBTAB` gives;
- **`CHJSTART` initialising** PUSHLOC and FIXLOC to the job's area and clearing OVFIND, since it
  skips `JOBIN`.

That is about 15-25 words of fixed-fixed (*inferred*), on top of the interpreter's 937, and
memory.md's step 6a (4.5) already names it. jobs-and-scheduler 5.1's "calls the new `CHANJOB`
unchanged" is wrong on this point (section 11). The restart sweep and a two-job interpretive
program test (each job checking its own results after many switches) cover it.

## 9. Tasks, abort programs and the stretch after a commit

**Interrupt code can't run the interpreter.** That is semantics 3.4 and jobs-and-scheduler 2.4,
restated against the current design:
- A task runs in T3RUPT, inhibited, in the one interrupt context (semantics 8.4). `INTPRET`
  starts with `RELINT` (INTERP:52), and interrupts don't nest.
- MPAC, LOC and PUSHLOC in core set 0 are the interrupted job's. A task that used them would
  corrupt that job.
- `DANZIG` would call `CHANJOB` from inside an interrupt (INTERP:90-91).
- Even one `DOT` is about 3 ms, too long to keep interrupts off.

So **E0921: an operation with no basic form in interrupt code**, at the expression, naming the
task. Its help suggests an `sp` form, or computing it in a job and publishing it through a
`var`, which is what LANDISP does with SERVICER's half-unit vectors. Everything in section 6 marked
"yes" for interrupt code is allowed: `vec<sp>` arithmetic, `dot`/`cross` of `vec<sp>`, D×S,
`vec<dp>` adds, and `sp` sine and cosine.

**Abort-program jobs** have no interpretive operations (jobs-and-scheduler 2.4). With this
proposal that reads: an abort-program job lowers as `Maths::Basic`, whether or not its header says
so, and an operation with no basic form is E0920. A basic form can't yield, so the job still runs in
one stretch.

**The stretch after a commit.** In a job that another can restart, nothing may yield between the
first committed action and the save (jobs-and-scheduler 2.4), and the interpreter may yield at any
op. So an interpretive operation there is an error, **E0922**, with the commit and the operation
as its labels. The fixes are:
- move the maths before the commit;
- `goto` a state that does it;
- use the basic form, when there is one: the help names it, and `Maths::Basic` gives it.

A non-yielding interpreter entry, one that reads NEWJOB without switching, would lift the rule. It
would also make the Night Watchman's view of the job wrong, and change imported code. Question 12
decides against it for now, until phase 5 bounds region WCET.

**Yields mid-state.** An interpretive job can be switched out between op pairs, where today only
state entries and loop heads are yields. `DANZIG` tests `NEWJOB` only when the pair's second op
is done (INTERP:86-91), and `STODL`/`STCALL` run as one unit; but the compiler treats every op as
a yield, which is the safe assumption for sharing data, and E0922 rests on it. The yields
analysis (crates/compiler/src/analysis/yields.rs), which today knows only state entries and loop
heads and which 4m's overlay proof trusts, learns that every op of an interpretive region is one.
A mutation test (a region's yield dropped from the analysis) shows the overlay verifier then
fails. Phase 5's response-time analysis gains a finer pre-emption grain (12.3).

**Torn reads.** A reader of another job's `var` already sees the published value change at any
yield, and one job's `vec` `var` read by another is safe: its value changes only in a save,
under `INHINT`, and one `VLOAD` is one op, with no switch inside it. A **task** is different: it
can interrupt in the middle of a `VLOAD`, which is three `DCA`s with interrupts on, and leave
the reader with half an old vector. So a multi-word `var` that a task writes is read by a job
only under `INHINT`, as a basic copy into the workspace (the compiler emits it), and never
directly from interpretive code. Records in `var`s are E0125 today, so vectors are the first
case.

## 10. Facilities and policies: intrinsics, runtime and stdlib

The channel rule: the compiler provides what only it can check or lay out.

**Intrinsics, in the compiler:**
- the operators on `vec<dp>`, `mat` and D×D/D/D;
- `dot`, `cross`, `unit`, `abs`, `transpose`;
- `sqrt`, `sin`, `cos`, `asin`, `acos`.

Each needs the compiler for at least one reason only it can serve:
- **The result type depends on the operands' scales.** `dot(a, b)` is B(a+b). The language has no
  generics over scale, and adding them for this would be a bigger change than the intrinsics.
- **Regions and the push-down list.** Only the compiler sees a whole expression, so only it can
  keep it in MPAC, count its depth (E0919) and place its `let`s in the area.
- **Checks and range analysis.** An overflow `BOV`, a division guard or a domain check is removed
  only when range analysis proves it can't fail. That is the compiler's.
- **Two lowerings per context.** Choosing interpretive or basic per job, and refusing interrupt
  code (E0921), needs the call graph's contexts.
- **Concurrency.** The `INHINT` around a job's `SPSIN` (section 6) is the shared-temporary rule
  only the compiler can apply.

`sin`, `cos`, `asin` and `acos` have fixed scales and could be stdlib wrappers over `@asm`. But
they are interpreter opcodes, which only a region can use, and they need the `rev` wrap and the
`sp`/`dp` choice. So they stay intrinsics. `sqrt`'s scale depends on its argument's.

`normunit` and `atan2` are intrinsics too, for the first reason: `normunit` (NORMUNIT, `unit`
with a normalising shift for precision, RTB_OP_CODES.agc) returns a scale that depends on its
argument's, and `atan2(y, x)` needs `y` and `x` at one scale, whatever it is. Without generics
over scale, a stdlib sub could offer them only at one fixed scale each. If the language gains
generics over scale, they move to the stdlib.

**Runtime, imported code:**
- the interpreter (runtime/luminary, "imported nearly whole", jobs-and-scheduler 5.1), with
  `SQRTABRT` and `ACOSABRT` patched so they can't be reached (the compiler's own domain test
  comes first, section 3.2), and the job-switch work of section 8;
- the basic routines: DMPSUB, DOTSUB, VSQSUB, SQRTSUB, VROUND, SPSIN/SPCOS, SPARCSIN.

The compiler knows their entry points, encoding, scales and costs, as it knows the instruction
set's. **This is where the AGC bends the principle.** The interpreter is a runtime library, but
it is the AGC's second instruction set. Its depth, cost and scale rules are things the compiler
must check, so the compiler can't treat it as an opaque library.

**The `maths:` header field bends it too.** The other job-header fields, `priority` and
`on_error`, configure what the job does at run time; `maths:` is read only by the compiler, to
choose a lowering. It is still configuration the developer states, not a choice the compiler
makes, and the `enum Maths` lives beside `OnError` in crates/compiler/src/stdlib/job.moon. But it
is a header field that exists because the compiler has two instruction sets to lower to, which
is the AGC's doing.

**Stdlib, moon code over the intrinsics:**
- `vdef`-style vector building, and frame builders (a rotation from three unit rows, as CGCALC),
  each at the scales Luminary used.

They're ordinary subs, and a program that wants another precision or algorithm writes its own.

**Program code, never the compiler's or stdlib's:** gravity, average-G, the guidance equations,
the TTF cubic and its root solver, the radar weights. That is semantics principle 7 (kb:
moonshot-language-design-lives-in-docs): the flight software's maths is the program's.

**Not in the compiler, deliberately:**
- automatic choice of lowering by budget (5.3);
- reassociating expressions to save push-down (7.2);
- a rounding mode of its own: each op rounds or truncates exactly as the interpreter does
  (`VXSC` and `VSRn` round, `DMP` and `DDV` truncate), and a `round()` intrinsic waits for a
  program that needs it (question 8).

## 11. Changes to semantics and the other documents

These are proposed and not edited. They wait for approval, and phases 4b and 4e don't touch these
sections. Items 1 and 2 are **choices, not corrections** (question 4): semantics' +1 and +2 are
sound, since they never overflow, and the interpreter's B(a+b) keeps a bit or two more precision
at the cost of a check, which range analysis can drop only when the operands stay under about
2/3 of their scales.

1. **3.1, `cross(a, b)`**: "B(a+b+1): two products differenced" would read **B(a+b), checked**.
   The interpreter's `VXV` adds no shift and sets OVFIND on overflow (INTERP:1267-1317).
2. **3.1, `m * v`**: "at B(a+b), plus 2 for `m * v` (three terms summed)" would read **B(a+b),
   checked**. `MXV` is three `DOTSUB`s with no shift (INTERP:1150-1189), and Luminary's frame
   changes rely on that (`MXV VSL1 REFSMMAT`, SRV:473-477).
3. **3.4, "The developer doesn't choose which code runs where; the compiler does, from the types"**
   should become section 5.2 and 5.3's rule: the types choose by default, and a job's `maths:`
   header can choose basic code.
4. **3.4, "Using an interpretive operation in a `task`… is a compile error"** should become
   "an operation with no basic form in interrupt code" (section 9). `sp` sine and cosine and
   `vec<dp>` adds are allowed there.
5. **3.4's sample**, `unit(r) * (-GM_MOON / dot(r, r))` at `vec<dp<B2, m/s2>>`, hasn't been
   compiled (kb: proposal-samples-compile-them-not-only). At the moon's μ in m³/s² it needs B43,
   and the quotient has no context scale as an operand of `*`, so it is B(a−b). Section 3.3's
   `half_g_dt` should replace it.
6. **5.2's table** gains `transpose`, and `sin`/`cos`/`asin`/`acos` lose "interpretive": they are
   basic on `sp`.
7. **3.1** gains `v / s`, `transpose(m) * v`, `m[i]`, and the `rev` wrap for trigonometry.
8. **The semantics 3.4 sample's comment**, "interpretive → FINDVAC" (semantics l.1884), should
   say the job's interpreter area: there is no FINDVAC.

The same approval would correct two other documents:
- **jobs-and-scheduler.md 5.1**: `DANZIG` "calls the new `CHANJOB` unchanged" is wrong; the job
  switch needs section 8's work. Its erasable table's "interpreter area | 44" is 43, and the slot of
  an interpretive job stays 16 words.
- **implementation-plan.md, phase 6**: it still says `FINDVAC` (l.336) and counts "VAC areas"
  (l.121, 318). It lacks the `maths:` header, the basic forms, E0919-E0922, vector constants, the
  `rev` wrap, the job-switch work and the report's Maths section. Section 14 lists what to add.

## 12. Testing, the model and the cost table

### 12.1 The meaning, and the model

`crates/agc/src/arith/fixed.rs` gives exact meanings: results truncated toward zero, and a
Fault where a check fails. `machine.rs` models the instructions bit for bit. The
interpretive ops don't fit the exact model:
- `DMP` forms its product with DMPSUB, which drops the lowest partial product, so the bits are
  not the exact product truncated (*inferred* from INTERP:912-937; phase 6 confirms).
- **Some ops round.** `VXSC` rounds each component through `VROUND` (INTERP:945, 1203-1240), and
  `VSRn` rounds (1471). `DMP`, `DDV` and the rest truncate.
- **MPAC has a third word.** `DOT`, `DMP`, `MXV` and `VXV` leave a triple-precision result, and
  `SQRT` reads MPAC+2 (INTERP:2365-2370, 2507-2511); `DLOAD` zeroes it (66). So `sqrt(dot(v, v))`
  in one region and through a `let` can differ: at x = 2⁻¹⁵ + 2⁻²⁸, about 3.05×10⁻⁵ against 0.
- `SIN`, `COS`, `ASIN`, `ACOS` and `SQRT` are polynomial and iterative approximations (POLY,
  INTERP:1031-1070; INTERP:2644-2710).

**Decision (question 3): the interpreter's bits are the meaning.** A new module,
`agc::interp`, ports each op from INTERPRETER.agc: DMPSUB, DOTSUB, VXV, VXSC with VROUND, the
rounding shifts, UNIT, DDV with its normalisation, SQRT and POLY with Luminary's coefficients.
Its state is MPAC with its third word, MODE and OVFIND, so a sequence of ops is modelled as the
region runs it, and a `let` or a state parameter stores the value as its type. `fixed.rs` keeps
the exact meaning, and the tests bound the difference: at most 1 ulp for `DMP`, as measured for
the rest. The basic forms call the same routines and the same rounding (section 6), so
`Maths::Basic` and `Maths::Interpreter` give the same bits. Switching a job's header never
changes a result.

### 12.2 The differential test

`harness::generate` (crates/harness/src/generate.rs) gains `vec<dp>`, `mat`, D×D and D/D
expressions; `dot`, `cross`, `unit`, `abs` and `transpose(m) * v`; `sqrt` and the trigonometry;
narrowing `as` and `saturate` on them. It needs three changes to do it:
- **`Shape` gets a lowering field**, `Interpreter` or `Basic`, and the test runs each program
  in both. An expression with an op that has no basic form (D/D, `unit`, `dp` trigonometry) is
  generated only for the interpreter.
- **`TEST_WORDS` grows** past 16: a `mat` is 18 words, and a case with two `mat` operands and a
  result needs about 60. The harness's `TESTW` block grows to match; a test program has the erasable to
  spare.
- **Inputs are sampled.** A `dp` operand has 2²⁸ values, so the generator draws them, with the
  edges (0, ±1 lsb, ±max, values near 2/3 of the scale and near the partial-sum overflow of
  `dot`) always included, as it does for `sp` today.

crates/moonshot/tests/differential.rs runs each on yaAGC and compares it with `agc::interp`:
- bit for bit;
- every check failing exactly where the model faults;
- for ops with a basic form, the two lowerings' results equal.

The approximations also get a sampled sweep of each op on yaAGC against f64, with a **fixed
bound written in the test** for each op, which the sweep can fail: for example SPARCSIN's "±5
BITS" within ±0.94 (FINDCDUW_-_GUIDAP_INTERFACE.agc:627-640). Each bound is a documented fact of
the op, in the report's trusted list.

### 12.3 The cost table, and phase 5

Semantics 12.1 already says every interpreter op has a cost measured once and kept in a table.
Concretely:
- **A row per op and addressing mode**: direct, indexed, push-down (address omitted), work-area
  (`nD`) and general erasable. Each row gives the op's words and its worst-case MCT, including
  `DANZIG`'s dispatch. The dispatch differs for the first and second op of a pair, roughly 50 and
  37 MCT from the work area, 60 and 47 from general erasable, 56 and 43 from the push-down list,
  36 and 23 for a unary op (5.1, *inferred*), so the row keeps both.
- **Measured on yaAGC** with the patched build's breakpoints (kb:
  yaagc-paced-to-real-time-debugger-lacks). The measurement, not the listing, is the authority.
  Data-dependent ops (DDV's normalisation loop BUFNORM, INTERP:1896-1905; SQRT; UNIT) are measured
  at the bound of their loop, which comes from reading the code.
- **Checked into crates/agc** as data, listed in the report as trusted facts (semantics 12.5). Every
  test run checks that each measured region cost is at most the static one.
- **The basic forms** are costed as basic code already is, by instruction, plus DMPSUB's measured
  49 MCT.

Phase 5 then needs five things from this proposal:
- **Region WCET** is its longest path through the region's branches (5.2), each op its row, plus
  `TC INTPRET` and `EXIT`. A loop in a region uses phase 5's loop bound; a failed check's path
  is a path.
- **Pre-emption grain.** A region is pre-emptible between op pairs. A higher-priority job waits
  at most one pair, the longest being `VXV` then `UNIT` at about 1,250 MCT (*inferred*).
- **Blocking by a basic job.** A `Maths::Basic` job yields only at state entries and loop heads,
  so a higher-priority job may wait its longest state segment. Semantics 12.1's response-time
  analysis counts higher-priority interference only; it must add this blocking by a lower-priority
  job's segment, which is true of every compiled job today and grows with basic maths.
- **Interrupts off.** The interpreter runs with interrupts on. Only `INHINT`-wrapped basic calls
  (`SPSIN`), reads of task-written vectors (section 9) and saves of vector parameters add time
  with interrupts off.
- **Capacity.** Each job that reaches interpretive code costs 53 more words of erasable than a
  compiled one (7.1). `Maths::Basic` gives back all 53, less the workspace temporaries its basic
  code needs.

## 13. Questions and decisions

Questions 1-12 are the first draft's, with the review's corrections to their premises; 13-16
are new from the review. Ryan decided all 16 as recommended (29 Dec 2026). The options not
taken stay, for the record.

1. **How fine is the lowering switch?**
   - (a) A job's header, `maths: Maths::Basic`.
   - (b) Also a per-sub or per-block form.
   - (c) Types only.
   - (d) A third header value: basic code wherever a basic form exists, with the area kept for
     the rest.

   **Decided: (a)**, deferring (b) and (d) until a program needs them. Luminary's own split
   follows precision (section 1). The draft argued that precision is already a per-expression
   knob; that is weaker than it looked, since changing precision changes results and the header
   doesn't (section 6).
2. **In a `Basic` job, an operation with no basic form is**
   - (a) an error, E0920;
   - (b) silently interpretive.

   **Decided: (a).** The point of `Basic` is no interpreter area and no yields, and (b) would
   quietly break both.
3. **What do D×D, `dot`, `cross` and `m * v` mean?**
   - (a) The interpreter's bits, modelled exactly in `agc::interp`, within a stated bound of the
     exact result. Those bits include `VXSC`'s and `VSRn`'s rounding and the third word in
     MPAC+2, so the model carries MPAC+2 through a region, and a `let` can change a later
     `sqrt` (12.1, 7.2).
   - (b) The exact product truncated, which the interpretive code can't give.

   **Decided: (a).**
4. **Scales of `cross` and `m * v`.** This is a choice between two sound rules:
   - (a) B(a+b), checked, as the interpreter gives them: a bit or two more precision, and a check
     that stays unless the operands are under about 2/3 of their scales (as `REFSMMAT * unit(v)`
     is not always);
   - (b) B(a+b+1) and B(a+b+2), as semantics says: never overflows, at the cost of a shift and a
     bit or two on every use.

   **Decided: (a)**, and change semantics 3.1 (section 11).
5. **Interpretive `let`s in the interpreter area** (7.3):
   - (a) yes, placed by the allocator as part of the job's area, except `let`s an arm reads;
   - (b) no, all `let`s in workspaces.

   **Decided: (a).** It is Luminary's practice and costs no erasable. It needs the job switch to
   carry FIXLOC first (section 8). Linking the interpreter reserves about 937 words of fixed-fixed,
   all of bank 00 and 157 words of bank 01 (5.1).
6. **One copy of an interpretive sub for several jobs** (7.4). **Decided: not now.** Measure in
   phase 6 how much fixed memory per-context copies of interpretive code cost, then decide.
   FIXLOC is in effect a base register, so 4m's layout should leave the option open.
7. **Matrices:**
   - (a) rows as `m[i]`, and `transpose(m) * v` folded to `VXM`;
   - (b) a separate `v * m`.

   **Decided: (a)**: it reads as the maths does.
8. **Rounding.** The draft's premise, that everything truncates, was wrong: `VXSC` and `VSRn`
   already round, and the model follows the interpreter (question 3). What is left to decide:
   - (a) the interpreter's bits only, rounding where its ops round;
   - (b) also a `round(e)` intrinsic, like `saturate(e)`, lowering to `DMPR`/`ROUND`.

   **Decided: (a) now**, and (b) when a program needs it.
9. **Range analysis for vectors:**
   - (a) intervals per component, plus "x·x and dot(v,v) ≥ 0" and "unit and sin/cos in [-1, 1]";
   - (b) a norm domain, so `cross(unit(a), unit(b))` fits B1 with no check.

   **Decided: (a)**, with sound facts: `dot` and `VSQ` checked at the x+y partial sum as well as
   the total, `unit` at |v|² as well as v ≠ 0, and "≥ 0" only where the place is read once
   (`DSQ`, `VSQ`; section 3.2). The leftover checks are where Luminary shifted by hand too.
10. **Vector and matrix constants and `var` initialisers** (section 4). **Decided: yes, in
    phase 6.** Constant arithmetic (`MU * DT`) is a separate general feature, and needs a
    proposal of its own if a program needs it.
11. **Basic forms in tasks:**
    - (a) the inline ones only: `sp`, `vec<sp>`, D×S, `vec<dp>` adds, `sp` sine and cosine;
    - (b) also an inline D×D with the task's own temporaries.

    **Decided: (a).** Luminary's tasks did no more, and (b) is about 20 words a product. A task
    that writes a `vec` `var` brings section 9's torn-read rule with it.
12. **The stretch after a commit, and whether a program's jobs share one area.** This is a
    memory/time trade:
    - (a) interpretive code after a commit is an error, E0922, and each job has its own area;
    - (b) a non-yielding interpreter entry for regions: a program's interpretive jobs could
      share one area, and their slots shrink to 6 words, saving (n−1)·43 + 10n words for n jobs
      (116 for three, about 19% of the pool), and E0922 would lift. Other jobs would then wait
      up to a whole region's WCET, tens of ms, and `DANZIG` (imported code) changes.

    **Decided: (a) now**, and reconsider a per-job non-yielding option once
    phase 5 bounds region WCET.
13. **Does "precision chooses the interpreter by default" still hold, now that its cost is
    clear?** Each interpretive job costs 53 more words of the 626-word erasable pool, and the
    interpreter takes fixed-fixed, all of bank 00 and part of bank 01 (5.1).
    - (a) Keep the default (section 5.2).
    - (b) Default to basic code, with the interpreter opted into.

    **Decided: (a).** Luminary's guidance doesn't fit in basic code, and the
    report's per-job erasable (5.4) lets a developer choose `Basic` knowingly.
14. **Overflow policies on vector checks.** `VAD` and `VSU` wrap each component and set one OVFIND
    that doesn't say which (INTERP:784-850), so `continue`, `saturate` and `wrap` have no
    obvious meaning on a vector.
    - (a) Interpretive vector checks allow `Fail`, and `Continue` with each component saturated,
      which the compiler finds by testing the components on the failure path; `wrap` is an error.
    - (b) Define a substitute value for each op and policy.

    **Decided: (a).**
15. **Domain errors** (`sqrt` of a negative, `asin`/`acos` past ±1). Luminary clamps silently, or
    aborts in ways that skip `on_error` (3.2).
    - (a) Fail the check, through the compiler's own test before the op, with `saturate(e)` to
      opt in to Luminary's clamp.
    - (b) Clamp silently, as Luminary does.

    **Decided: (a).**
16. **A warning for low-precision products.** When a `dp` product's scale leaves its lsb coarser
    than the target's (as `v * dt` at B35 did in the first draft's sample, 3.3):
    - (a) a warning, naming the operand to narrow first;
    - (b) nothing.

    **Decided: (a)**: the first draft shows how easy the mistake is.

## 14. What changes in the repo

This is phase 6's work list, after approval. The diagnostic numbers are placeholders, to take
the next free codes.
- **docs/semantics.md**: 3.1, 3.4 and 5.2 per section 11, and the FINDVAC comment (l.1884).
  docs/diagnostics.md gains E0919-E0922 and the new warnings (sp arcsine accuracy, question 16).
- **docs/proposals/jobs-and-scheduler.md 5.1** and **docs/implementation-plan.md phase 6**, per
  section 11: the job-switch work, the 43-word area and 16-word slot, and phase 6's list below in
  place of FINDVAC and "VAC areas".
- **crates/syntax**: none for the operators; `mat` literals as nested vector literals.
- **crates/compiler**:
  - **the `mat` type**, which doesn't exist today (E0103): `mat<…>`, `m[i]` and `m[i][j]` as
    places, and `mat` in records and state parameters, as `vec` already is;
  - typeck rules for section 3.2's table, replacing E0004 for `vec<dp>`, D×D and D/D;
  - `normunit` and `atan2` as intrinsics (section 10);
  - vector and matrix constants;
  - the `rev` wrap for trigonometry, with the `BOV`-skip after the `dp` wrap;
  - the domain tests before `SQRT`, `ASIN` and `ACOS`, and range facts (3.2) that track
    partial sums and |v|², with `x * x` and `dot(v, v)` lowered to `DSQ` and `VSQ`;
  - interpretive regions in LIR, with branches and calls inside them (5.2, 7.3), and the
    push-down depth, E0919;
  - **analysis/yields.rs**: every op of an interpretive region is a yield (section 9), with a
    mutation test that drops one and sees the overlay verifier fail;
  - the `maths:` header (crates/compiler/src/stdlib/job.moon's `enum Maths`), E0920-E0922;
  - basic forms (section 6), their bank-00 stubs, and the `INHINT` around shared-temporary
    routines;
  - the torn-read rule for task-written vectors (section 9);
  - the report's Maths section (5.4).
- **crates/agc**: `agc::interp`, the bit-exact model with MPAC+2, rounding and OVFIND (12.1), and
  the cost table.
- **crates/harness, crates/moonshot/tests**: `Shape`'s lowering field, a larger `TEST_WORDS`, the
  generator and the differential test (12.2); the PUSHLOC-against-static-depth check and the
  34-word test (7.2); restart programs inside interpretive regions (section 8); a two-job
  interpretive program that switches mid-region; and the approximation sweeps.
- **runtime/**:
  - the interpreter imported into fixed-fixed, bank 00 and bank 01 (5.1), with FINDVAC replaced
    by the job's area, and `SQRTABRT`/`ACOSABRT` patched so they can't be reached;
  - the job switch (section 8): `CHANG2` and `INTRSM`, OVFIND in PUSHLOC's sign in
    `JOBOUT`/`JOBIN`, FIXLOC loaded by `JOBIN`, and `CHJSTART` setting PUSHLOC and FIXLOC and
    clearing OVFIND;
  - OVFIND cleared and FIXLOC/PUSHLOC set by the restart walk;
  - DMPSUB, DOTSUB, VSQSUB, SQRTSUB, VROUND, SPSIN and SPARCSIN linked on their own when only
    basic forms use them.
- **examples/vectors.moon** grows `dot`, `cross`, `unit` and `vec<dp>`. A new example,
  examples/guidance_maths.moon, is section 3.3's step and is listed in examples/README.md.

## 15. The samples, and how they were checked

Every sample was compiled with the moonshot binary at d5d2c34 (origin/toolchain), using
`moonshot report <file>`. They are in the task's notes, not the repo. 3.3's sample is compiled
with `state main () { $core::start(SERVICER); done; }` added, which a program needs.

| Sample | Today |
|---|---|
| 3.3's SERVICER step (`servicer.moon`) | 7 errors, all E0004 (`vec<dp>` `+` and `/`, `dp` times `dp`) or E0105 (`dot`, `unit`): exactly the operations this proposal adds |
| The same with each such operation as a stand-in sub of the proposed type (`servicer_standins.moon`) | **compiles**: the types, units, literals, job and states check. Its workspaces are 370 words, a stand-in's cost (7.3) |
| 6's LANDISP task (`landisp_task.moon`) | 2 errors: E0105 for `dot` and `sin` |
| The same with `dot` written out and `sin` dropped (`landisp_task_today.moon`) | **compiles**, as a task, with the narrowing `as` |
| 5.3's header (`header.moon`, with a state and a `main`) | 1 error: E0201, "a job has no field maths" |
| A `mat` state parameter | E0103: `mat` is not a type yet (section 14) |

Working them found:
- a product narrows only with `as`, which section 3.2 keeps;
- `vec<sp>` ↔ `vec<dp>` `as` already works;
- `vec<dp>` state parameters already work;
- vector `const`s and `var` initialisers don't (section 4);
- μ in m³/s² needs B43 (section 4);
- `dp / 2` is D/S, whose result is `sp`, so a halving belongs in a constant (3.3).
