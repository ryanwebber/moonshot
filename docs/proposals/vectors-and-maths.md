# Proposal: vectors and guidance maths, on Luminary's interpreter and beside it

Status: **draft for review (29 Dec 2026)**, design step 5d of the toolchain effort. Phases 5
(timing) and 6 (the interpreter) build on it. It refines semantics 3.1, 3.4 and 5.2, and corrects
two scales in 3.1 (section 11). None of that is edited until Ryan approves. Section 13 lists the
questions for him.

**Headline: the types choose the maths, and a job's header chooses its code.**
- A value's precision decides how it is computed. `sp` and `vec<sp>` work is basic code
  everywhere. `dp` products, `vec<dp>`, `mat` and the maths functions go through Luminary's
  interpreter by default.
- A job whose header says `maths: Maths::Basic` gets basic code for every operation that has a
  basic form. That is faster and larger. An operation with no basic form is then an error, so
  that job needs no interpreter area.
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
11. Corrections to semantics
12. Testing, the model and the cost table
13. Open questions for Ryan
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
4. **Both lowerings give the same bits**: the basic forms call the interpreter's own arithmetic
   subroutines, and the differential test holds them to that (sections 6 and 12).
5. **The compiler measures the push-down list.** An expression deeper than the job's area is an
   error that says where to split. A `let` an interpretive region uses lives in the job's
   interpreter area when there's room, and costs no erasable (section 7).
6. **Restarts need nothing new.** The interpreter area is dead at every save, so a GOJAM mid-expression
   resumes the job at its state's entry and recomputes (section 8).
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
| `v * s`, `s * v` (s a `dp` or `sp`) | `vec<dp<B(a+b)>>`, units multiply | `VXSC` | no: a product at B(a+b) can't overflow |
| `v / s` | `vec<dp>`, scale from context, as scalar quotients (semantics 3.1); B(a−b) without | `V/SC` | the division guard |
| D `*` D | `dp<B(a+b)>` | `DMP` | no |
| D `/` D | `dp`, scale from context | `DDV`, `BDDV` | the division guard; DVOVF saturates and sets OVFIND (INTERP:1824-1829) |
| `dot(a, b)` | `dp<B(a+b)>`, units multiply | `DOT` | overflow: three products summed |
| `cross(a, b)` | `vec<dp<B(a+b)>>` | `VXV` | overflow: each component is a difference of two products (INTERP:1267-1317) |
| `m * v` | `vec<dp<B(a+b)>>` | `MXV` | overflow: three `DOT`s (INTERP:1150-1189) |
| `transpose(m) * v` | the same | `VXM`, with no data moved | the same |
| `transpose(m)` alone | `mat`, same scale | an 18-word move | no |
| `abs(v)` (length) | `dp<Bk>`, same unit | `ABVAL` | overflow: the length is up to √3 times the largest component |
| `unit(v)` | `vec<dp<B1>>`, dimensionless | `UNIT` | a zero (or too small) vector overflows (INTERP:2214, 2227) |
| `sqrt(x)` | `dp<Bk>` from `dp<B2k>`. An odd scale is shifted by one first. Units take their square root, and must have one. | `SQRT` | negative argument: Luminary's 1302 abort (INTERP:2542-2544) becomes a failed check |
| `sin(x)`, `cos(x)` on `dp` | `dp<B1>`, dimensionless. x must be in `rev`. | `SIN`, `COS` | no |
| `asin(x)`, `acos(x)` on `dp` | `dp<B0, rev>`. x is dimensionless. | `ASIN`, `ACOS` | \|x\| > 1: Luminary's 1301, which returns 0 (INTERP:2810-2813), becomes a failed check |
| `sin`, `cos` on `sp` | `sp<B0>` | basic `SPSIN`/`SPCOS` (section 6) | no |
| `asin`, `acos` on `sp` | `sp<B-1, rev>` | basic `SPARCSIN` (section 6) | \|x\| > 1 |
| `x as T`, `v as vec<…>` | `T` | `SL`, `SR`, `VSL`, `VSR`, or a load in the other precision | a narrowing shift that can overflow |

What the developer says, and where:
- **Products need no annotation.** Their result is B(a+b), which never loses bits. A product
  assigned to a wider place widens implicitly, as `sp` products do today. Narrowing needs
  `as`, which is a visible shift and a visible check.
- **Quotients take their scale from context**, as today. That is how Luminary chose them
  (`PDDL DDV PGUIDE SHIFT11`, SRV:1059).
- **`unit` is always B1**, so its components fit even when they are ±1. The type says what the
  value is, a true unit vector; B1 is only how it is held.
- **Trigonometry is in revolutions.** A `rev` value at any scale goes to `sin` and is wrapped to
  the op's scale, B0 for `SIN` and B-1 for `SPSIN`. The wrap is exact, since the function is
  periodic and a revolution is a power of two. `rad` and `deg` aren't binary-periodic, so they
  are a unit error, with help to convert the literal or the constant to `rev`.

Range analysis gives each component an interval. It learns three things that make most checks
go away:
- `x * x` and `dot(v, v)` of the same place are ≥ 0, so a `sqrt` of either has no check;
- `unit(v)`'s components are in [-1, 1];
- `sin` and `cos` results are in [-1, 1].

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
type Alt  = dp<B24, m>;             // HCALC (SRV:826)
type Rate = dp<B7, m/cs>;           // HDOTDISP (SRV:1077)

const MU_MOON: dp<B29, m3/cs2> = 490_280_000.0m3/cs2;
const LAND_RADIUS: Alt = 1_738_090.0m;

// Half of gravity times the step: -mu dt / (2 |r|^2) along r (MUNGRAV).
sub half_g_dt(r: Pos, dt: Dt) -> Vel {
    let k: dp<B7, m/cs> = MU_MOON * dt / dot(r, r) / 2;    // B57 m3/cs over B48 m2, scale from k's type
    return -(unit(r) * k) as Vel;                          // B1 times B7 is B8; as Vel shifts left 1
}

job SERVICER (priority: 20) {
    state start () {
        goto cycle(r: [1_738_090.0m, 0.0m, 15_000.0m], v: [0.0m/cs, -16.0m/cs, -0.25m/cs],
            gdt2: [0.0m/cs, 0.0m/cs, 0.0m/cs]);
    }

    state cycle (r: Pos, v: Vel, gdt2: Vel) {
        let dv: Vel = [0.0m/cs, 0.0078125m/cs, 0.0m/cs]; // from the PIPAs, in the real thing
        let dt: Dt = 200cs;

        // r1 = r + (v + dv/2 + gdt/2) dt: B7 times B28 is B35, as Pos shifts right 11.
        let r1 = r + ((v + dv / 2 + gdt2) * dt) as Pos;
        let g1 = half_g_dt(r: r1, dt: dt);
        let v1 = v + dv + gdt2 + g1;

        let h: Alt = abs(r1) - LAND_RADIUS;
        let hdot = dot(unit(r1), v1) as Rate;            // B1 times B7 is B8; as Rate shifts left 1
        goto wait(for: 2s) then goto cycle(r: r1, v: v1, gdt2: g1);
    }
}
```

The `r1` line is one interpretive region, and its push-down depth is 0. The compiler loads `dv`,
shifts it right one (`VSR1`), adds `v` and `gdt2`, multiplies by `dt` (`VXSC`), shifts right 11
and adds `r`, all in MPAC. That is 7 ops and about 6 words (*inferred*). Luminary did the same
step in 18 words of push-down (SRV:1055-1059), because it divided by `SHIFT11` with `DDV` where
`as` gives a shift.

## 4. Literals, constants and conversions

- **Literals are exact, as now** (kb: moonshot-literals-must-be-exact-opts-in), and `~` opts in
  to rounding. A vector literal puts its unit on each component. Working the samples turned up
  two things:
  - The moon's μ is 4.9028×10¹² m³/s², which needs B43 in `m3/s2`. In `m3/cs2` it is
    4.9028×10⁸, which fits B29, close to Luminary's own −MUDTMUN at B-38 with Δt folded in
    (CONTROLLED_CONSTANTS.agc:272).
  - A rate like 0.2 m/cs is not exact at B7; that is the literal rule working.
- **Vector and matrix constants are new.** Today a `const` or a module-level `var`'s first
  value can't be a vector literal (E0125). Guidance needs both: the landing site (`LAND`), zero
  vectors (`ZEROVECS`, LLGE:464), and identity for CG at P63 entry (THE_LUNAR_LANDING.agc:104-109).
  Phase 6 allows a vector or matrix literal of literals and constants in both places.
- **`as`** between `vec<sp>` and `vec<dp>` already works (checked in the samples, section 15). On
  `vec<dp>` and `mat` it lowers to `VSL n`/`VSR n` (or `SL`/`SR` for a scalar), checked when it
  narrows. Changing precision is a load in the other mode (`VLOAD` of a `vec<sp>` is `SLOAD`
  three times in practice, *inferred*; phase 6 picks the cheapest).
- **Constant arithmetic is out of scope.** `const MUDT = MU_MOON * 200cs` would be E0125 today. It
  is a general feature, not a maths one. Luminary's pre-folded constants (−MUDTMUN) suggest
  programs will want it; question 10.

## 5. Interpretive or basic code

### 5.1 The trade

| | Interpretive | Basic |
|---|---|---|
| Code per op | 1 to 1.5 words: half an op-pair word plus an address word, or none for a push-down operand (INTERP:100-131) | 4 to 6 words for a `dp` add; about 15 for a `dot` calling DOTSUB; about 60 inline (*inferred*) |
| Time per op | 50 to 60 MCT of fetch and decode (0.6-0.7 ms), plus the arithmetic: `DAD` about 12, `DOT` about 210, `VXV` about 370 MCT (*inferred*) | the arithmetic alone: DMPSUB is 49 MCT (INTERP:912) |
| Fixed cost | the interpreter: about 2,080 words, about 937 of them in fixed-fixed (*inferred*), plus 44 words of erasable per job slot that reaches it | none |
| Yields | at every op (`DANZIG`, INTERP:90-91) | only at state entries and loop heads |

The memory trade favours the interpreter as soon as a program has more than about 200
interpretive ops (*inferred*, about 10 words saved per op). That is far less than guidance
needs. The time trade favours basic code most for cheap ops: a `DAD` is about five times slower
interpreted, a `DOT` only about 1.3 times.

**The interpreter's ~937 words of fixed-fixed** are a large share of the 2,048 words of fixed-fixed
memory, and they need it. The interpreter dispatches from fixed-fixed and switches `FBANK`
itself (INTERP:290, 281-282). They don't fit beside today's runtime: memory.md (ae08f12, 3.1 and
its question 8) counts about 2,250 words wanted against 2,048, and plans to move rarely called
runtime code (select, the abort path, restart-only scheduler parts) out of fixed-fixed behind
stubs until 937 words are free, with a harness test that keeps them free.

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
erasable. The compiler forms regions; that is code layout, not a policy.

### 5.3 A job's header can choose basic code

```moonshot
enum Maths { Interpreter, Basic }       // stdlib/job.moon, beside OnError

job THROTTLE (priority: 30, maths: Maths::Basic) { … }
```

- `Maths::Interpreter`, the default, is section 5.2.
- `Maths::Basic` lowers every operation that has a basic form (section 6) to it. An operation
  with none is an error, E0920, which names the operation and the job. Such a job reaches no
  interpretive code, so its slot needs no 44-word interpreter area (jobs-and-scheduler 4.2). And
  if no job does, the program links no interpreter at all.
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
    servicer.moon:31:18  7 ops, push-down 0 of 34
    servicer.moon:16:27  9 ops, push-down 6 of 34, 1 let in the area (6 words)
  …
  interpreter: linked, 2080 words (937 in fixed-fixed)
```

The figures above are illustrative. Section 12's cost table gives the real ones.

## 6. Basic forms, and which contexts may use them

Which operations have a basic form, and where each one may run:

| Operation | Basic form | Uses | Jobs (`Basic`) | Interrupt code |
|---|---|---|---|---|
| `sp`, `vec<sp>`, D±D, D×S, D/S | inline, as today | A, L, workspace | yes | yes |
| `dot`, `cross` on `vec<sp>` | inline `MP` and adds | A, L | yes | yes |
| D `*` D, `v * s` on `vec<dp>` | `DMPSUB`, 49 MCT (INTERP:912-937) | MPAC, ADDRWD | yes | **no** |
| `dot`, `m * v`, `transpose(m) * v` | `DOTSUB` (INTERP:966-1002) | MPAC, BUF, DOTINC | yes | no |
| `cross` on `vec<dp>` | six `DMPSUB`s and `DAS` | MPAC | yes | no |
| `vec<dp>` `±`, `-`, `as` | inline `DCA`/`DAS`/shifts | A, L | yes | yes |
| `sin`, `cos` on `sp` | `SPSIN`/`SPCOS` (SINGLE_PRECISION_SUBROUTINES.agc:39-70) | TEMK, SQ | yes, under `INHINT` | yes |
| `asin`, `acos` on `sp` | `SPARCSIN` (FINDCDUW_-_GUIDAP_INTERFACE.agc:627-640), "±5 BITS" | SR, TEM1 | yes, under `INHINT` | phase 6 checks TEM1 |
| D `/` D, `sqrt`, `unit`, `abs(v)`, `dp` trigonometry | **none** | | E0920 | E0921 |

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

**The basic forms use the interpreter's own routines**, `DMPSUB` and `DOTSUB`. So a `Maths::Basic`
job gets the same bits as an interpretive one (section 12). These routines are part of the
interpreter's code, so a program whose jobs are all `Basic` still links about 150 words of it
(*inferred*), not the whole interpreter.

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

Each job slot that reaches interpretive code has a 44-word interpreter area (jobs-and-scheduler
4.2 and 5.1). The restart walk points FIXLOC and PUSHLOC at it, in place of FINDVAC.
- Words 0-33 are the push-down list and the region's temporaries.
- Words 34-42 are the interpreter's: LVSQUARE and LV (34D-37D), X1 and X2 (38D, 39D), S1 and S2
  (40D, 41D), and QPRET (42D) (ERASABLE_ASSIGNMENTS.agc:153-159).
- Word 43 is spare. Luminary used it for the VAC area's use flag, and the slot has no need of it.

Nothing in the area survives a save: the job resumes at its state's entry (jobs-and-scheduler
4.2). The area does survive a job switch, since each slot has its own and the core set keeps
PUSHLOC (EXECUTIVE.agc:247-271).

The area is the job's, not the program's. Phase 4b's memory.md (ae08f12, 4.5) shrinks the slot of
a compiled job to 6 words and gives each job its slot size through JOBTAB. A job that reaches
interpretive code keeps the full 12-word core set as well as its area: it can be switched out
in the middle of a region, with its value in MPAC and MODE, and the executive must save them
(EXECUTIVE.agc:247-271). Two jobs of one program cannot share an area either: the interpreter
can switch jobs between any two ops, at DANZIG (`CCS NEWJOB` / `TCF CHANG2`, INTERPRETER.agc:90-91),
so another job can run in the middle of a region and enter interpretive code of its own. Only
jobs that can never be live together, those in different programs (jobs-and-scheduler 2.4), may
overlay their areas, for the same reason they may overlay their slots. Making regions that never
yield, so a program could share one area, would need a non-yielding interpreter entry; question
12 recommends against it. The interrupt context has its own area, and its own copy of any shared
code (7.4).

### 7.2 The depth check

- A push costs the width of MPAC's value: 2 words for a `dp`, 3 for a triple, 6 for a vector
  (INTERP:232-262). A pop, an omitted address, frees it.
- The compiler evaluates each expression with the left operand in MPAC. It pushes only when the
  right operand is itself an expression, not a place it can address.
- To push less, it swaps the operands of a commutative op, and uses the reversed ops, `BDSU`,
  `BVSU` and `BDDV`, when the left operand is the simple one (Sethi–Ullman). It never
  reassociates: `(a + b) + c` overflowing at `a + b` is a check that must stay where the
  developer wrote it.
- An expression's **depth** is the most words pushed at once. Its limit is 34 minus the words the
  region's `let`s take in the area (7.3).
- **Too deep is an error, E0919**, at the expression. It says how deep it is, what fits, and which
  subexpression to split out with a `let` to fit:

  ```
  error[E0919]: this expression needs 40 words of push-down; 34 fit in GUIDANCE's interpreter area
    --> guide.moon:52:17
     |
  52 |     let a = cross(cross(r, v), cross(u, w)) + cross(cross(r, w), cross(u, v)) * k;
     |                                               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 24 words deep
     = help: split it out with a `let` above
  ```

- The depth is reported per region (5.4). Phase 6's checkpoint G names this error.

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

The compiler packs the region's `let`s into the area by lifetime, in a single pass. Basic code
reaches the area only through `INDEX FIXLOC`, about one more word per access, so a `let` that basic
code reads more often than interpretive code stays in the workspace.

**This is phase 4b's business too.** The interpreter area is one more overlay region whose
lifetime is "between two saves of one job". This proposal assumes, and docs/proposals/memory.md
(phase 4b, ae08f12) agrees:
1. each job that reaches interpretive code has an area of its own, live across its yields, and a
   12-word core set (7.1), overlaid only with jobs of other programs;
2. nothing in it is live across a save;
3. the compiler may place interpretive temporaries at FIXLOC-relative offsets in it;
4. `vec` and `mat` values outside it are ordinary erasable, overlaid like any other.

The stand-in sample (section 15) shows what is at stake. With each operation a sub, its
parameters get a workspace of their own, and SERVICER's workspaces come to 393 of the program's
626 words of erasable. The interpretive form keeps those values in MPAC and the push-down list
instead.

### 7.4 One copy of interpretive code for several jobs

FIXLOC-relative addressing makes interpretive code independent of which job runs it. An
interpretive sub whose operands are all in the interpreter area, in its parameters, or read-only
could have **one copy for all the jobs that reach it**, instead of one per context. That would
save fixed memory. It needs parameters passed in the area, and it changes semantics 5.1's
copy-per-context rule. Question 6 recommends measuring it in phase 6 before deciding.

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

What the restart model needs: **nothing new**, beyond the walk setting FIXLOC/PUSHLOC (which
jobs-and-scheduler 5.1 has) and clearing OVFIND. Section 6.4's effects don't change either.
Interpretive maths is pure. An interpretive region calling a `once` sub through `RTB` is the same
as a basic call.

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
first committed action and the save (jobs-and-scheduler 2.4), and the interpreter yields at every
op. So an interpretive operation there is an error, **E0922**, with the commit and the operation
as its labels. The fixes are:
- move the maths before the commit;
- `goto` a state that does it;
- use the basic form, when there is one: the help names it, and `Maths::Basic` gives it.

A non-yielding interpreter entry, one that reads NEWJOB without switching, would lift the rule. It
would also make the Night Watchman's view of the job wrong, and change imported code. Question 12
recommends not doing it.

**Yields mid-state.** Every interpretive op is a yield, where today only state entries and loop
heads are. A reader of another job's `var` already sees the published value change at any yield,
so nothing new is torn. Phase 5's response-time analysis gains a finer pre-emption grain (12.3).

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

**Runtime, imported code:**
- the interpreter (runtime/luminary, "imported nearly whole", jobs-and-scheduler 5.1);
- the basic routines: DMPSUB, DOTSUB, SPSIN/SPCOS, SPARCSIN.

The compiler knows their entry points, encoding, scales and costs, as it knows the instruction
set's. **This is where the AGC bends the principle.** The interpreter is a runtime library, but
it is the AGC's second instruction set. Its depth, cost and scale rules are things the compiler
must check, so the compiler can't treat it as an opaque library.

**Stdlib, moon code over the intrinsics:**
- helpers Luminary had as subroutines: `normunit` (NORMUNIT, unit with a normalising shift for
  precision, RTB_OP_CODES.agc), `atan2`, `vdef`-style vector building, and frame builders (a
  rotation from three unit rows, as CGCALC).

They're ordinary subs, and a program that wants another precision or algorithm writes its own.

**Program code, never the compiler's or stdlib's:** gravity, average-G, the guidance equations,
the TTF cubic and its root solver, the radar weights. That is semantics principle 7 (kb:
moonshot-language-design-lives-in-docs): the flight software's maths is the program's.

**Not in the compiler, deliberately:**
- automatic choice of lowering by budget (5.3);
- reassociating expressions to save push-down (7.2);
- a default rounding mode: products and quotients truncate, as `DMP` and `DDV` do, and rounding
  (`DMPR`, `ROUND`) is question 8.

## 11. Corrections to semantics

These are proposed and not edited. They wait for approval, and phases 4b and 4e don't touch these
sections.

1. **3.1, `cross(a, b)`**: "B(a+b+1): two products differenced" should read **B(a+b), checked**.
   The interpreter's `VXV` adds no shift and sets OVFIND on overflow (INTERP:1267-1317).
2. **3.1, `m * v`**: "at B(a+b), plus 2 for `m * v` (three terms summed)" should read **B(a+b),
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

## 12. Testing, the model and the cost table

### 12.1 The meaning, and the model

`crates/agc/src/arith/fixed.rs` gives exact meanings: results truncated toward zero, and a
Fault where a check fails. `machine.rs` models the instructions bit for bit. The
interpretive ops don't fit the exact model:
- `DMP` forms its product with DMPSUB, which drops the lowest partial product, so the bits are
  not the exact product truncated (*inferred* from INTERP:912-937; phase 6 confirms).
- `SIN`, `COS`, `ASIN`, `ACOS` and `SQRT` are polynomial and iterative approximations (POLY,
  INTERP:1031-1070; INTERP:2644-2710).

**Recommendation (question 3): the interpreter's bits are the meaning.** A new module,
`agc::interp`, ports each op from INTERPRETER.agc: DMPSUB, DOTSUB, VXV, UNIT, DDV with its
normalisation, SQRT and POLY with Luminary's coefficients. `fixed.rs` keeps the exact meaning,
and the tests bound the difference: at most 1 ulp for `DMP`, as measured for the rest. The basic
forms call the same routines (section 6), so `Maths::Basic` and `Maths::Interpreter` give the
same bits. Switching a job's header never changes a result.

### 12.2 The differential test

`harness::generate` (crates/harness/src/generate.rs) gains these, each in both lowerings:
- `vec<dp>`, `mat`, D×D and D/D expressions;
- `dot`, `cross`, `unit`, `abs` and `transpose(m) * v`;
- `sqrt` and the trigonometry;
- narrowing `as` and `saturate` on them.

crates/moonshot/tests/differential.rs runs each on yaAGC and compares it with `agc::interp`:
- bit for bit;
- every check failing exactly where the model faults;
- the two lowerings' results equal.

The approximations also get a sweep of each op on yaAGC over its whole input range, against f64.
It records the error bound, for example SPARCSIN's "±5 BITS"
(FINDCDUW_-_GUIDAP_INTERFACE.agc:627-630). Each bound is a documented fact of the op, in the
report's trusted list.

### 12.3 The cost table, and phase 5

Semantics 12.1 already says every interpreter op has a cost measured once and kept in a table.
Concretely:
- **A row per op and addressing mode**: direct, indexed, push-down (address omitted), VAC-relative
  and general erasable. Each row gives the op's words and its worst-case MCT, including
  `DANZIG`'s dispatch. The dispatch differs for the first and second op of a pair, about 24 and
  11 MCT (*inferred*), so the row keeps both.
- **Measured on yaAGC** with the patched build's breakpoints (kb:
  yaagc-paced-to-real-time-debugger-lacks). Data-dependent ops (DDV's normalisation loop
  BUFNORM, INTERP:1896-1905; SQRT; UNIT) are measured at the bound of their loop, which comes from
  reading the code.
- **Checked into crates/agc** as data, listed in the report as trusted facts (semantics 12.5). Every
  test run checks that each measured region cost is at most the static one.
- **The basic forms** are costed as basic code already is, by instruction, plus DMPSUB's measured
  49 MCT.

Phase 5 then needs four things from this proposal:
- **Region WCET** is the sum of its ops' rows, plus `TC INTPRET` and `EXIT`.
- **Pre-emption grain.** A region is pre-emptible at every op. A higher-priority job waits at most
  one op, the longest being `UNIT` at about 800 MCT (*inferred*).
- **Blocking.** The interpreter runs with interrupts on. Only `INHINT`-wrapped basic calls
  (`SPSIN`) and saves of vector parameters add blocking time.
- **Capacity.** Each slot with an interpreter area is 44 words of erasable. `Maths::Basic` gives
  them back.

## 13. Open questions for Ryan

1. **How fine is the lowering switch?**
   - (a) A job's header, `maths: Maths::Basic`.
   - (b) Also a per-sub or per-block form.
   - (c) Types only.

   **Recommend (a).** Precision already gives a per-expression knob, and Luminary's own split
   follows precision (section 1). Add (b) when a program needs it.
2. **In a `Basic` job, an operation with no basic form is**
   - (a) an error, E0920;
   - (b) silently interpretive.

   **Recommend (a).** The point of `Basic` is no interpreter area and no yields, and (b) would
   quietly break both.
3. **What do D×D, `dot`, `cross` and `m * v` mean?**
   - (a) The interpreter's bits, modelled exactly in `agc::interp`, within a stated bound of the
     exact result.
   - (b) The exact product truncated, which the interpretive code can't give.

   **Recommend (a).**
4. **Scales of `cross` and `m * v`:**
   - (a) B(a+b), checked, as the interpreter gives them;
   - (b) B(a+b+1) and B(a+b+2), as semantics says, at the cost of a shift and lost precision on
     every use.

   **Recommend (a)**, and fix semantics 3.1 (section 11).
5. **Interpretive `let`s in the interpreter area** (7.3):
   - (a) yes, placed by phase 4b's allocator as an overlay region;
   - (b) no, all `let`s in workspaces.

   **Recommend (a).** It is Luminary's practice and costs no erasable. It depends on 4b's memory
   proposal, and 4b's banking must also count on about 937 words of fixed-fixed for the
   interpreter (5.1).
6. **One copy of an interpretive sub for several jobs** (7.4). **Recommend: not now.** Measure in
   phase 6 how much fixed memory per-context copies of interpretive code cost, then decide.
7. **Matrices:**
   - (a) rows as `m[i]`, and `transpose(m) * v` folded to `VXM`;
   - (b) a separate `v * m`.

   **Recommend (a)**: it reads as the maths does.
8. **Rounding** (`DMPR`, `ROUND`, Luminary's `SLR`/`SRR`). **Recommend: not now.** Truncation
   everywhere matches the model. Add a `round(e)` intrinsic like `saturate(e)` when a program
   needs it.
9. **Range analysis for vectors:**
   - (a) intervals per component, plus "x·x and dot(v,v) ≥ 0" and "unit and sin/cos in [-1, 1]";
   - (b) a norm domain, so `cross(unit(a), unit(b))` fits B1 with no check.

   **Recommend (a).** It is predictable, and the leftover checks are where Luminary shifted by
   hand too.
10. **Vector and matrix constants and `var` initialisers** (section 4). **Recommend: yes, in
    phase 6.** Constant arithmetic (`MU * DT`) is a separate general feature; recommend a
    proposal of its own if a program needs it.
11. **Basic forms in tasks:**
    - (a) the inline ones only: `sp`, `vec<sp>`, D×S, `vec<dp>` adds, `sp` sine and cosine;
    - (b) also an inline D×D with the task's own temporaries.

    **Recommend (a).** Luminary's tasks did no more, and (b) is about 20 words a product.
12. **The stretch after a commit** (section 9):
    - (a) interpretive code there is an error, E0922;
    - (b) a non-yielding interpreter entry.

    **Recommend (a)**: (b) changes imported code and the Night Watchman's view of the job.

## 14. What changes in the repo

This is phase 6's work list, after approval. The diagnostic numbers are placeholders, to take
the next free codes.
- **docs/semantics.md**: 3.1, 3.4 and 5.2 per section 11. docs/diagnostics.md gains E0919-E0922.
- **crates/syntax**: none for the operators; `mat` literals as nested vector literals.
- **crates/compiler**:
  - typeck rules for section 3.2's table, replacing E0004 for `vec<dp>`, D×D and D/D;
  - vector and matrix constants;
  - the `rev` wrap for trigonometry;
  - range facts (3.2);
  - interpretive regions in LIR, and the push-down depth, E0919;
  - the `maths:` header (stdlib/job.moon's `enum Maths`), E0920-E0922;
  - basic forms (section 6) and the `INHINT` around shared-temporary routines;
  - the report's Maths section.
- **crates/agc**: `agc::interp`, the bit-exact model, and the cost table.
- **crates/harness, crates/moonshot/tests**: the generator and the differential test (12.2),
  restart programs inside interpretive regions (section 8), and the approximation sweeps.
- **runtime/**:
  - the interpreter imported, with FINDVAC replaced by the slot's area;
  - OVFIND cleared by the restart walk;
  - DMPSUB, DOTSUB, SPSIN and SPARCSIN linked on their own when only basic forms use them.
- **examples/vectors.moon** grows `dot`, `cross`, `unit` and `vec<dp>`. A new example,
  examples/guidance_maths.moon, is section 3.3's step and is listed in examples/README.md.

## 15. The samples, and how they were checked

Every sample was compiled with the moonshot binary at d5d2c34 (origin/toolchain), using
`moonshot report <file>`. They are in the task's notes, not the repo.

| Sample | Today |
|---|---|
| 3.3's SERVICER step (`servicer.moon`) | 7 errors, all E0004 (`vec<dp>` `+` and `/`, `dp` times `dp`) or E0105 (`dot`, `unit`): exactly the operations this proposal adds |
| The same with each such operation as a stand-in sub of the proposed type (`servicer_standins.moon`) | **compiles**: the types, units, literals, job and states check. Its workspaces are 393 words (7.3) |
| 6's LANDISP task (`landisp_task.moon`) | 2 errors: E0105 for `dot` and `sin` |
| The same with `dot` written out and `sin` dropped (`landisp_task_today.moon`) | **compiles**, as a task, with the narrowing `as` |
| 5.3's header (`header.moon`, with a state and a `main`) | 1 error: E0201, "a job has no field maths" |

Working them found:
- a product narrows only with `as`, which section 3.2 keeps;
- `vec<sp>` ↔ `vec<dp>` `as` already works;
- `vec<dp>` state parameters already work;
- vector `const`s and `var` initialisers don't (section 4);
- μ in m³/s² needs B43 (section 4).
