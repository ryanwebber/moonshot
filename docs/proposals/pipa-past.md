# Proposal: `Reading.past`, a PIPA read's time inside its centisecond

Status: **approved (2 Jan 2027)** by the toolchain coordinator's review (t:10e14, m_zoq1hds9le), step 10e14. It amends `$pipa::read` from [hardware.md](hardware.md) §1.

**Headline: `Reading` gains one field, `past: sp<B0, cs>`, the time from `at`'s clock tick to the read.**

```moonshot
type Reading = { x: int, y: int, z: int, at: time, past: sp<B0, cs> };

let r = $pipa::read();
// The counters were read at r.at + r.past: past is in 0.0cs .. 0.96875cs, in 32nds of a cs.
```

## Why

`at` is the mission clock (TIME2/TIME1), which steps once a cs. A job's read lands anywhere in the
cs after its tick, so a navigator that takes
`b.at - a.at` as the time between two readings is off by up to a cs a pass. At descent's
1700 m/s that is metres of position, and a velocity error a·δ that integrates. `example::descent`
navigated 6 to 33 m wrong depending only on code layout. With `past` (and finer Position and dt
types in the example) it ends 30.1-30.8 m up across the same twelve layouts.

## How

Under one INHINT, `read` reads, in order: PIPAX, PIPAY and PIPAZ; TIME2/TIME1 (the first clock
value); channel 4, LOSCALAR, through a new runtime routine `READSCAL`; and TIME2/TIME1 again (the
second). The scaler counts at 3200 Hz, 32 counts a cs, and TIME1 steps when its low five bits
reach 020 octal, so when the two clock values agree the scaler was read in their cs and
`past = ((scaler − 16) mod 32) / 32 cs`, with `at` that value.

When they differ, TIME1 stepped between the two clock reads, and the scaler may have been read on
either side of the step, so `read` doesn't use it. The counters came before the step, by at most
the sequence's length (about 30 MCT, a little over a scaler count): `at` is the first value and
`past` is 31/32 cs, the last scaler count before the step, within one count (27 MCT) of the
truth. A harness test (crates/harness/tests/pipa_time.rs) runs the sequence at known cycles on
both sides of TIME1 steps, and through a step between the two clock reads, against yaAGC's timers.

Cost: one word more in a `Reading`, and a few dozen MCT a read (6 for READSCAL, the rest the second
clock read and the arithmetic). A navigator reads once a pass, so it is negligible in 10c18's
SERVICER budget.

`past` is a field, not a finer `at`, because `time` is a cs count everywhere else (waits, tasks,
the downlist) and a program that doesn't care (servicer, p66) ignores it. A program that
differences readings adds `b.past − a.past` (a signed `sp<B1, cs>`) to `b.at − a.at`.

## Left out

- A task-context read (a read at a known moment from a T3 task) would remove the latency at its
  source, but a task can't write the 3+2+1-word Reading (E0919) and its `@asm` can't RELINT
  (E0909). `past` measures the latency instead, which is enough.
