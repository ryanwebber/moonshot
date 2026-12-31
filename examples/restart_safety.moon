// expect: ASSRTVAL = 11
//
// Restart safety: effects and `commit`.
//
// A restart (a power transient, a parity fail, a TC trap) runs the state the job is in again,
// from the top, with the arguments it was given. Most code can run again: it only computes. Some
// can't, such as firing a jet or starting a radar read, because doing it twice isn't the same as
// doing it once. A sub says which in its signature:
//   - repeatable, the default: safe to run again. Arithmetic, intrinsics and subs built from them.
//   - `once`, written between `)` and `->`: must not run twice. A plain `@asm` is `once` too,
//     unless it says `@asm(effect: repeatable)`.
// Calling a `once` sub, or running a plain `@asm`, takes `commit`: `commit f(…)` for one call, or
// `commit { … }` around several (E0410). A sub that commits must be declared `once` (E0411).
//
// What the compiler proves: a committed action can't happen twice because of a failure in the
// program. From the action to the state's `goto` or `done`, nothing may fail: no check that can
// trip, no call that can fail (E0412, "`fire_jets` could fire twice"). So work out what can fail
// before the `commit`. Moves, comparisons, branches and arithmetic that range analysis proves
// safe can come after it, and so can a `goto wait(for: d)`: its due time, now plus `d`, can't fail.
//
// The compiler can't see inside an `@asm` block or the runtime, so the build report lists them
// as trusted, with the effect each declares: `moonshot report examples/restart_safety.moon` shows
//
//     Trusted (semantics 12.5):
//       from Luminary 099: 8 files copied (TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS, INTERRUPT_LEAD_INS, T4RUPT_PROGRAM, INTER-BANK_COMMUNICATION, FIXED-FIXED_CONSTANT_POOL, ALARM_AND_ABORT, DAPIDLER_PROGRAM, INTERPRETER), 3 adapted (pinball, t5disp, latch)
//       runtime calls, each repeatable, in mct: dispatch 140 + 60 × jobs + 67 × interpreting = 260 · EXIT, leaves · AGREE 20 · LIMIT 13 · CLOCKNOW 7 · SAVE 47 · SWRETURN 37 · OWNWORD 21, leaves 29 · CHANG1 69 + 52 × interpreting = 69 · SLEEPJOB 162 + 67 × timers + 52 × interpreting = 229 · ENDOFJOB 83 · PINJKEY 3000, leaves 127 · PINSHOW 3000 · PINNOSHW 3000 · PINSTD 158 · OPERERR 84 · CHKFAIL 60
//       @asm: 8 blocks
//         examples/restart_safety.moon:44:9 in fire_jets: CA n, TS n; once
//         <stdlib>/tests.moon:3:5 in $tests::exit_with: CAE value, XCH ASSRTVAL, TC EXIT; repeatable
//         <stdlib>/dsky.moon:65:5 in $dsky::standard: CA number, TS PINARG, CA found, TC PINSTD, TS found; repeatable
//         <stdlib>/dsky.moon:76:5 in $dsky::oper_err: CA zero, TC OPERERR; repeatable
//         <stdlib>/pinball.moon:18:5 in $pinball::next: CA key, TC PINJKEY, TS key, CA PINARG, TS number; repeatable
//         <stdlib>/pinball.moon:31:9 in $pinball::show: CA zero, TC PINSHOW; repeatable
//         <stdlib>/pinball.moon:34:9 in $pinball::show: CA zero, TC PINNOSHW; repeatable
//         <stdlib>/waits.moon:8:5 in wait: DCA due, TC SLEEPJOB; repeatable
//       ranges: 1 TS skip pruned (Fits)
//
// The examples test checks this report is still what the compiler says.

// The jets: a stand-in for `$imu::torque`, which isn't built yet.
sub fire_jets(pulses: int) once {
    var n: int = pulses;
    commit {
        @asm CA (n);
        @asm TS (n);
    }
}

sub pulses_for(cycles: int) -> int {
    return cycles + 1;
}

state main () {
    goto burn(left: 3, total: 0);
}

// Three cycles of 4, 3 and 2 pulses. Everything that can fail comes before the jets fire.
state burn (left: int, total: int) {
    let pulses = pulses_for(cycles: left);
    let next_total = total + pulses;
    let remaining = left - 1;
    commit fire_jets(pulses: pulses);
    if remaining > 0 {
        goto burn(left: remaining, total: next_total);
    }
    goto coast(impulse: next_total, trim: 1);
}

// Two trim pulses, a cycle apart. A restart runs the trim it was on again, so each fires once.
state coast (impulse: int, trim: int) {
    if trim > 2 {
        $tests::exit_with(value: impulse);
        done;
    }
    let next_impulse = impulse + 1;
    let next_trim = trim + 1;
    commit fire_jets(pulses: 1);
    goto wait(for: 2cs) then goto coast(impulse: next_impulse, trim: next_trim);
}
