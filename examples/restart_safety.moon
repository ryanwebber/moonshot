// expect: ASSRTVAL = 11
//
// Restart safety: effects and the once rule.
//
// A restart (a power transient, a parity fail, a TC trap) runs the state the job is in again,
// from the top, with the arguments it was given. Most code can run again: it only computes. Some
// can't, such as firing a jet or starting a radar read, because doing it twice isn't the same as
// doing it once. Every function has an effect that says which:
//   - `repeatable`: safe to run again. Arithmetic, intrinsics and subs built from them.
//   - `once`: must not run twice. An `@asm` instruction is `once` unless it says
//     `@asm(effect: repeatable)`, and a sub is `once` if anything it calls is.
// The compiler works out each sub's effect from what it calls.
//
// The once rule: after a `once` call, a state may only move values, do arithmetic that can't
// fail, and branch, until it reaches a checkpoint (`done` or a `goto`). Anything else could fail
// and restart the state, and the call would run again (E0402, which points at the call, at what
// follows it and at the state's entry, where a restart goes back to). So work out what the
// `goto` needs first, and make the `once` call the last thing before it. A `goto … after d` can
// come after the call: its wake time can't fail.

// The jets: a stand-in for `$imu::torque`, which isn't built yet. A plain `@asm` is `once`.
sub fire_jets(pulses: int) {
    var n: int = pulses;
    @asm CA (n);
    @asm TS (n);
}

// Pure arithmetic, so `repeatable`.
sub pulses_for(cycles: int) -> int {
    return cycles + 1;
}

state main () {
    goto burn(left: 3, total: 0);
}

// Three cycles of 4, 3 and 2 pulses. Everything that can fail comes before the jets fire...
state burn (left: int, total: int) {
    let pulses = pulses_for(cycles: left);
    let next_total = total + pulses;
    let remaining = left - 1;
    fire_jets(pulses: pulses);
    // ...and after them, only a branch and the checkpoint. Writing `left - 1` in the `goto`
    // instead would be E0402: a failed check there would fire the jets again.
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
    fire_jets(pulses: 1);
    goto coast(impulse: next_impulse, trim: next_trim) after 2cs;
}
