// expect: ASSRTVAL = 11
//
// Restart safety: effects and the once rule.
//
// A restart (a power transient, a parity fail, a TC trap) sends the AGC back to the state's last
// checkpoint, and the code since then runs again. Most code can: it only computes. Some can't,
// such as firing a jet or starting a radar read, because doing it twice isn't the same as doing
// it once. Every function has an effect that says which:
//   - `repeatable`: safe to run again. Arithmetic, intrinsics and subs built from them.
//   - `once`: must not run twice. An `@asm` instruction is `once` unless it says
//     `@asm(effect: repeatable)`, and a sub is `once` if anything it calls is.
// The compiler works out each sub's effect from what it calls.
//
// The once rule: after a `once` call, a state may only move values, do arithmetic that can't
// fail, and branch, until it reaches a checkpoint (`done`, a `goto` or a `yield`). Anything else
// could fail and restart the state, and the call would run again (E0402, which points at the
// call, at what follows it and at where a restart goes back to). So work out what the checkpoint
// needs first, and make the `once` call the last thing before it. A state's initialisers run again
// on a restart too, so they may call only `repeatable` functions (E0404).

// The jets: a stand-in for `$imu::torque`, which isn't built yet. A plain `@asm` is `once`.
sub fire_jets(pulses: int) {
    var n: int = pulses;
    @asm CA (n);
    @asm TS (n);
}

// Pure arithmetic, so `repeatable`, and an initialiser may call it.
sub pulses_for(cycles: int) -> int {
    return cycles + 1;
}

state main () [] {
    goto burn(cycles: 3, impulse: 0);
}

// Three cycles of 4, 3 and 2 pulses. Each cycle is a fresh entry: the initialisers make its values
// from the `goto`'s arguments.
state burn (cycles: int, impulse: int) [
    left: int = cycles,
    pulses: int = pulses_for(cycles: cycles),
    total: int = impulse,
] {
    // Everything that can fail comes before the jets fire...
    let next_total = total + pulses;
    let remaining = left - 1;
    fire_jets(pulses: pulses);
    // ...and after them, only a branch, a move and the checkpoint. Writing `left - 1` in the
    // `goto` instead would be E0402: a failed check there would fire the jets again.
    if remaining > 0 {
        goto burn(cycles: remaining, impulse: next_total);
    }
    goto coast(impulse: next_total);
}

// Two trim pulses, a cycle apart. A `yield` is a checkpoint too: it commits what the state has
// made, and a restart after it comes back to the `yield`, not the state's entry, so the trim
// before it isn't fired again.
state coast (impulse: int) [impulse] {
    for trim in 1..2 {
        impulse = impulse + 1;
        fire_jets(pulses: 1);
        yield;
    }
    $tests::exit_with(value: impulse);
    done;
}
