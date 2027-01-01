// expect-channel: 5 377 0
// expect-channel: 6 377 0
//
// The RCS jets, through the stdlib's `$rcs` (docs/proposals/hardware.md 5.1). `$rcs::fire` takes a
// `$rcs::Torque` for each axis, `Minus`, `None` or `Plus`, and picks the jets as Luminary's DAP
// does: yaw by the four-jet policies on channel 6, pitch and roll through the U and V axes on
// channel 5, so pitch alone is four jets and pitch with roll two. It writes both channels whole, so
// every jet it doesn't pick is off, and `$rcs::off()` turns them all off. The commands are
// absolute, so repeatable: a restart that runs a state again fires the same jets.
//
// The jets are an output (semantics 13), with one writer a program: here `PULSE`, in P66. A second
// job or task of P66 firing them would be E0905, and a job that no program lists firing them E0917.
// A restart turns every jet off (GOJAM clears channels 5 and 6), and nothing fires them again until
// a state does: `PULSE` restarted in a wait leaves them off until the next state's `fire`.
//
// `PULSE` fires plus pitch for 3 cs, then minus yaw with plus roll for 2 cs, then turns them off.
// The header checks the last words on channels 5 and 6: all off.

job PULSE (priority: 20) {
    state start () {
        $rcs::fire(yaw: $rcs::Torque::None, pitch: $rcs::Torque::Plus, roll: $rcs::Torque::None);
        goto wait(for: 3cs) then goto turn;
    }
}

state turn () {
    $rcs::fire(yaw: $rcs::Torque::Minus, pitch: $rcs::Torque::None, roll: $rcs::Torque::Plus);
    goto wait(for: 2cs) then goto stop;
}

state stop () {
    $rcs::off();
    goto $tests::pass;
}

program P66 (number: 66) { PULSE }

state main () {
    goto $program::select(next: P66);
}
