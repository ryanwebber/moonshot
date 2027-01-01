// $rcs (docs/proposals/hardware.md 5.1): `fire` for each of the 27 (yaw, pitch, roll), in that
// nesting, Minus, None, Plus, then `off`. programs.rs `rcs_fires_the_selection_table` checks each
// of the 28 channel 5 and 6 words it writes against the proposal's table; the header checks the
// last, all jets off.
// expect-channel: 5 377 0
// expect-channel: 6 377 0

sub all_pitch_roll(yaw: $rcs::Torque) {
    for_roll(yaw: yaw, pitch: $rcs::Torque::Minus);
    for_roll(yaw: yaw, pitch: $rcs::Torque::None);
    for_roll(yaw: yaw, pitch: $rcs::Torque::Plus);
}

sub for_roll(yaw: $rcs::Torque, pitch: $rcs::Torque) {
    $rcs::fire(yaw: yaw, pitch: pitch, roll: $rcs::Torque::Minus);
    $rcs::fire(yaw: yaw, pitch: pitch, roll: $rcs::Torque::None);
    $rcs::fire(yaw: yaw, pitch: pitch, roll: $rcs::Torque::Plus);
}

job JETS (priority: 20) {
    state start () {
        goto fire_all;
    }
}

state fire_all () {
    all_pitch_roll(yaw: $rcs::Torque::Minus);
    all_pitch_roll(yaw: $rcs::Torque::None);
    all_pitch_roll(yaw: $rcs::Torque::Plus);
    $rcs::off();
    goto $tests::pass;
}

program P66 (number: 66) { JETS }

state main () {
    goto $program::select(next: P66);
}
