// $rcs across restarts (docs/proposals/hardware.md 5.1): roll jets on for 2 cs, yaw and pitch
// jets on for 1 cs, then all off. GOJAM clears channels 5 and 6, and nothing fires them again
// until a state does: a restart in a wait leaves every jet off until the next state fires, and a
// restart in a state reruns it, firing the same words again. Jets a state left on are lost to a
// restart after it, so every run ends with them off. programs.rs `a_restart_turns_the_jets_off`
// checks the channel writes around a GOJAM in the first wait.
// expect-channel: 5 377 0
// expect-channel: 6 377 0
// restart-at: JETS.start.body, hit 1
// restart-at: JETS::last.body, hit 1
// restart-at: JETS::finish.body, hit 1

job JETS (priority: 20) {
    state start () {
        $rcs::fire(yaw: $rcs::Torque::None, pitch: $rcs::Torque::None, roll: $rcs::Torque::Plus);
        goto wait(for: 2cs) then goto last;
    }
}

state last () {
    $rcs::fire(yaw: $rcs::Torque::Plus, pitch: $rcs::Torque::Plus, roll: $rcs::Torque::None);
    goto wait(for: 1cs) then goto finish;
}

state finish () {
    $rcs::off();
    goto $tests::pass;
}

program P66 (number: 66) { JETS }

state main () {
    goto $program::select(next: P66);
}
