// Interrupts are off from a state's save to its end, and the arms a state makes run in its save:
// each walks the timer list, so four arms and a select in one state hold interrupts off past the
// Rupt Lock's bound. rupt_lock_arms.moon makes two.
// expect-error: 20:5 error[E1009]: interrupts are off for up to 3621 mct (42.5 ms) in main, over the Rupt Lock's bound of 2464 mct by 13.6 ms
task A { sub run () {} }

task B { sub run () {} }

task C { sub run () {} }

task D { sub run () {} }

program P1(number: 1) { A, B, C, D }

state main () {
    $core::arm(A, at: $clock::now() + 10cs);
    $core::arm(B, at: $clock::now() + 10cs);
    $core::arm(C, at: $clock::now() + 10cs);
    $core::arm(D, at: $clock::now() + 10cs);
    goto $program::select(next: P1);
}
