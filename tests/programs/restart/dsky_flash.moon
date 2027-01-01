// A restart while a flash waits for the crew reruns the flash's state, which flashes again: the
// crew's V33 answers it, whether it came before the restart or after. The keys answer twice, for
// a restart that loses the first.
// keys: V33E V33E
// key-gap: 6cs
// expect: TESTW0 = 1
// restart-at: main.entry, hit 1, after 40 cycles
state main () {
    goto $dsky::flash(verb: 6, noun: 36) then {
        proceeded => { $tests::set_raw(slot: 0, value: 1); done; },
        terminated => { $tests::set_raw(slot: 0, value: 2); done; },
        entered(r1, r2, r3) => { $tests::set_raw(slot: 0, value: 3); done; },
    }
}
