// err_rupt_lock_tasks.moon's A and B, due at the same tick, with shorter runs: 47 ms each, so
// the T3RUPT that runs them both stays under the Rupt Lock's 139 ms.
// expect: TESTW0 = 200
// expect: TESTW1 = 200
task A (every: 100cs) {
    sub run () {
        for i in 1..200 {
            $tests::set_raw(slot: 0, value: i);
        }
    }
}

task B (every: 100cs) {
    sub run () {
        for i in 1..200 {
            $tests::set_raw(slot: 1, value: i);
        }
    }
}

job CHECK(priority: 10) {
    state start () {
        $core::arm(A, at: $clock::now() + 1cs);
        $core::arm(B, at: $clock::now() + 1cs);
        goto wait(for: 20cs) then goto check;
    }

    state check () {
        $core::select(P00);    // ends the periodic tasks, so the program ends
        done;
    }
}

program P1(number: 1) { CHECK, A, B }

state main () {
    goto $program::select(next: P1);
}
