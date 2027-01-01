// A T3RUPT runs every task due while it runs before its RESUME, so the Rupt Lock bounds their
// runs together: A and B, due at the same tick, each run for 75 ms, under 139 ms alone and over
// it together. rupt_lock_tasks.moon's run for 47 ms each.
// expect-error: 13:1 error[E1009]: a T3RUPT run, with every task and wake that can come due while it runs, can take at least 158.6 ms, over the Rupt Lock's 139.0 ms by 19.6 ms
task A (every: 100cs) {
    sub run () {
        for i in 1..350 {
            $tests::set_raw(slot: 0, value: i);
        }
    }
}

task B (every: 100cs) {
    sub run () {
        for i in 1..350 {
            $tests::set_raw(slot: 1, value: i);
        }
    }
}

program P1(number: 1) { A, B }

state main () {
    $core::arm(A, at: $clock::now() + 1cs);
    $core::arm(B, at: $clock::now() + 1cs);
    goto $program::select(next: P1);
}
