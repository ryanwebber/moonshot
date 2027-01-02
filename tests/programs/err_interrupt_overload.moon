// A task every 1 cs whose run takes more than 1 cs leaves no CPU to any job.
// expect-error: 12:1 error[E1006]: program P1's load is 288.1%, over its load_limit of 100% by 188.1%
// expect-error: 12:1 error[E1006]: program P1's interrupts take 279.6% of the CPU: no job would run
task BUSY (every: 1cs) {
    sub run () {
        for i in 1..100 {
            $tests::set_raw(slot: 0, value: i);
        }
    }
}

program P1(number: 1) { BUSY }

state main () {
    goto $program::select(next: P1);
}
