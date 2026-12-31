// What every program has in its entry module (proposal jobs-and-scheduler, section 2): the job a
// fresh start starts, the program it selects, what a failed check in a job's code does
// (semantics 10.2), and the DSKY job (proposal dsky, section 5).

enum OnError { Restart, Abort, Continue }

job MAIN(priority: 20) {
    state start () {
        goto main;
    }
}

// Pinball's job, row 2, which KEYRUPT1 starts for a key and T4RUPT for the monitor's display and
// the lights test's end (runtime/pinball/pinball.agc). Each PINJKEY runs one of them, oldest
// first, and ends the job when none is left.
job DSKY(priority: 24, on_error: OnError::Continue) {
    state start () {
        @asm(effect: repeatable) TC PINJKEY;
        goto start;
    }
}

// The idle program: a fresh start selects it, and it's every program's `abort` unless its header
// names another. It lists nothing, so selecting it stops every root some program lists.
program P00(number: 0) {}
