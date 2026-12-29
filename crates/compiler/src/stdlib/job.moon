// What every program has in its entry module (proposal jobs-and-scheduler, section 2): the job a
// fresh start starts, the program it selects, and what a failed check in a job's code does
// (semantics 10.2).

enum OnError { Restart, Abort, Continue }

job MAIN(priority: 20) {
    state start () {
        goto main;
    }
}

// The idle program: a fresh start selects it, and it's every program's `abort` unless its header
// names another. It lists nothing, so selecting it stops every root some program lists.
program P00(number: 0) {}
