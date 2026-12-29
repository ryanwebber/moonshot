// What every program has in its entry module (proposal jobs-and-scheduler, section 2): the job a
// fresh start starts, and what a failed check in a job's code does (semantics 10.2).

enum OnError { Restart, Abort, Continue }

job MAIN(priority: 20) {
    state start () {
        goto main;
    }
}
