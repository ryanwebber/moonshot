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
// the lights test's end (runtime/pinball/pinball.agc). Each `next` runs one of them, oldest first,
// and ends the job when none is left. It calls the entry module's `noun`, `load`, `verb` and
// `change_program` (docs/proposals/dsky.md, section 5): the program's, or <stdlib>/dsky_hooks.moon's
// if it defines none of them.
job DSKY(priority: 24, on_error: OnError::Continue) {
    state start () {
        let request = $pinball::next();
        match request.key {
            $pinball::Key::Idle => {}
            $pinball::Key::Display => { $pinball::show(found: noun(number: request.number)); }
            $pinball::Key::Load => { if not load(number: request.number) { $dsky::oper_err(); } }
            $pinball::Key::Extended => { if not verb(number: request.number) { $dsky::oper_err(); } }
            $pinball::Key::Program => { goto change_program(number: request.number); }
        }
        goto start;
    }
}

// The idle program: a fresh start selects it, and it's every program's `abort` unless its header
// names another. It lists nothing, so selecting it stops every root some program lists.
program P00(number: 0) {}

// What runs a task (proposal jobs-and-scheduler, 2.2 and 10): T3RUPT from the timer list, or T5RUPT
// every `every`: at most one T5 task a build (E0924).
enum Timer { T3, T5 }
