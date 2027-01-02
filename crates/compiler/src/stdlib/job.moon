// What every program has in its entry module (proposal jobs-and-scheduler, section 2): the job a
// fresh start starts, the program it selects, what a failed check in a job's code does
// (semantics 10.2), and the DSKY job (proposal dsky, section 5). A test build goes to `test`.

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
    // One item a pass: pinball ends the job when nothing more is due, so each start (a key, the
    // display slot, a job's display or flash) runs `start` once for each item it brings. What asks
    // the job's hooks goes to `show` or `answer`, whose costs the load check charges only at the
    // rates that can ask them (docs/proposals/load.md 15): a noun to show comes in any round, the
    // rest only in a key's answer, in the display slot.
    state start () {
        let request = $pinball::next();
        match request.key {
            $pinball::Key::Idle => {}
            $pinball::Key::Display => { goto show(number: request.number); }
            _ => { goto answer(request: request); }
        }
        goto start;
    }
    state show (number: $dsky::NounNumber) {
        $pinball::show(found: noun(number: number));
        goto start;
    }
    state answer (request: $pinball::Request) {
        match request.key {
            $pinball::Key::Load => { if not load(number: request.number) { $dsky::oper_err(); } }
            $pinball::Key::Extended => { if not verb(number: request.number) { $dsky::oper_err(); } }
            $pinball::Key::Program => { goto change_program(number: request.number); }
            _ => {}
        }
        goto start;
    }
}

// The idle program: a fresh start selects it, and it's every program's `abort` unless its header
// names another. It lists nothing, so selecting it stops every root some program lists.
program P00(number: 0) {}

// What runs a task (proposal jobs-and-scheduler, 2.2 and 10): T3RUPT from the timer list, or T5RUPT
// every `every`: several T5 tasks are a round, one a T5RUPT, in one `every` (E0924).
enum Timer { T3, T5 }
