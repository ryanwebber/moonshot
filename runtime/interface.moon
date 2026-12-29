// The runtime's interface: everything the compiler knows about the runtime it emits against.
// docs/runtime.md describes the format. The compiler reads this file and nothing else about the
// runtime; the harness checks it against the assembled runtime (crates/harness/tests/runtime.rs,
// `the_interface_matches_the_runtime`): every label exists, and every cost is what yaAGC measures.
//
// Costs count memory cycles from the calling TC through the return to the instruction after the
// calling sequence (a return through `TC Q` is 2 of them). An entry with no cost has one that
// depends on its arguments or on the state of the runtime; phase 5 bounds it.
//
// An entry declares its effect as a sub does, between `)` and `->`: `extern fn f(…) once -> T`.
// None is `once` yet, so none writes it.

// Functions a program calls.

extern fn $clock::now() -> time {
    label: "CLOCKNOW", cost: 7mct, contexts: any,
    interrupts: any, result: AL,
}

extern fn alarm(code: int) {
    label: "ALARM", contexts: any,
    interrupts: releases, pass: { code: inline },
}

// Outputs (semantics 13). Entries that name the same latch are one output, with one writer.

extern output $dps::engine_on() {
    label: "ENGINEON", cost: 21mct, contexts: [job, interrupt],
    interrupts: inhibited, latch: "ENGONFLG",
}

extern output $dps::engine_off() {
    label: "ENGINOFF", cost: 19mct, contexts: [job, interrupt],
    interrupts: inhibited, latch: "ENGONFLG",
}

// The calling sequences lowering uses. A program can't name `$runtime::`, so none says `once`:
// the analyses see the start, goto or done they lower, not the call.

// OWNWORD tests the running job's own resume word: 0 ends the job and JSNEW sends it to its start,
// so it returns only when the job goes on (docs/runtime.md section 7).
extern fn $runtime::own_word(row: int) {
    label: "OWNWORD", contexts: [job],
    interrupts: inhibited, pass: { row: inline },
}

extern fn $runtime::save(routine: Cadr, row: int) {
    label: "SAVE", contexts: [job, interrupt, pinball],
    interrupts: inhibited, pass: { routine: A, row: inline },
}

extern fn $runtime::sleep_until(t: time) {
    label: "SLEEPJOB", contexts: [job],
    interrupts: releases, pass: { t: AL },
}

extern fn $runtime::end_job() {
    label: "ENDOFJOB", contexts: [job, pinball], returns: false,
}

extern fn $runtime::end_task() {
    label: "TASKOVER", contexts: [interrupt], returns: false,
}

extern fn $runtime::t5_start(task: Task, period: int) {
    label: "T5START", cost: 27mct, contexts: any,
    interrupts: inhibited, pass: { period: A, task: inline2 },
}

extern fn $runtime::t5_stop() {
    label: "T5STOP", cost: 7mct, contexts: any,
    interrupts: any,
}

// A whole-program abort: ABTSTAGE works out what FAILREG will hold with the code, and ABTGO sets
// ABTALL and restarts, and the restart records it (docs/runtime.md section 3).
extern fn $runtime::abort_stage(code: int) {
    label: "ABTSTAGE", contexts: [job, interrupt],
    interrupts: inhibited, pass: { code: inline },
}

extern fn $runtime::abort() {
    label: "ABTGO", contexts: [job, interrupt], returns: false,
}

// A failed runtime check: CHKFAIL records the code in FAILREG, then aborts the program, restarts or
// returns past the code, as the running job's on_error says (docs/runtime.md section 3), so it may
// not return.
extern fn $runtime::check_failed(code: int) {
    label: "CHKFAIL", contexts: any,
    interrupts: releases, pass: { code: inline },
}
