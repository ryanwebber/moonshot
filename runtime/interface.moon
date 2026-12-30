// The runtime's interface: everything the compiler knows about the runtime it emits against.
// docs/runtime.md describes the format. The compiler reads this file (crates/compiler/src/
// interface.rs) and nothing else about the runtime; the harness checks it against the assembled
// runtime (crates/harness/tests/runtime.rs, `the_interface_matches_the_runtime`): every label
// exists, and every cost is what yaAGC measures.
//
// Costs count memory cycles from the calling TC through the return to the instruction after the
// calling sequence (a return through `TC Q` is 2 of them). An entry with no cost has one that
// depends on its arguments or on the state of the runtime; phase 5 bounds it.
//
// An entry declares its effect as a sub does, between `)` and `->`: `extern fn f(…) once -> T`.
// None is `once` yet, so none writes it.

// Functions a program calls.

extern fn $clock::now() -> time {
    label: CLOCKNOW, cost: 7mct, contexts: any,
    interrupts: any, result: AL,
}

extern fn alarm(code: int) {
    label: ALARM, contexts: any,
    interrupts: releases, pass: { code: inline },
}

// Outputs (semantics 13). Entries that name the same latch are one output, with one writer.

extern output $dps::engine_on() {
    label: ENGINEON, cost: 21mct, contexts: [job, interrupt],
    interrupts: inhibited, latch: ENGONFLG,
}

extern output $dps::engine_off() {
    label: ENGINOFF, cost: 19mct, contexts: [job, interrupt],
    interrupts: inhibited, latch: ENGONFLG,
}

// The calling sequences lowering uses. A program can't name `$runtime::`, so none says `once`:
// the analyses see the start, goto or done they lower, not the call.

// OWNWORD tests the running job's own resume word: 0 ends the job and JSNEW sends it to its start,
// so it returns only when the job goes on (docs/runtime.md section 7). It returns with A clean.
extern fn $runtime::own_word(row: int) {
    label: OWNWORD, contexts: [job],
    interrupts: inhibited, pass: { row: inline }, returns_or_leaves, a_clean_on_return,
}

extern fn $runtime::save(routine: Cadr, row: int) {
    label: SAVE, contexts: [job, interrupt, pinball],
    interrupts: inhibited, pass: { routine: A, row: inline },
}

// The end of a save routine, `TCF SWRETURN`: back past the save's calling sequence.
extern fn $runtime::save_return() {
    label: SWRETURN, contexts: [job, interrupt, pinball], continues_to_entry,
}

// The end of an exit's dispatch, `TCF RESUMEGO`: to the arm's entry its save committed.
extern fn $runtime::resume_go() {
    label: RESUMEGO, contexts: [job], continues_to_entry,
}

// The yield, after `CCS NEWJOB`: the job goes on when the scheduler next picks it.
extern fn $runtime::yield() {
    label: CHANG1, contexts: [job],
    interrupts: releases, yields, writes: [A, L],
}

extern fn $runtime::sleep_until(t: time) {
    label: SLEEPJOB, contexts: [job],
    interrupts: releases, pass: { t: AL }, yields, writes: [A, L],
}

extern fn $runtime::end_job() {
    label: ENDOFJOB, contexts: [job, pinball], leaves,
}

extern fn $runtime::end_task() {
    label: TASKOVER, contexts: [interrupt], leaves,
}

// A task's end with no end save: its entry disarmed, then TASKOVER.
extern fn $runtime::end_task_disarmed() {
    label: TASKEND, contexts: [interrupt], leaves,
}

// A save routine's requests (docs/runtime.md, the scheduler), each of the row after the call.
extern fn $runtime::job_start(row: int) {
    label: JOBSTART, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: inline },
}

extern fn $runtime::job_stop(row: int) {
    label: JOBSTOP, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: inline },
}

extern fn $runtime::task_arm(due: time, row: int) {
    label: TASKARM, contexts: [job, interrupt],
    interrupts: inhibited, pass: { due: AL, row: inline },
}

extern fn $runtime::task_at(due: time, row: int) {
    label: TASKAT, contexts: [job, interrupt],
    interrupts: inhibited, pass: { due: AL, row: inline },
}

extern fn $runtime::task_disarm(row: int) {
    label: TASKDSRM, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: inline },
}

extern fn $runtime::select(row: int) {
    label: SELECTP, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: A },
}

// A periodic task's next due time, a period on from its last, into TASKNXT.
extern fn $runtime::task_next(period: time) {
    label: TASKNEXT, contexts: [interrupt],
    interrupts: inhibited, pass: { period: AL },
}

extern fn $runtime::t5_start(task: Task, period: int) {
    label: T5START, cost: 27mct, contexts: any,
    interrupts: inhibited, pass: { period: A, task: inline2 },
}

extern fn $runtime::t5_stop() {
    label: T5STOP, cost: 7mct, contexts: any,
    interrupts: any,
}

// A whole-program abort: ABTSTAGE works out what FAILREG will hold with the code, and ABTGO sets
// ABTALL and restarts, and the restart records it (docs/runtime.md section 3).
extern fn $runtime::abort_stage(code: int) {
    label: ABTSTAGE, contexts: [job, interrupt],
    interrupts: inhibited, pass: { code: inline },
}

extern fn $runtime::abort() {
    label: ABTGO, contexts: [job, interrupt], leaves,
}

// A failed runtime check: CHKFAIL records the code in FAILREG, then aborts the program, restarts or
// returns past the code, as the running job's on_error says (docs/runtime.md section 3), so it may
// not return.
extern fn $runtime::check_failed(code: int) {
    label: CHKFAIL, contexts: any,
    interrupts: releases, pass: { code: inline }, depends_on_error,
}

// `goto restart`: records the code and restarts the computer.
extern fn $runtime::restart(code: int) {
    label: BAILOUT, contexts: [job, interrupt], pass: { code: inline }, leaves,
}

// Ends everything and selects P00, recording the code.
extern fn $runtime::poodoo(code: int) {
    label: POODOO, contexts: any, pass: { code: inline }, leaves,
}

// The power-up and restart entry point at 04000.
extern fn $runtime::gojam() {
    label: GOJAM, contexts: any, leaves,
}

// Routines the program template defines (crates/compiler/src/program.agc.in).

// Makes the two words of a double in A and L agree in sign, keeping the value.
extern fn $runtime::agree(value: Double) -> Double {
    label: AGREE, contexts: any,
    interrupts: any, pass: { value: AL }, result: AL,
}

// The largest value of the sign of A (or of L when A is ±0), for a result that doesn't fit.
extern fn $runtime::limit(value: int) -> int {
    label: LIMIT, contexts: any,
    interrupts: any, pass: { value: A }, result: A,
}

// Where a finished program goes: the idle loop the harness stops at.
extern fn $runtime::exit() {
    label: EXIT, contexts: any, leaves,
}
