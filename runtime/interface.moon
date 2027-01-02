// The runtime's interface: everything the compiler knows about the runtime it emits against.
// docs/runtime.md describes the format. The compiler reads this file (crates/compiler/src/
// interface.rs) and nothing else about the runtime; the harness checks it against the assembled
// runtime: every label exists (crates/harness/tests/runtime.rs), and every cost is what yaAGC
// measures at its worst (crates/harness/tests/costs.rs).
//
// Costs count memory cycles from the calling TC to the instruction after the calling sequence when
// it returns (a return through `TC Q` is 2 of them), to the entry when it continues to one, and to
// CHANJOB's CHJREL, where interrupts are on again, when it yields, sleeps or leaves the job. A cost may grow with the program's jobs, tasks
// and timers (its jobs and tasks, each with one entry on the timer list); it bounds every case
// with that many. Only an entry that leaves may have none: the analysis follows nothing past a
// task's end, an abort, a restart or the exit.
//
// An entry declares its effect as a sub does, between `)` and `->`: `extern fn f(…) once -> T`.
// None is `once` yet, so none writes it; the build report lists each with its effect.

// Functions a program calls.

extern fn $clock::now() -> time {
    label: CLOCKNOW, cost: 7mct, contexts: any,
    interrupts: any, result: AL,
}

extern fn alarm(code: int) {
    label: ALARM, cost: 49mct, contexts: any,
    interrupts: releases, pass: { code: inline },
}

// Channel 33 as it is now, in A, for `$lr::antenna`.
extern fn $runtime::lr_antenna() -> int {
    label: LRANT, cost: 6mct, contexts: any,
    interrupts: any, result: A,
}

// Channel 31 as it is now, in A, for `$lm`: the ATT HOLD discrete and the RHC, inverted.
extern fn $runtime::channel31() -> int {
    label: READ31, cost: 6mct, contexts: any,
    interrupts: any, result: A,
}

// Channel 32 as it is now, in A, for `$rcs::open`: bits 1-8 clear for each pair of jets whose
// isolation valves are closed.
extern fn $runtime::channel32() -> int {
    label: READ32, cost: 6mct, contexts: any,
    interrupts: any, result: A,
}

// Channel 4, LOSCALAR, as it is now, in A, for `$pipa::read`: the scaler, whose low five bits count
// the 3200 Hz steps into the mission clock's cs.
extern fn $runtime::scaler() -> int {
    label: READSCAL, cost: 6mct, contexts: any,
    interrupts: any, result: A,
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

// The throttle, in pulses in A: `$dps::set_thrust` converts the newtons (hardware.agc stages it).
extern output $dps::set_thrust(pulses: int) {
    label: SETTHRST, cost: 53mct, contexts: [job, interrupt],
    interrupts: inhibited, pass: { pulses: A }, latch: THRJRNL,
}

// The RCS jets, the channel 5 word in A and the channel 6 word in L: `$rcs::fire` selects them
// (docs/proposals/hardware.md 5.1). Nothing re-issues them on a restart: GOJAM clears both channels,
// and the channels themselves are the latch.
extern output $rcs::set_jets(ch5: int, ch6: int) {
    label: SETJETS, cost: 11mct, contexts: [job, interrupt],
    interrupts: any, pass: { ch5: A, ch6: L }, latch: CHAN5,
}

// The landing radar (hardware.agc): a request for the beam whose select code, with the activity
// bit, is in A, which clears the last reading (`LRSTAT`) and returns +0 in A when one is in flight;
// and the antenna, +0 (position 1) or BIT13 (position 2) in A, journaled in LRPOSJ. Both run in bank
// 42 by SUPCALL, which uses BUF2: so only a job calls them.
extern output $lr::request(select: int) -> int {
    label: LRREQ, cost: 70mct, contexts: [job],
    interrupts: inhibited, pass: { select: A }, result: A, writes: [L], latch: LRSTAT,
}

extern output $lr::move_antenna(bits: int) {
    label: LRMOVE, cost: 60mct, contexts: [job],
    interrupts: inhibited, pass: { bits: A }, writes: [L], latch: LRPOSJ,
}

// The trim gimbal's drive: in A the bits of channel 12 to keep, every bit but 9-12's and the new
// ones, and in L the new bits 9-12; `$dps::trim` builds both. Like the jets, nothing re-issues it
// on a restart: GOJAM clears channel 12.
extern output $dps::set_trim(keep: int, bits: int) {
    label: SETTRIM, cost: 11mct, contexts: [job, interrupt],
    interrupts: any, pass: { keep: A, bits: L }, latch: CHAN12,
}

// The FDAI error needles (hardware.agc, as Luminary's NEEDLER): channel 12 bit 6 cleared and set
// (`needles_set` is SETTRIM: it keeps the bits in `keep` and sets `bits`), and read, and channel 14
// bits 13-15 set, which drives what `$fdai::show` added to CDUXCMD-CDUZCMD out to the CDU error
// counters. GOJAM clears channels 12 and 14, and the next `show` starts again: the channel is the
// latch.
extern output $fdai::needles_set(keep: int, bits: int) {
    label: NEEDSET, cost: 11mct, contexts: [job, interrupt],
    interrupts: any, pass: { keep: A, bits: L }, latch: CHAN12,
}

extern fn $fdai::needles_enabled() -> int {
    label: NEEDBIT, cost: 8mct, contexts: any,
    interrupts: any, result: A,
}

extern output $fdai::needles_go() {
    label: NEEDGO, cost: 8mct, contexts: [job, interrupt],
    interrupts: any, latch: CHAN12,
}

// The calling sequences lowering uses. A program can't name `$runtime::`, so none says `once`:
// the analyses see the start, goto or done they lower, not the call.

// OWNWORD tests the running job's own resume word: 0 ends the job and JSNEW sends it to its start,
// so it returns only when the job goes on (docs/runtime.md section 7). It returns with A clean.
extern fn $runtime::own_word(row: int) {
    label: OWNWORD, cost: { ret: 21mct, leave: 29mct }, contexts: [job],
    interrupts: inhibited, pass: { row: inline }, returns_or_leaves, a_clean_on_return,
}

extern fn $runtime::save(routine: Cadr, row: int) {
    label: SAVE, cost: 54mct, contexts: [job, interrupt, pinball],
    interrupts: inhibited, pass: { routine: A, row: inline },
}

// The end of a save routine, `TCF SWRETURN`: back past the save's calling sequence.
extern fn $runtime::save_return() {
    label: SWRETURN, cost: 42mct, contexts: [job, interrupt, pinball],
    continues_to_entry,
}

// The end of an exit's dispatch, `TCF RESUMEGO`: to the arm's entry its save committed.
extern fn $runtime::resume_go() {
    label: RESUMEGO, cost: 73mct, contexts: [job],
    interrupts: releases, continues_to_entry,
}

// The yield, after `CCS NEWJOB`: the job goes on when the scheduler next picks it. This, the sleep
// and the dispatch cost more in a program where a job interprets (`interpreting`): that job's slot
// keeps its interpreter state and work area too, and each switch saves or restores it.
extern fn $runtime::yield() {
    label: CHANG1, cost: 68mct + 52mct * interpreting, contexts: [job],
    interrupts: releases, yields, writes: [A, L],
}

// The interpreter: the interpretive code after the call, then back past its `EXIT`. The cost is
// an empty region's, `TC INTPRET` then `EXIT`; each op adds its own (agc::interp::cost). It may
// give way to another job between any two ops, so the job needs the interpreter's state in its
// slot (`interp`).
extern fn $runtime::interpret() {
    label: INTPRET, cost: 38mct, contexts: [job],
    interrupts: releases, writes: [A, L], interp,
}

// costs.rs measures it in programs with a task; with no task its path can be 12 mct more, which
// no test shows yet (docs/hand-count.md).
extern fn $runtime::sleep_until(t: time) {
    label: SLEEPJOB, cost: 190mct + 54mct * timers + 52mct * interpreting, contexts: [job],
    interrupts: releases, pass: { t: AL }, sleeps, writes: [A, L],
}

// The flash's sleep ($dsky::flash): until the DSKY job wakes the job's row, when the crew answers.
// Its wakes are at least the crew's least gap between two keys apart, 20 cs: each answer is a key.
extern fn $runtime::sleep_for_crew() {
    label: JOBSLEEP, cost: 102mct + 52mct * interpreting, contexts: [job],
    interrupts: releases, sleeps, writes: [A, L], gap: 20cs,
}

extern fn $runtime::end_job() {
    label: ENDOFJOB, cost: 92mct, contexts: [job, pinball], leaves,
}

// The DSKY job's work (runtime/pinball/pinball.agc): one of what's due, the lights test's end, the
// monitor's display, a key's answer or a queued key; it ends the job when nothing is. Its return is
// a bound, not a measured worst: pinball has more ways than costs.rs runs. The worst the dsky
// program tests have found, as they check every call against these bounds, is under 700 mct;
// PINSHOW's below, under 2800; PINNOSHW's under 700. `items` is how often each kind comes at most,
// which the load check charges the job at (docs/proposals/load.md 15): keys from the key bucket,
// `burst` of them at the crew's least gap, `key`, then one each `refill` (PINT4 pays the bucket's
// debt, 9 a key, one a tick: 108 cs); a round that asks the job's hooks, the monitor's or a key's
// answer, only in the display slot, one each 96 cs (PINT4); the lights test's end each 5 s; a V37
// that selects, once each `select`, the gap every select and the fresh start begin (SELCNT). A
// select's PROG and a job's PINDISP or PINFLASH (`dsky_round`) are each one more, counted from
// what makes them.
extern fn $runtime::dsky_work() {
    label: PINJKEY, cost: { ret: 700mct, leave: 159mct }, contexts: [job],
    interrupts: releases, returns_or_leaves, writes: [A, L],
    items: { key: 20cs, refill: 100cs, burst: 8, slot: 96cs, lights: 500cs, select: 3000cs },
}

// The DSKY job's answers to PINJKEY's keys (<stdlib>/pinball.moon, <stdlib>/dsky.moon), each a
// call into pinball's bank that returns, with what it takes and gives in A, L and PINARG
// (runtime/pinball/pinball.agc). The stdlib calls them in @asm; their numbers aren't parameters
// here. Showing a noun (PINSHOW) or refusing it (PINNOSHW) goes on with its verb, and PINSTD fills
// the buffer for one of the runtime's nouns: the first two returns are bounds, as PINJKEY's is.
// A job's display or flash asks the DSKY job's hooks for nothing but the noun it shows, through
// PINSHOW (`dsky_show`): the job's other hooks answer only a key, in the display slot.
extern fn $runtime::dsky_show() {
    label: PINSHOW, cost: 2800mct, contexts: [job], interrupts: releases, writes: [A, L],
    dsky_show,
}

extern fn $runtime::dsky_refuse() {
    label: PINNOSHW, cost: 800mct, contexts: [job], interrupts: releases, writes: [A, L],
}

extern fn $runtime::dsky_standard() {
    label: PINSTD, cost: 164mct, contexts: [job], interrupts: releases, writes: [A, L],
}

extern fn $runtime::dsky_set_decimal() {
    label: PINSETD, cost: 93mct, contexts: [job], interrupts: any, writes: [A, L],
}

extern fn $runtime::dsky_set_octal() {
    label: PINSETO, cost: 102mct, contexts: [job], interrupts: any, writes: [A, L],
}

extern fn $runtime::dsky_blank() {
    label: PINBLANK, cost: 104mct, contexts: [job], interrupts: any, writes: [A, L],
}

extern fn $runtime::dsky_keyed() {
    label: PINKEYED, cost: 119mct, contexts: [job], interrupts: any, writes: [A, L],
}

// A job's question to the crew ($dsky::flash) and its display ($dsky::display): each hands the
// verb and noun to the DSKY job, which it starts, and PINANSR reads the answer the flash woke to.
// Each is one of the DSKY job's rounds, whose answer may ask its hooks (`dsky_round`).
extern fn $runtime::dsky_flash() {
    label: PINFLASH, cost: 181mct, contexts: [job], interrupts: releases, writes: [A, L],
    dsky_round,
}

extern fn $runtime::dsky_display() {
    label: PINDISP, cost: 165mct, contexts: [job], interrupts: releases, writes: [A, L],
    dsky_round,
}

extern fn $runtime::dsky_answer() {
    label: PINANSR, cost: 99mct, contexts: [job], interrupts: any, writes: [A, L],
}

// The OPR ERR light, as pinball's FALTON lights it.
extern fn $runtime::oper_err() {
    label: OPERERR, cost: 90mct, contexts: [job], interrupts: any, writes: [A],
}

extern fn $runtime::end_task() {
    label: TASKOVER, contexts: [interrupt], leaves,
}

// A task's end with no end save: its entry disarmed, then TASKOVER.
extern fn $runtime::end_task_disarmed() {
    label: TASKEND, contexts: [interrupt], leaves,
}

// The T5 task's end, after its end save: T5RUPT ends, its entry left armed.
extern fn $runtime::end_t5_task() {
    label: T5OVER, contexts: [interrupt], leaves,
}

// A save routine's requests (docs/runtime.md, the scheduler), each of the row after the call.
extern fn $runtime::job_start(row: int) {
    label: JOBSTART, cost: 54mct, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: inline },
}

extern fn $runtime::job_stop(row: int) {
    label: JOBSTOP, cost: 185mct + 23mct * timers, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: inline },
}

// A bound: the arm, with first the row's step if a select left it pending (STCATCH), at its
// worst a stop walking the whole timer list then an arm at now past every other entry. Its cost
// moves with the clock's phase as it runs, by 10 mct measured, which the base holds.
extern fn $runtime::task_arm(due: time, row: int) {
    label: TASKARM, cost: 473mct + 65mct * timers, contexts: [job, interrupt],
    interrupts: inhibited, pass: { due: AL, row: inline },
}

// A periodic task's own end save: its entry, off the list while it runs, gets the due time.
// TASKOVER puts it back on the list, in T3RUPT's per_due.
extern fn $runtime::task_again(due: time) {
    label: TASKAGN, cost: 8mct, contexts: [interrupt],
    interrupts: inhibited, pass: { due: AL },
}

extern fn $runtime::task_disarm(row: int) {
    label: TASKDSRM, cost: 154mct + 23mct * timers, contexts: [job, interrupt],
    interrupts: inhibited, pass: { row: inline },
}

// A bound, not a worst case measured: the merge and the masks' writes, a word for every 14 rows,
// and the step of the job's own row, at its worst a stop walking the whole timer list (JOBSTOP's
// 23 a timer). Every other row is stepped later, one a stretch (docs/runtime.md 7).
extern fn $runtime::select(row: int) {
    label: SELECTP, cost: 308mct + 2mct * jobs + 2mct * tasks + 23mct * timers,
    contexts: [job], interrupts: inhibited, pass: { row: A },
}

// SELECTP in a task's end save, a bound as above, with two rows' steps: the task's own and the
// job it interrupted. Each row may be stopped first, for a pending select whose program doesn't
// list it, then by this one's action, so their worst is the task's stop then its arm and the
// job's two stops, each walking the whole timer list at its routine's rate (TASKDSRM 23,
// TASKARM 67, JOBSTOP 23 a timer).
extern fn $runtime::select_task(row: int) {
    label: SELECTT, cost: 629mct + 2mct * jobs + 2mct * tasks + 136mct * timers,
    contexts: [interrupt], interrupts: inhibited, pass: { row: A },
}

// A periodic task's next due time, a period on from its last, into TASKNXT.
extern fn $runtime::task_next(period: time) {
    label: TASKNEXT, cost: 25mct + 48mct * steps, contexts: [interrupt],
    interrupts: inhibited, pass: { period: AL },
}

// An abort: ABTSTAGE works out what FAILREG will hold with the code and the program the abort
// selects, and ABTGO records it, ends the running root and selects that program (runtime/abort.agc,
// docs/runtime.md section 3).
extern fn $runtime::abort_stage(code: int) {
    label: ABTSTAGE, cost: 49mct, contexts: [job, interrupt],
    interrupts: inhibited, pass: { code: inline },
}

extern fn $runtime::abort() {
    // A job's abort to the scheduler's CHJREL, a task's to TASKOVER (T3RUPT's next entry): the
    // root's entry taken off the timer list, a walk of it (23 mct an entry), the stage recorded,
    // and SELECTP's cost added for the select (costs.rs measures both and the sum). A mct a row
    // for the select masks' word of a row past the 14th. A select cut by a GOJAM (SELBUSY) is the
    // restart's, not this; with no root running (PROGINIT) it is BAILOUT's path, which costs less.
    label: ABTGO, cost: 543mct + 3mct * jobs + 3mct * tasks + 46mct * timers,
    contexts: [job, interrupt], leaves,
}

// A failed runtime check: CHKFAIL records the code in FAILREG, then aborts the program, restarts or
// returns past the code, as the running job's on_error says (docs/runtime.md section 3), so it may
// not return.
extern fn $runtime::check_failed(code: int) {
    label: CHKFAIL, cost: 60mct, contexts: any,
    interrupts: releases, pass: { code: inline }, depends_on_error,
}

// `goto restart`: records the code and restarts the computer.
extern fn $runtime::restart(code: int) {
    // To the restart's RSTHW (the rest is the restart's), the code recorded with FAILREG's words
    // full up to each count.
    label: BAILOUT, cost: 82mct, contexts: [job, interrupt], pass: { code: inline }, leaves,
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
    label: AGREE, cost: 20mct, contexts: any,
    interrupts: any, pass: { value: AL }, result: AL,
}

// Makes each of the three doubles in MPAC, a vector, agree in sign: an interpretive RTB's routine
// (it keeps its return in BUF, which only the interpreter uses), callable by TC too.
extern fn $runtime::vector_agree() {
    label: VAGREE, cost: 90mct, contexts: [job],
    interrupts: any, writes: [A, L], interp,
}

// Luminary's single-precision sine and cosine (SINGLE_PRECISION_SUBROUTINES.agc), which `sin` and
// `cos` call: the angle in A scaled at π, the result in A scaled at 1. The program has them, in bank
// 03, when it calls them. They keep their state in TEMK and SQ, so the caller holds INHINT.
extern fn $runtime::sin(x: int) -> int {
    label: SPSIN, cost: 54mct, contexts: any,
    interrupts: inhibited, pass: { x: A }, result: A,
}

extern fn $runtime::cos(x: int) -> int {
    label: SPCOS, cost: 56mct, contexts: any,
    interrupts: inhibited, pass: { x: A }, result: A,
}

// The largest value of the sign of A (or of L when A is ±0), for a result that doesn't fit.
extern fn $runtime::limit(value: int) -> int {
    label: LIMIT, cost: 13mct, contexts: any,
    interrupts: any, pass: { value: A }, result: A,
}

// Where a finished program goes: the harness stops there, and the rope selects P00 and idles.
extern fn $runtime::exit() {
    label: EXIT, contexts: any, leaves,
}

// The scheduler's way into a job: from the job's last arrival at CHJREL (a yield, a sleep, an end
// or an interrupt's NOQRSM, each by CHANJOB) to the job's next instruction, by its start, its
// resume or its wake. Its stretches are the runtime's, not the leaving job's: CHJREL comes after
// CHANJOB's RELINT.
extern path dispatch {
    cost: 156mct + 67mct * interpreting,
}

// The scheduler with no job ready: from its last arrival at CHANJOB, inhibited, to the idle loop's
// RELINT.
extern path idle {
    cost: 84mct,
}

// The interrupts: each run from the instruction it comes in after to that instruction's next,
// with the way in, the lead-in and the RESUME. `every` is the least time between two of one that
// always comes. T3RUPT's cost is a run with nothing due; each due entry adds its `per_due`: a
// job's wake, an entry left on the list disarmed, or a task, from T3RUPT to the task's entry and
// from its TASKOVER or TASKEND back, putting it on the list again. Each is measured in a loop
// (crates/harness/tests/costs.rs), where the round an interrupt lands in can count 6 mct more or
// less, so each cost is the worst seen.
//
// `late` is the most a handler can be taken after its request (load/latency.rs bounds it, E1011
// past it). T4RUPT's SYNCT4 steps TIME4 on at most 12 cs: a run later than that wraps TIME4 to
// 163 s away (T4RUPT_PROGRAM.agc). T3RUPT gets the same: TIME3 keeps counting while it waits, so
// a later run only runs its tasks late, but a whole T4 tick of it is a handler holding the rest
// off for too long. DOWNRUPT has none: past its 2 cs a request merges into the next and
// a word pair is lost, telemetry not flight, so the report says so and nothing fails.
extern interrupt T3RUPT {
    cost: 175mct,
    per_due: { wake: 79mct, disarmed: 53mct, task: 163mct + 42mct * timers },
    late: 12cs,
}

// T4RUPT_PROGRAM.agc runs every 2 cs, in three kinds of run (costs.rs measures each run and
// checks it against its kind's). The 120 ms run, every `tick` (12 cs): DSPOUT sends the lamps or
// a display word, then pinball's tick (PINT4); `cost` is it at its dearest, the scan's longest
// look for the word and the tick starting the DSKY job (the lights test's 5 s and the monitor's
// 0.96 s both running out), or queueing PRO (channel 32 bit 14 down). It measures 254 mct, with
// the DSKY row in a program, which can refuse the start; 9 more is for a row in none, whose start
// goes on to set its word (sched.agc JOBSTRTA). Pinball's work is the DSKY job's. Between two,
// while words wait, 20 ms runs alternate: one that looks for a word to send, at most `send` (the
// scan looks at three entries a run, DSPLOOKS), or finds none and goes back to the 120 ms run;
// then one that turns the relays off, at most `pass`. The load check charges `pass` every 2 cs,
// `send`'s more every 4 cs, and `cost`'s more every 12 cs.
extern interrupt T4RUPT {
    cost: 263mct, every: 2cs, pass: 69mct, send: 164mct, tick: 12cs, late: 12cs,
}

// T5DISP (adapted/t5disp.agc) sets TIME5 on every run: to the wait to the round's next T5 task, or 100 ms with
// none. `cost` is a run with no T5 task; `task` one with it, armed or not, less the task's own code;
// `step` what a run adds when a select left the task's row to step (STCATCH), at its dearest a
// disarm then an arm (costs.rs). A select leaves one step, which this run or CHANJOB's walk takes,
// so the load check charges `step` with each select's walk, not each run.
extern interrupt T5RUPT {
    cost: 57mct, every: 10cs, task: 215mct, step: 266mct,
}

// DOWNRUPT sends the downlist, a word pair each 20 ms (downlink.agc): at most 43 mct, DODOWNTM to
// NOQRSM (runtime.rs measures it), and the 43 for its lead-in and resume that the stub allows.
extern interrupt DOWNRUPT {
    cost: 86mct, every: 2cs,
}

// The downlist's slots a program fills with its own words (downlink.agc's DNTAB, semantics 9.5):
// Luminary's name for each run of them on LMDSASDL, its first slot and its pairs, or, for a slot
// that packs two single words, the word: CDUXD is slot 33's first, CDUYD its second. A
// program's `downlist { RN: nav.r, CDUXD: dap.x }` puts a module var's words there; a slot or
// word no program fills sends zeros. Slots 81 to 84 send what 31 to 34 do, as Luminary's common
// lists have them twice; a word Luminary leaves as garbage has no name.
extern downlist {
    TEVENT: { slot: 13, pairs: 1 },
    UNFC2: { slot: 14, pairs: 3 },
    VGVECT: { slot: 17, pairs: 3 },
    TTF8: { slot: 20, pairs: 1 },
    DELTAH: { slot: 21, pairs: 1 },
    RLS: { slot: 22, pairs: 3 },
    X789: { slot: 26, pairs: 2 },
    RN: { slot: 50, pairs: 3 },
    VN: { slot: 53, pairs: 3 },
    PIPTIME: { slot: 56, pairs: 1 },
    RGU: { slot: 65, pairs: 3 },
    VGU: { slot: 68, pairs: 3 },
    LAND: { slot: 71, pairs: 3 },
    AT: { slot: 74, pairs: 1 },
    TLAND: { slot: 75, pairs: 1 },
    FC: { slot: 76, pairs: 1 },
    LEMMASS: { slot: 78, pairs: 1 },
    TIG: { slot: 80, pairs: 1 },
    PIPTIME1: { slot: 93, pairs: 1 },
    DELV: { slot: 94, pairs: 3 },
    TTOGO: { slot: 98, pairs: 1 },
    // The DAP's: body rates, desired CDUs and rates, accelerations, jet torques, RHC commands.
    OMEGAP: { slot: 31, word: 1 },
    OMEGAQ: { slot: 31, word: 2 },
    OMEGAR: { slot: 32, word: 1 },
    CDUXD: { slot: 33, word: 1 },
    CDUYD: { slot: 33, word: 2 },
    CDUZD: { slot: 34, word: 1 },
    OMEGAPD: { slot: 57, word: 1 },
    OMEGAQD: { slot: 57, word: 2 },
    OMEGARD: { slot: 58, word: 1 },
    RADMODES: { slot: 62, word: 1 },
    DAPBOOLS: { slot: 62, word: 2 },
    POSTORKU: { slot: 63, word: 1 },
    NEGTORKU: { slot: 63, word: 2 },
    POSTORKV: { slot: 64, word: 1 },
    NEGTORKV: { slot: 64, word: 2 },
    LASTYCMD: { slot: 77, word: 1 },
    LASTXCMD: { slot: 77, word: 2 },
    IMODES30: { slot: 79, word: 1 },
    IMODES33: { slot: 79, word: 2 },
    ALPHAQ: { slot: 87, word: 1 },
    ALPHAR: { slot: 87, word: 2 },
    POSTORKP: { slot: 88, word: 1 },
    NEGTORKP: { slot: 88, word: 2 },
    PSEUDO55: { slot: 97, word: 1 },
}

// T6RUPT, KEYRUPT1/2, MARKRUPT, UPRUPT and RADARUPT, which come when they come. T6RUPT's
// run, whose lead-in is the longest, is 40 mct. KEYRUPT1 queues the key and starts the DSKY job
// (pinball.agc), or, with a key's answer waiting for the display slot or the key bucket full, only
// queues it: at most 98 mct more, KEYRUPT1 to RESUME (runtime.rs measures it), so 138.
// RADARUPT's RADAREAD, which keeps a landing radar reading (hardware.agc), takes 49 of the 73.
extern interrupt stub {
    cost: 138mct,
}

// TIME1, TIME3, TIME4 and TIME5 each take a cycle every centisecond, and TIME1's overflow into
// TIME2 one more (agc_engine.c's counters).
extern counters {
    cost: 1mct, every: 1cs, clocks: 4, overflow: 16384cs,
}
