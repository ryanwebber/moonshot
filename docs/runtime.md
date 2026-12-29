# The runtime

The runtime is the Luminary099 code a Moonshot program runs on: the Executive, the Waitlist, the
restart path and its phase tables, alarms and aborts, and the T3, T4 and T5 interrupts. It's
assembly, in `runtime/`, assembled with each program by yaYUL. This document says what's in it,
what a program must supply, how the compiler calls it, and where it departs from Luminary and from
[architecture.md](architecture.md) section 8.

1. [What's in `runtime/`](#1-whats-in-runtime)
2. [Memory](#2-memory)
3. [What a program supplies](#3-what-a-program-supplies)
4. [Calling the runtime](#4-calling-the-runtime)
5. [The interface file](#5-the-interface-file)
6. [Departures from Luminary](#6-departures-from-luminary)
7. [The scheduler](#7-the-scheduler)
8. [Tests](#8-tests)

---

## 1. What's in `runtime/`

| Path | What it is |
|---|---|
| `runtime.agc` | The file a program includes, first. It includes the rest in order. |
| `luminary/` | Luminary099's files, cut to what the runtime uses, with Luminary's labels, comments and page markers. Each file's header says what was cut. A line changed for Moonshot carries a `MOONSHOT` comment. |
| `adapted/` | The five adaptations, one file and one commit each (table below). |
| `erasable.agc` | Luminary's erasable assignments, cut to the registers the runtime uses, in Luminary's order. |
| `constants.agc`, `stubs.agc` | Constants Luminary kept elsewhere, and handlers for the interrupts whose Luminary programs aren't here yet (they resume). |
| `clock.agc` | `CLOCKNOW`, for `$clock::now`. |
| `check.agc` | `CHKFAIL`, where compiled code goes when a runtime check fails. |
| `abort.agc` | `ABTSTAGE` and `ABTCOMIT`, for `goto abort`: stage what `FAILREG` will hold with the code, then, in the save, copy it in and light PROG (section 6). |
| `interface.moon` | What the compiler knows about all of it (section 5). |
| `runtime-jobs.agc`, `sched/` | The runtime under the scheduler, which replaces the Executive, the Waitlist and the restart path (section 7). |

The source is virtualagc's `Luminary099`, at the commit `scripts/install-agc-tools.sh` pins.

| Adaptation | File | What it changes |
|---|---|---|
| 1 | `phschngx.agc` | `PHSCHNGX`: a `PHASCHNG` that leaves interrupts as its caller had them. |
| 2 | `save.agc` | `SAVE` and save-pending words: the restart path redoes a save a GOJAM interrupted (`REDOSAVS`). |
| 3 | `escalate.agc` | A group restarted `RSTLIMIT` times with no save, or a fresh start that never finishes, aborts with alarm 1110. |
| 4 | `t5disp.agc` | `T5START`/`T5STOP`: a program task on T5RUPT that survives a restart. |
| 5 | `latch.agc` | `ENGINEON`/`ENGINOFF` latch the engine discretes, and every restart path re-issues them (`RELATCH`). |

Each adaptation's file header says why Luminary's code doesn't do it, and its test in
`crates/harness/tests/runtime.rs` fails on unmodified Luminary.

## 2. Memory

**Fixed memory.** The runtime takes banks 00 to 04. Banks 02 and 03 are fixed-fixed and hold
everything called from interrupts or without `BANKCALL`. Bank 00 holds `DELAYJOB`, which Luminary
says must stay there. Bank 01 holds the Executive's and the Waitlist's switched parts and the
restart routine, beside the program's restart tables (section 3). Bank 04 holds the rest of the
switched code: Luminary spread it over banks 06, 10, 13, 14, 16 and 25. The program's code goes in
banks 05 to 43.

**Erasable memory.** The runtime takes:
- unswitched erasable from 0 up to `END-UE` (0753 today): the hardware registers, the interrupt
  temporaries, the core sets, the VAC areas, the phase tables, the save-pending words and
  restart counts, and the scheduler's words (section 7);
- the self-check words at 1357-1377, which Luminary puts there;
- E3 from 1400 to 1451: the Waitlist lists, the restart save area and the `PHSNAME`/`PHSBB` pairs.

The rest is the program's. Program erasable starts at `SETLOC END-UE`, and the compiler allocates
around the runtime's. A switched-erasable bank other than E3 is entirely the program's.

## 3. What a program supplies

A program includes `$runtime/runtime.agc` first, from a directory where `runtime/` is the runtime,
and then defines:

| Symbol | What it is |
|---|---|
| `RSTLIMIT` | An `EQUALS`: how many restarts a group may have with no save in between before it aborts (semantics 10.3). 3 unless the program says otherwise. |
| `CHKPOL` | An `EQUALS`: what `CHKFAIL` does once it has recorded a failed check's code. 0 aborts the program (`TC EXIT`); 1 returns past the code and goes on. |
| `PROGSTRT` | The fresh start's program set-up: it starts the program's jobs and tasks and sets their restart groups. It's entered through `BANKCALL` under `INHINT`, must leave interrupts inhibited, and ends with `TCF SWRETURN`. |
| `PROGSAFE` | The program's safe state (semantics 10.2), run first on every abort, under `INHINT`, through `BANKCALL`. It ends with `TC Q`, or `TCF SWRETURN` from another bank. |
| `SIZETAB` | The restart tables, in bank 01 after `SETLOC RESTART`, in Luminary's format: twelve entries, a 2SPOT and a 3SPOT for each of the six groups, then the spots. A group with no restarts points both entries at `NOSPOT`, an `EQUALS` the program defines. |
| `EXIT` | Where a test program ends. The harness stops there. |

A compiled program gets these from the compiler's template, `crates/compiler/src/program.agc.in`:
`RSTLIMIT` 3, `CHKPOL` from the compiler's error policy (0, abort, unless `--on-error=continue`), a `PROGSTRT` that sets group 1 to phase 3 with `PHSCHNGX` and starts `SYSMAIN` as a `NOVAC` job at priority 20, a
`PROGSAFE` that does nothing, and restart tables with group 1's 3SPOT entries (phase 3 restarts
`SYSMAIN`, phase 5 and up each a state's entry, then `SYSABORT` if the program has a `goto abort`, then `SYSEXIT`, all
as `NOVAC` jobs at priority 20; the phase is 7 bits, so phase 127 is the last and a program has
at most 63 restart points, E0817) and every other group at `NOSPOT`. Each `goto`'s save routine,
and `SYSSAVE0` for `done` (the last phase, whose restart goes to `SYSEXIT`), is the only other
place the program changes phase (docs/ir.md, "A `goto`"). It also has what
compiled code uses beside the runtime: `AGREE` (Luminary's `ALSIGNAG`), which makes the words of
the `dp` in A and L agree in sign, `LIMIT`, which replaces it with the largest value of its sign
(the saturated value of a failed or `saturate`d operation), `SLEEPUNT`, which sleeps the job
until the time in A and L (the wait at the entry of a state a `goto … at` or `after` enters: `DELAYJOB` from the time left, in steps of at most
160 s since `DELAYJOB` waits at most 162.5, so it never wakes early, and a time already past
returns at once), and the test words `ASSRTVAL`, `TESTW0` to `TESTW15`, and `TESTEND` and `TESTFAIL`
(how `$tests::pass` or `$tests::fail` ended the program). Its code and
constants go in bank 05, so for now a compiled program must fit in one bank; bank placement lifts
that. `crates/agc/src/runtime.rs` lists the symbols compiled code may name (`agc::runtime::Symbol`),
and the harness checks them against the runtime's listing and the interface.

PROGSTRT may change phases directly with `PHSCHNGX`. Everywhere else a phase change goes inside a
save routine (section 4), because Luminary writes `PHASE` and `-PHASE` apart and a GOJAM between
the two is alarm 1107 and a fresh start, which loses every group. PROGSTRT is safe without one:
until it returns the restart path does the whole fresh start again (adaptation 3).

So every phase change a compiled program makes outside PROGSTRT, and every `$runtime::phase_change`,
must be inside a save: that is the compiler's obligation, not the runtime's. The runtime cannot
check it. A LIR verifier check will, once the lowering exists (phase 1a).

## 4. Calling the runtime

**Calling sequences.** Each routine's header gives its calling sequence: the TC, what goes in A
and L, and the words after the TC (an `OCT`, a `DEC`, a `2CADR`). Section 5 says how the interface
file records them. The compiler places a `BANKCALL` when the routine and its caller are in
different switched banks, from the addresses in the listing. yaYUL accepts a plain `TC` into
another switched bank without a word: it lands at the same address in the caller's bank.

**Interrupts.** A routine either needs `INHINT` and leaves it (`SAVE`, `PHSCHNGX`, `ENGINEON`,
`T5START`), doesn't care (`CLOCKNOW`, `T5STOP`), does its own `INHINT` and returns still inhibited
(`NOVAC`, `WAITLIST`), or returns with interrupts enabled (`ALARM`, `DELAYJOB`, and Luminary's own
`PHASCHNG`). Inside an interrupt none of this matters: the hardware holds off interrupts until
`RESUME` whatever `RELINT` does.

**Interrupt temporaries.** `PHSCHNGX`, the Executive and the Waitlist use the ITEMP and RUPTREG
temporaries. A task may call them, as Luminary's do, but must not hold anything in those registers
across the call.

**Saves.** A save (semantics 6.1) is a routine of its own: the copy of staged values, then
`PHSCHNGX` to the new phase, then `TCF SWRETURN`. It must be idempotent, lie in banks 00-37 (a
CADR reaches no further without a superbank) and not start at 37,3777, whose CADR is -0. It runs
with the caller's EBANK, and may change it. A job or a task saves with:

```
		INHINT			(STAGING IS COMPLETE)
		CAF	CADR		(OF THE SAVE ROUTINE)
		TC	SAVE
		DEC	G		(THE GROUP, 1-6)
		RELINT			(RETURNS HERE, STILL INHIBITED; A TASK HAS NO RELINT)
```

A task's save can interrupt a job in the middle of a `BANKCALL`, whose return is in `BUF2`, and
the routine is called through `SWCALL`, which uses `BUF2` too. `SAVE` keeps the job's `BUF2`
across the routine (in `SAVBUF`), so the job doesn't return into `SAVE`.

**T5RUPT.** A program task on T5RUPT is started with `T5START` (A holds the period as a TIME5
setting, 40000 minus centiseconds, and a `2CADR` of the task follows) and stopped with `T5STOP`.
The task runs in the interrupt, with its 2CADR's BBANK, and ends with `TCF RESUME`.

**Outputs.** `ENGINEON` and `ENGINOFF` set the engine discretes and their latch, `ENGONFLG`,
together. Every restart re-issues the latch.

## 5. The interface file

`runtime/interface.moon` is the only description of the runtime the compiler uses
(architecture.md section 8). It's Moonshot syntax with two extra forms, accepted only in this file.

```moonshot
extern fn $clock::now() -> time {
    label: "CLOCKNOW", cost: 7mct, contexts: any,
    interrupts: any, result: AL,
}

extern output $dps::engine_on() {
    label: "ENGINEON", cost: 21mct, contexts: [job, interrupt],
    interrupts: inhibited, latch: "ENGONFLG",
}

extern fn $runtime::save(routine: Cadr, group: int) {
    label: "SAVE", contexts: [job, interrupt, pinball],
    interrupts: inhibited, pass: { routine: A, group: inline },
}
```

- **`extern fn name(params) effects -> T { fields }`** declares a routine. The name is the one a
  program writes, with its module (`$clock::now`), or bare for an intrinsic (`alarm`). Its effects
  are written as a sub's are (semantics 6.4): `once` between `)` and `->` if repeating a call does
  more, nothing if it's repeatable. None is `once` yet. A call deferred to the next save, such as
  `$waitlist::schedule` from a job, is an open question (semantics 17.3). `$runtime::` entries
  never say `once`: the analyses see the `goto`, `start` or `done` they lower, not the call.
- **`extern output name(params) { fields }`** declares an output (semantics 13): like a function,
  but a program may command it from one context only, and the runtime re-issues it on restart.
  Declarations that name the same `latch` are one output.
- **`$runtime::`** names the calling sequences that lowering emits for `goto`, `start`, `done`,
  saves, waits and aborts. A program can't write them.

The fields, in this order:

| Field | Values | Required | Meaning |
|---|---|---|---|
| `label` | a string | always | The routine's label in the runtime. |
| `cost` | `Nmct` | no | The cost in memory cycles from the calling `TC` through the return to the instruction after the calling sequence. Given only where it's fixed; phase 5 bounds the rest. |
| `contexts` | `any`, or a list of `job`, `interrupt`, `pinball`, `restart` | always | Semantics 8.4: where it may be called. |
| `interp` | `true` | no | It uses the interpreter, and so needs a VAC area. Written only when true; none does yet. |
| `interrupts` | `any`, `inhibited`, `inhibits`, `releases` | if it returns | Section 4: `inhibited` means the caller must hold `INHINT` and gets it back; `inhibits`, that it returns inhibited however it was called; `releases`, that it returns with interrupts enabled. |
| `pass` | `{ param: place, … }` | if it has parameters | Where each argument goes: `A`, `L`, `AL` (a double in A and L), `inline` (one word after the `TC`) or `inline2` (two, a `2CADR`). Inline words follow the `TC` in the order the parameters are written. |
| `result` | `A`, `AL` | if it returns a value | Where the result comes back. |
| `returns` | `false` | no | It never returns (`ENDOFJOB`, `TASKOVER`, `POODOO`). |
| `latch` | a string | outputs only | The erasable word or flag that holds the commanded value. |

Every `cost` is trusted, so the report lists it, and a harness test
(`the_interface_matches_the_runtime`) measures each on yaAGC so a declaration can't drift from the
code. The same test checks that every `label` is in the assembled runtime. A routine that returns
with `TC Q` pays 2 MCT for it: `TC Q` jumps to Q, location 2, whose contents run as a `TC` back
to the caller.

Types the language doesn't have yet are the interface's own: `Cadr` (a save routine), `Phase`
(a phase, as `PHSCHNGX`'s `OCT`), `Job`. The compiler has the real parser; the test reads just the
labels and costs.

## 6. Departures from Luminary

Beyond the adaptations, the cuts change these behaviours. Each is marked `MOONSHOT` in the source.

- **A fresh start starts the program.** Luminary went to P00 and waited for a V37. The runtime
  calls PROGSTRT (section 3), and with no group active the restart path idles, where Luminary set
  phase 4.33 and flashed V37 for the crew.
- **A GOJAM in a fresh start does it again.** Luminary's restart tables say nothing about a fresh
  start under way, so a GOJAM in the middle of PROGSTRT would restart only the groups it had set
  up. `FSTRTPND` counts fresh starts begun until PROGSTRT returns; while it's set, the restart path
  does the fresh start again, up to `RSTLIMIT` times, then aborts with 1110 (adaptation 3).
- **Aborts run PROGSAFE.** `GOPOODOO` calls the program's PROGSAFE before it ends the groups
  (semantics 10.2). It doesn't set Luminary's phase 4.35: the restart tables are the
  program's, so the runtime has no spot of its own. A restart in the middle of an abort resumes the groups as they
  were, and the program meets its abort again.
- **`goto abort` is a save, not `POODOO`.** Luminary's `ABORT` records its code with `ALARM` and
  goes to P00 at once; a GOJAM between the two records it again, or not at all. The state calls
  `ABTSTAGE` with the code after the call (an `OCT`), which works out in `ABTREG` what `FAILREG`
  will hold, appending as `ALARM` does, and returns past the code. Running it again starts from
  the same `FAILREG`, so it stages the same words. The save routine then calls `ABTCOMIT`, which
  copies `ABTREG` into `FAILREG` and lights PROG (`DSPTAB +11D`, as `PROGLARM` does), and changes
  to the `SYSABORT` phase, so a GOJAM in the routine runs it again and one after it runs only
  `SYSABORT`. That runs PROGSAFE and, until phase 4 brings P00, ends at the test runtime's `EXIT`.
  `ABTREG` is three words of unswitched erasable, after `FSTRTPND`. `goto restart` is Luminary's
  `BAILOUT`, as Luminary has it.
- **Alarm 1110** is new: a restart loop or a fresh start that never finishes.
- **Power-up records no alarm.** At power-up the phase tables are all zero, which Luminary takes
  for a failure: alarm 1107 and a fresh start, after which the crew's DSKY fresh start (`SLAP1`)
  cleared `FAILREG`. The runtime has no crew, so the first restart since erasable was all zero
  (`REDOCTR` is 1) does the fresh start with no alarm, and `FAILREG` starts empty. A later 1107 is
  still recorded.
- **Failed checks.** `CHKFAIL` records a code as `ALARM` does: the first in `FAILREG`, the second
  in `FAILREG +1`, the latest in `FAILREG +2`, with bit 15 once there have been more than three.
  The compiler's codes are 03001 to 03005. A fresh start after a restart keeps `FAILREG`, as in
  Luminary, so it still says why.
- **No DAP.** `DAPIDLER` is an idler, and T5RUPT dispatches to the program's task (adaptation 4).
  T4RUPT keeps only its clock; it drove the DSKY relays and the IMU, which the runtime doesn't
  have yet.
- **No interpreter, pinball or displays yet.** `INTRSM` aborts with 1102, since no job can be
  interpretive. The display jobs the restart path starts (`INITDSP`, `DSPMMJB`) just end.
- **Save routines are limited to banks 00-37**, and their EBANK is the caller's (section 4).

## 7. The scheduler

`runtime/runtime-jobs.agc` is the runtime under the jobs proposal
([jobs-and-scheduler.md](proposals/jobs-and-scheduler.md) sections 3 and 4): `runtime.agc` with
`runtime/sched/` in place of Luminary's Executive, Waitlist, restart tables and restart path.
Phase 4 step 1a built it and tests it with hand-written programs; the compiler still targets
`runtime.agc` until step 1b lowers to this one. This section is that interface: what 1b emits,
and the words it lays out.

| File | What it is |
|---|---|
| `sched/sched.agc` | Dispatch: `CHANJOB`, the yield, sleeps, `OWNWORD`, the end of a job, the requests a save applies to jobs, the idle loop. |
| `sched/timers.agc` | The timer list on T3: task requests, `SLEEPJOB`, `T3RUPT`, `TASKOVER`, and `RESUME`, the exit of every interrupt. |
| `sched/save.agc` | `SAVE` and `REDOSAVS`, with a save-pending word per job. |
| `sched/restart.agc` | The restart and fresh-start paths and 1a's abort path. |

### What a program supplies

Instead of section 3's `PROGSTRT` and `SIZETAB`, a program on the scheduler defines:

| Symbol | What it is |
|---|---|
| `NJOBS`, `NTASKS` | `EQUALS`: how many job rows and task rows. Row 1 is `MAIN`. `NTASKS` may be 0, with a bare `TASKTAB EQUALS` to give the table its label. |
| `RSTLIMIT`, `CHKPOL` | As in section 3. |
| `JOBTAB` | The job table, in fixed-fixed: 4 words a row, row N at `JOBTAB +4(N-1)`: the priority (`DEC`, 0 to 16383, higher runs first; `CHANJOB` never picks a negative one, so 1b must reject it), the slot (`ADRES`), the number of restart points (`DEC`), and the resume table (`GENADR`). |
| resume tables | In fixed-fixed: one per job, a `2CADR` per restart point, point k at `+2(k-1)`. Point 1 is the job's start. The 2CADR's EBANK is the one the job runs with. |
| `TASKTAB` | The task table, in fixed-fixed: 3 words a row: the task's `2CADR`, then its timer entry (`ADRES`). |
| `JWORD` | `NJOBS` words of unswitched erasable: each job's resume word. |
| `JSAVE` | `NJOBS +1` words: the save-pending words. `JSAVE` is the interrupt context's, shared by every task's end save; `JSAVE +N` is job row N's. |
| `JCOUNT` | `NJOBS` words: each job's GOJAMs, as the running root, since its last save. |
| slots | 16 words of unswitched erasable per job, which `JOBTAB` names. |
| task entries | 5 words of unswitched erasable per task, which `TASKTAB` names. |
| `PROGINIT` | The fresh start's set-up, after the scheduler's words are zeroed: it may start jobs and arm tasks as a save routine does. Entered through `BANKCALL` under `INHINT`, it leaves interrupts inhibited and ends with `TCF SWRETURN`. `MAIN` starts after it. |
| `PROGSAFE`, `EXIT` | As in section 3. |

The tables must be in fixed-fixed because the dispatch and the restart path read them with
`INDEX` from banks 02, 03 and 01.

### The words

| Word | Values |
|---|---|
| resume word (`JWORD +N-1`) | 0: ended or never started. 1 to the job's number of points: resume there after a restart. `JSNEW` (`BIT14`): started, not yet entered; `CHANJOB` enters it at point 1, writing 1 first. |
| save-pending word | 0, or the CADR of the save routine under way. |
| slot | +0 to +11D: the core set (`LOC` at +8D, `BANKSET` at +9D). +12D to +15D: the job's wake entry, the first 4 words of a timer entry. |
| timer entry | +0, +1: the due time, absolute, as `TIME2`, `TIME1`. +2, armed: 0 disarmed, N a job row's wake, -M task row M's. +3, link: 0 off the list, else the next entry, or -1 at the end. A task's entry only: +4, its GOJAMs as the running root since its last run ended. |

A save routine sets a job's restart point by writing its resume word (`CAF TWO` / `TS JWORD +N-1`).
A job's wake entry is armed only while the job sleeps; a task's entry is armed while the task is
due, and stays armed, off the list, while it runs.

### Calling sequences

Each file's header has them in full. The yield, the sleeps and `ENDOFJOB` inhibit interrupts themselves and never return to an inhibited caller; everything else needs `INHINT` and returns with it.

| From | Call | What it does |
|---|---|---|
| a job | `CCS NEWJOB` / `TC CHANG1` | Yield to a job that outranks it. Loses A, L and Q. |
| a job | `TC OWNWORD` / `DEC N` | The test at a save's call site, before and after `SAVE`: a word of 0 ends the job, `JSNEW` sends it to its start, anything else returns, still inhibited. |
| a job | `DCA` due / `TC SLEEPJOB` | Sleep until the due time, then go on at the return. Tests the word as `OWNWORD` does. |
| a job | `TC JOBSLEEP` | Sleep until a `JOBWAKE`. |
| a job | `TC ENDOFJOB` | Done: word 0. |
| a job | `CAF` cadr / `TC SAVE` / `DEC N` | A save (below). |
| a task | `CAF` cadr / `TC SAVE` / `DEC 0` | Its end save, then `TCF TASKOVER`. |
| a save routine, `PROGINIT` | `TC JOBSTART` / `DEC N` | `JSNEW` over a 0, otherwise nothing. |
| a save routine | `TC JOBSTOP` / `DEC N` | Word and count 0, wake disarmed. |
| a save routine | `TC JOBWAKE` / `DEC N` | Wake N if it sleeps. |
| a save routine, `PROGINIT` | `DCA` due / `TC TASKARM` / `DEC M` | Arm task M for the due time, unless it's armed. |
| a save routine | `DCA` due / `TC TASKAT` / `DEC M` | Arm task M for the due time, armed or not: a periodic task's end save. |
| a save routine | `TC TASKDSRM` / `DEC M` | Disarm task M. |

A save routine is straight-line, entered through `SWCALL` under `INHINT`, ends at `SWRETURN`, and
reads no word it writes, so `REDOSAVS` can run it again from the top after a GOJAM and get the
same answer. Every request above keeps to that, so a save may make any number of them. A job's
save is wrapped in `OWNWORD`, because another save, a task's, may have stopped or restarted the
job in the meantime; and an interrupt that zeroes the running job's word, or sets it to `JSNEW`,
returns the job to `OWNEND` instead of the interrupted instruction (`RESUME`). Code that runs with
interrupts on holds none of the scheduler's words, so that is safe anywhere. 1b's code must keep
that invariant; `jobs-rupt.agc` fails if `SAVE` stops keeping `BUF2` or `RESUME` stops redirecting.

### The timer list

Armed entries are linked in order of due time, then of armed word, highest first: entries due
together run job wakes first, then tasks in row order, whatever order they were armed in. The
restart relinks every armed entry, so an order that depended on arming would change across a
GOJAM; this one doesn't. T3 is set for the head, or 16000 cs on when that is further. Due times
compare modulo 2^28, so any two may be up to half the clock's range apart.

### Restarts

A GOJAM enters `GOPROG`; `BAILOUT` and an abort's restart enter `ENEMA`. The restart:
1. re-initialises the counters, T5 and the latched outputs, empties the timer list (every link 0)
   and disarms every job's wake;
2. finishes a whole-program abort under way (`ABTALL`, below);
3. goes on with a fresh start already under way (`FSTRTPND`), up to `RSTLIMIT` times, then
   aborts the program with 1110;
4. finishes the abort path if it was under way (`ABTPND`); otherwise, after a GOJAM, counts one
   against the running root (`RUNROOT`) unless it has ended with no save pending, and past
   `RSTLIMIT` ends it through the abort path with 1110. A job's count is `JCOUNT`, zeroed by each
   save of its own that completes; a task's is its entry's +4, zeroed when a run of it ends. The
   count comes before the save is redone, and `RUNROOT` is cleared only after, so a save that
   crashes every time is counted too;
5. redoes the pending save;
6. walks the jobs: a word of 1 to the number of points puts that point's 2CADR in the slot; `JSNEW`
   and 0 are left as they are;
7. walks the tasks, relinking each armed entry;
8. sets T3 and dispatches.

A word out of range, an entry armed as another's, or more than one pending save is corruption:
alarm 1107 and a fresh start, counted in `FSTRTPND` before the alarm, so a GOJAM in it makes the
fresh start again without recording 1107 twice. The first GOJAM after erasable was all zero is
power-up, a fresh start with no alarm. A fresh start zeroes every word, slot and entry, calls
`PROGINIT` and starts `MAIN`. A job that sleeps when a restart comes resumes at its restart point
with its wake disarmed: the point's code sleeps again if it must.

**The abort path.** 1a's, for escalation, stages the alarm, sets `ABTPND` to the root it ends (job
row N, or task -M), records the alarm, ends the root with its pending save, which may be what
crashes, and clears `ABTPND`, so a GOJAM anywhere in it finishes it once. A job is ended, a task
disarmed. It doesn't run `PROGSAFE`: only the root ends.

**Aborting the program.** `POODOO` runs `PROGSAFE`, then `V37KLEAN`, which ends every job, disarms
every task and drops every pending save, as section 6 says; the restart that follows finds nothing
to run. `ABTALL` keeps such an abort under way until `V37KLEAN` is done: set, a restart skips
everything else, records the staged alarm, runs `PROGSAFE` and `V37KLEAN` again and dispatches to
the idle loop, so a GOJAM partway never resumes the rows not yet ended. `V37KLEAN` sets it on entry
from `POODOO`, staging `FAILREG` as it is, since `ALARM` has recorded the code already, and clears
it last. A fresh start that never finishes stages 1110 and sets it itself. From `POODOO`'s `ALARM`
to the moment `V37KLEAN` sets `ABTALL` a GOJAM is still an ordinary restart: the job that called
`POODOO` resumes, meets its fault again and records the alarm a second time. A whole-program
abort that 1b lowers must stage its alarm and set `ABTALL` before anything else, leaving the gap
to `POODOO`. `PROGSAFE` may run more than once, so it must be repeatable.

**What it costs.** The relinks are the restart's main cost, each a walk of the list: with seven
tasks armed, a GOJAM to dispatch is about 1440 MCT, 17 ms, and a task due in that time runs that
late.

**Not yet.** The idle loop ends the run at `EXIT` when no job is ready and the timer list is
empty, without looking at the T5RUPT task (`T5PROG`): nothing arms one until the DAP does, in
phase 9, which must add it to the test. Escalation counts only GOJAMs; a software restart
(`ENEMA`) counts nothing.

### Memory

The scheduler adds 24 words of unswitched erasable after `ABTREG` (`CURJOB`, `RUNROOT`, `TMRHEAD`,
`ABTPND`, `ABTALL` and temporaries), so `END-UE` is 0753 for both runtimes. The words above are the
program's, from `SETLOC END-UE` on.

## 8. Tests

`tests/runtime/` holds one assembly program per test, and `crates/harness/tests/runtime.rs` runs
them on yaAGC: a job that sleeps and wakes, a Waitlist task, two priorities, a GOJAM in the middle
of each, the restart path resuming every group, one test per adaptation, the interface check, and
Checkpoint C's sweep. The sweep (`two_jobs_and_a_task_survive_a_gojam_at_every_cycle`) runs
`tests/runtime/sweep.agc`, two jobs and a task in three restart groups, once for each cycle from
power-up to EXIT with a GOJAM at that cycle, and checks every run ends as an undisturbed one does.
By default it runs a smoke test, every 64th cycle and the cycles either side of each restart-path
label, in a few seconds; `MOONSHOT_SWEEP=full` runs every cycle, in about a minute, and CI sets it ([testing.md](testing.md)).

The scheduler's programs are `tests/runtime/jobs-*.agc`, run by
`crates/harness/tests/scheduler.rs`: booting and ending, priorities and yields, the timer list's
order and times (and after a GOJAM in the middle of an insert), `OWNWORD` at each place a job
meets its own word, a task interrupting a job in `BANKCALL`, a far bank or `CHKFAIL` and
leaving it or stopping it there, a save redone after a GOJAM with its word already written, corruption,
escalation and the abort path under GOJAM, a save that crashes every time and a task that crashes
every run, restarts that make progress, a fresh start that never finishes and a GOJAM at every
cycle of its abort, a GOJAM at every cycle of `V37KLEAN` after a `POODOO`, and a sweep of two
jobs and a task (`jobs-sweep.agc`) with a GOJAM at every cycle under `MOONSHOT_SWEEP=full`.
A test here assembles with `runtime-jobs.agc`, not `runtime.agc`.

Writing one of these by hand: [testing.md](testing.md) lists the yaAGC and yaYUL traps that
catch hand-written programs out.
