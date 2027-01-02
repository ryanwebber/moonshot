# The runtime

The runtime is what a Moonshot program runs on: the scheduler (jobs, the timer list on T3, saves
and the restart path), Luminary099's interrupts, alarms and aborts, and the T4 and T5 interrupts.
It's assembly, in `runtime/`, assembled with each program by yaYUL. This document says what's in
it, what a program must supply, how the compiler calls it, and where it departs from Luminary and
from [architecture.md](architecture.md) section 8.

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
| `sched/` | The scheduler, the jobs proposal's ([jobs-and-scheduler.md](proposals/jobs-and-scheduler.md) sections 3 and 4), in place of Luminary's Executive, Waitlist, restart tables and restart path (section 7). |
| `adapted/` | Two of Luminary's routines changed for Moonshot, one file each (table below). |
| `pinball/` | Luminary's pinball (`PINBALL_GAME_BUTTONS_AND_LIGHTS`, `DISPLAY_INTERFACE_ROUTINES`, `KEYRUPT`), cut down and run in the DSKY job, in banks 40 and 41 (section 6). |
| `erasable.agc` | Luminary's erasable assignments, cut to the registers the runtime uses, in Luminary's order, and the runtime's own words. |
| `constants.agc`, `stubs.agc` | Constants Luminary kept elsewhere, and handlers for the interrupts whose Luminary programs aren't here yet (they resume). |
| `supcall.agc` | `SUPCALL`/`SUPRTN`: a job calls a routine in banks 40 to 47 with the superbank bit set, and gets its banks back (section 2). |
| `clock.agc` | `CLOCKNOW`, for `$clock::now`. |
| `check.agc` | `CHKFAIL`, where compiled code goes when a runtime check fails. |
| `abort.agc` | `ABTSTAGE`, `ABTGO` and `ABTCOMIT`: an abort that records its alarm once and selects the abort program (section 6). |
| `interface.moon` | What the compiler knows about all of it (section 5). |

The source is virtualagc's `Luminary099`, at the commit `scripts/install-agc-tools.sh` pins.

| File | What it changes |
|---|---|
| `adapted/t5disp.agc` | `T5DISP`: T5RUPT runs the program's T5 tasks in turn, a round of slots from `T5ROW`, while each entry is armed, and on after a restart; `T5SEL`, the select's step of the T5 rows. |
| `adapted/latch.agc` | `ENGINEON`/`ENGINOFF` latch the engine discretes, and every restart path re-issues them (`RELATCH`). |

Each file's header says why Luminary's code doesn't do it, and its test in
`crates/harness/tests/runtime.rs` fails on unmodified Luminary.

## 2. Memory

**Fixed memory.** The runtime takes bank 00 and most of banks 01 to 04. Banks 02 and 03 are
fixed-fixed and hold what compiled code calls or an interrupt enters, and the interpreter's
dispatch (Luminary's `INTERPRETER.agc`), beside the program's job, task and program tables
(section 3). Bank 00 and part of bank 01 hold the rest of the interpreter, which switches `FBANK`
to them itself. Bank 01 also holds the interrupts (T4RUPT with the display's `DSPOUT`, the
keys, the radar's and the downlink's), the bodies of `SAVE`, `RESUMEGO`, `CHANG2`, `JOBSLEEP`,
`JOBWAKE` and `JOBOUT`, and the fresh start's zeroing (`FRESHGO`), reached with `POSTJUMP`; bank
04 the timer list, `T3RUPT`, the select and its steps and row clears, the restart path, `REDOSAVS` and the DAP
idler. Fixed-fixed stubs switch `FBANK` to them, as Luminary's did for its EXEC and WAITLIST.

The superbank bit (channel 7's 0o100) maps `FBANK` 30 to 37 to banks 40 to 47, which no program
code is in (`agc::runtime::SUPER_FIXED` lists the runtime's words there). Interrupts don't save
channel 7, so only job-context code goes there: one that ran with the bit set would have to put
it back itself, as `T3RUPT` does for a task. Pinball has banks 40 and 41: the DSKY job calls it
through `PINJKEY` (`PINCALL`) in fixed-fixed, which switches to it, and `PINRTN` switches back.
Bank 42 holds the scheduler's dispatch (`CHANJOB1`, `JOBIN` and the idle loop), entered through
`JOBPARK0` in fixed-fixed, which sets the bit, and the landing radar's requests (`LRREQ`,
`LRMOVE`), called through `SUPCALL`: A holds the routine's `CADR`, L passes through to it, and it
returns by `TC Q` to `SUPRTN`, which puts the caller's banks and superbank back. `SUPCALL` keeps
them and the return in `BUF2`, as `BANKCALL` does, so a routine it calls can't `BANKCALL`,
`PINCALL` or `SUPCALL`. The dispatch leaves through `SUPDXCHZ`, which sets the job's superbank, or
`CHJGO` in fixed-fixed, which clears it before reading a resume table, and a GOJAM's restart
clears it (`DSPRST`). A job that leaves the CPU saves its core set first (`JOBOUT`, in bank 01),
so that the channel 7 write is paid once a switch, not on the way out too.
After a `BANK 4x` section, the source sets `SBANK= LOWSUPER`, as yaYUL takes its superbank for
every later `2CADR` from the last `BANK`.

The program has banks 05 to 37 and what's left of 01 for its code (the runtime fills 04), and room in
02 and 03 for `EXIT`, `AGREE`, `LIMIT` and its tables. `agc::runtime::RUNTIME_FIXED` is the runtime's words
in banks 00 to 04, and every program test checks the compiler's count of each bank against yaYUL's
usage table. A bank holds 1023 words, not 1024: yaYUL puts a word of its own (the bank's "bugger
word", a checksum) after the last, and bank 37 has one less again.

The compiler places the code (`crates/compiler/src/banks.rs`): each state, `run` and sub whole in
one bank, with its constants, its CADRs and the far addresses it uses, and each job's resume table
in a bank of its own choosing, like the rest. It fills banks 05 to 37, then 04 and 01, in turn,
each part in the bank it's on or the next. A jump or call to another bank is a far transfer:
`EXTEND; DCA FARSnn +k; DXCH FBANK`, where `FARSnn` is the bank's table of `2FCADR`s, which sets
the bank and jumps at once. A sub that any caller reaches from another bank is far: its prologue
keeps the caller's bank and return (`DXCH`) and it returns with the same `DXCH FBANK`. yaYUL
refuses a CADR of fixed-fixed, so code in fixed-fixed is reached with a plain `TC` or `TCF` from
any bank. A program that doesn't fit is E0819, from the compiler, with its largest parts; a job
has at most 511 restart points, a bank's worth of 2CADRs (E0817). Bank 03 is the tightest: the report's `Fixed:` line gives the words its tables have left, and bank 02's, and a program past either is E0819 too.

**Erasable memory.** The runtime takes:
- unswitched erasable from 0 up to `END-UE` (0272 today): the hardware registers, the interrupt
  temporary `ALARM` uses, the running job's core set, `FAILREG` and the display table,
  `SAVE`'s words and the fresh-start count, `ABTREG`, the scheduler's words (section 7) and
  the landing radar's last reading and antenna journal (`LRSTAT` to `LRPOSJ`, runtime/hardware.agc);
- `LST1`, the first word of E3, which the interrupt lead-ins and the restart path name as their
  `EBANK=`;
- pinball's 80 words, the last of E7 (`PINE7` at 03660): it runs in the DSKY job, and KEYRUPT1
  and T4RUPT's tick queue keys and count there, each with `EBANK` set to E7; every restart clears
  its first 35 (section 6).

The rest is the program's. Program erasable starts at `SETLOC END-UE` and ends below `LST1` at
01400: 582 words (`agc::runtime::PROGRAM_ERASABLE`, which a harness test keeps equal to `END-UE`).
The compiler allocates the test words, each job's words (resume word, save word, count and slot)
and every workspace there, and `moonshot report` counts them. A program that needs more is E0818:
yaYUL only warns about it and puts every word past 01377 at 01377, so nothing else would catch
it.

The switched-erasable banks are the program's too: E3 after its first word (255 words), and E4
to E6 (256 each) and E7 up to the downlist's index and pinball's 79 words (174), `agc::runtime::SWITCHED_ERASABLE`. Code reaches a bank at 01400-01777 with
`EBANK` set to it, and yaYUL checks none of it: it assembles a basic instruction's address in a
switched bank whatever `EBANK=` says, and an `EBANK=` applies only to the next `2CADR` or
`BBCON`. So the compiler keeps each switched word to one job's code (memory proposal, 4.6): a
job's own workspaces, its states' and subs', go whole in one bank's pool, `FRAMESn`, when
unswitched erasable runs out, and the job runs with `EBANK` set to it from its resume table's
2CADRs. The dispatcher sets it, the interrupt lead-ins save and restore it, and `REDOSAVS` redoes
a pending save in `SAVEB`'s, the bank its job had. Tasks, the scheduler's words, `var`s and any
working copies, and a job whose words another context names, stay unswitched, and the overlay
verifier refuses a switched word that another context's code names.

## 3. What a program supplies

A program includes `$runtime/runtime.agc` first, from a directory where `runtime/` is the runtime,
and then defines:

| Symbol | What it is |
|---|---|
| `NJOBS`, `NTASKS` | `EQUALS`: how many job rows and task rows. Row 1 is `MAIN`. `NTASKS` may be 0, with a bare `TASKTAB EQUALS` to give the table its label. |
| `RSTLIMIT` | An `EQUALS`: how many GOJAMs a root (a job or a task) may have with no save of its own in between before it is ended with alarm 1110 (semantics 10.3). 3 unless the program says otherwise. |
| `JOBTAB` | The job table, in fixed-fixed: 4 words a row, row N at `JOBTAB +4(N-1)`: the slot (`ADRES`), the number of restart points (`DEC`), the resume table (`CADR`), which can be in any bank, and the slot's size (`DEC`, 6 or 59). |
| `RDYMASK` | In fixed-fixed: a word a job row, row N at `RDYMASK +(N-1)`: its bit of the ready word `RDYW`, one bit a rank. The compiler ranks the rows by priority (1 to 31, higher runs first; a job's header can't give another, E0208), the earlier row first on a tie, and gives rank 0 `BIT1`. A word has 14 bits besides its sign, so a program has at most 14 jobs, `MAIN` and `DSKY` among them (E0920). |
| `WINROW` | In bank 42, beside the dispatch: 16 words, the row for each ready bit. `CHANJOB1` isolates the lowest bit set in `RDYW`, 2^J, multiplies it by `CHJMULT` (9912) and masks the result's low 4 bits, a window different for each J from 0 to 13; `WINROW` at that window holds the row, 0 where no bit lands. |
| `JOBPOL` | In fixed-fixed: a word a job row, row N at `JOBPOL +(N-1)`: what `CHKFAIL` does with a failed check's code in that job, its `on_error`. 0 (`Abort`) aborts the root, as `goto abort` does; 1 (`Continue`) records the code and returns past it; 2 (`Restart`) records the code and restarts as a GOJAM in the job would (`RSTCHK`, section 7). A failed check with no root running (`PROGINIT`) aborts. |
| resume tables | One per job, in one bank, any but fixed-fixed: a `2CADR` per restart point, point k at `+2(k-1)`. Point 1 is the job's start. The 2CADR's EBANK is the one the job runs with. The scheduler reads one with `RESUMEAT`, which switches to its bank and back. |
| `TASKTAB` | The task table, in fixed-fixed: 3 words a row: the task's `2CADR`, then its timer entry (`ADRES`). |
| `TASKPOL` | In fixed-fixed: a word a task row, row M at `TASKPOL +(M-1)`: the task's `on_error`, as `JOBPOL`'s, but never 2: a restart in a task would restart in whichever job it interrupted. `CHKFAIL` picks the table by the running root, a job's row or a task's. With no tasks, a bare `TASKPOL EQUALS`. |
| `JWORD` | `NJOBS` words of unswitched erasable: each job's resume word. |
| `JSAVE` | `NJOBS +1` words: the save-pending words. `JSAVE` is the interrupt context's, shared by every task's end save; `JSAVE +N` is job row N's. |
| `JCOUNT` | `NJOBS` words: each job's GOJAMs, as the running root, since its last save. |
| slots | 6 or 59 words of unswitched erasable per job, which `JOBTAB` names and sizes. A job that runs interpretive code needs 59: the rest of the core set (`MPAC`, `MODE` and the `PUSHLOC` pair) and its own 43-word work area, since it can switch between any two interpretive operations; a basic-code job switches only where it holds nothing in them, and has 6. |
| task entries | 5 words of unswitched erasable per task, which `TASKTAB` names; the fifth is the task's GOJAMs, as the running root, since its last complete run. |
| `PROGINIT` | The fresh start's set-up, after the scheduler's words are zeroed: it may start jobs and arm tasks as a save routine does. Entered through `BANKCALL` under `INHINT`, it leaves interrupts inhibited and ends with `TCF SWRETURN`. `MAIN` starts after it. |
| `NPROGS` | An `EQUALS`: how many program rows. Row 0 is `P00`. At most 15 (E0914). |
| `PROGNUM`, `PROGBIT`, `PROGABT` | The program table, in fixed-fixed: a word a program row in each, row P at `+P`: the number PROG shows (`MODREG`); the program's bit of the membership masks, 0 for `P00` and `1 << (P-1)` for the rest; and the row an abort while it's selected selects, + 1, or +0 for an abort program, which keeps the selection (section 7). |
| `JOBPRGS`, `TASKPRGS` | In fixed-fixed: a word a job row and a task row, the membership mask: the `PROGBIT`s of the programs that list it, 0 for a root in no program. With no tasks, a bare `TASKPRGS EQUALS`. |
| `NSELW`, `SELALL`, `LISTED` | The select's masks, one bit a row: job row N is row R = N - 1 and task row M is R = `NJOBS` + M - 1, in word R / 14 at `BIT(14 - R mod 14)`. `NSELW` is an `EQUALS`, the words a mask takes, 1 at least. In fixed-fixed: `SELALL`, the rows some program lists; `LISTED`, `NSELW` words a program row, the rows it lists. |
| `RDYW` | A word of unswitched erasable: the ready word, a row's `RDYMASK` bit set while its resume word isn't 0 and its wake entry isn't armed (section 7). |
| `SELTODO`, `SELSTOP` | `NSELW` words each of unswitched erasable: the rows a select has still to step, and those to stop first, because a select since their last step didn't list them (section 7). |
| `TASKPER` | In fixed-fixed: a word a task row, 1 for a periodic task and 0 for a one-shot one: a select arms a periodic task it lists at now, and leaves a one-shot one for its arm. With no tasks, a bare `TASKPER EQUALS`. |
| `EXIT` | Where the run ends, with no job ready, the timer list empty and every T5 task disarmed. The harness stops there. The rope goes on to P00, as Luminary's `GOTOPOOH` does: `EXIT` selects row 0 (unless P00 is selected already), so PROG shows 00, and goes back to the idle loop through `CHANJOB`, where the DSKY job still takes keys; the idle loop comes back to `EXIT` each time round. In fixed-fixed: the idle loop ends with `TCF EXIT`, and so does compiled code from any bank. |

The tables but the resume tables must be in fixed-fixed because the dispatch and the restart path
read them with `INDEX` from banks 02, 03 and 01.

A compiled program gets these from the compiler's template, `crates/compiler/src/program.agc.in`:
`RSTLIMIT` 3, a job row for each root (`MAIN`, row 1, then each job a `$core::start` reaches,
semantics 8) at the priority its declaration gives, with its `on_error` in `JOBPOL`, a task row
for each task a `$core::arm` reaches (jobs proposal, 1.4), its `on_error` in `TASKPOL`, a
`PROGINIT` that gives each module-level `var` but a `pad var` its first value, a program row for `P00` and each
program declared, with each root's membership mask, and each job row's resume table: point 1 its start,
then each state's entry (arms' and waits' too) in the order the compiler numbers them, a job
having its own copy of every state it reaches. Tasks have no resume table: a restart in one runs
its `run` again from the top. They share one interrupt context, so the code they reach has one
copy for all of them, beside the jobs' copies. Each `goto`'s save routine writes the new state's
point in its job's resume word, and `done` ends the job (`ENDOFJOB`); once every job has ended the
run has nothing to do. It also has what compiled code uses
beside the runtime: `AGREE` (Luminary's `ALSIGNAG`), which makes the words of the `dp` in A and L
agree in sign, `LIMIT`, which replaces it with the largest value of its sign (the saturated value
of a failed or `saturate`d operation), and the test words `ASSRTVAL`, `TESTW0` to `TESTW15`, and
`TESTEND` and `TESTFAIL` (how `$tests::pass` or `$tests::fail` ended the program), each only if
the program's code names it: `TESTW0` up to the last word `$tests::set_raw` writes, so a program
that uses no `$tests` has none. Its code and
constants go in the banks placement gives them (section 2); `EXIT`, `AGREE` and `LIMIT` in bank 02.
`crates/agc/src/runtime.rs` lists the symbols compiled code may name (`agc::runtime::Symbol`), and
the harness checks them against the runtime's listing and the interface.

A job's restart point changes only inside a save routine (section 4), which the restart path
finishes if a GOJAM interrupts it. That is the compiler's obligation, not the runtime's: the
runtime cannot check it, and the LIR verifier does.

## 4. Calling the runtime

**Calling sequences.** Each routine's header gives its calling sequence: the TC, what goes in A
and L, and the words after the TC (an `OCT`, a `DEC`, a `2CADR`). Section 5 says how the interface
file records them, and section 7 lists the scheduler's. Compiled code enters the runtime as the header says;
between its own banks the compiler uses a far transfer (section 2). yaYUL accepts a plain `TC` into another switched bank
without a word: it lands at the same address in the caller's bank.

**Interrupts.** A routine either needs `INHINT` and leaves it (`SAVE`, `OWNWORD`, `ABTSTAGE`,
`ENGINEON`), doesn't care (`CLOCKNOW`), or returns with interrupts enabled
(`ALARM`, `SLEEPJOB`, `CHKFAIL`). Inside an interrupt none of this matters: the hardware holds off
interrupts until `RESUME` whatever `RELINT` does.

**Saves.** A save (semantics 6.1) is a routine of its own: the copy of staged values, then the
requests it makes of the scheduler, then the new restart point written in the job's resume word,
then `TCF SWRETURN`. It must be straight-line and read no word it writes (section 7), lie in banks
00-37 (a CADR reaches no further without a superbank) and not start at 37,3777, whose CADR is -0.
It runs with the caller's EBANK, and may change it; after a restart, `REDOSAVS` redoes it in the
caller's EBANK too, the one `SAVE`, or a task's end save, kept in `SAVEB` before it made the save pending. A job saves
with:

```
		INHINT			(STAGING IS COMPLETE)
		TC	OWNWORD		(STOPPED OR SENT TO ITS START? THEN NO SAVE)
		DEC	N		(THE JOB'S ROW)
		CAF	CADR		(OF THE SAVE ROUTINE)
		TC	SAVE
		DEC	N
		TC	OWNWORD		(DID ITS OWN SAVE STOP IT?)
		DEC	N
		RELINT			(RETURNS HERE, STILL INHIBITED)
```

A task's save, its end save, is made pending inline, with no `SAVE`, `OWNWORD` or `SWCALL`, and its
routine follows it:

```
		CA	EBANK
		TS	SAVEB
		CAF	CADR		(OF THE ROUTINE, THE NEXT WORD)
		TS	JSAVE		(PENDING)
		...			(THE ROUTINE)
		CCS	SVREDO		(REDONE BY REDOSAVS? THEN BACK TO IT)
		TCF	SWRETURN
		TS	JSAVE		(+0: DONE)
		TCF	TASKOVER	(OR T5OVER)
```

`SVREDO` is +0 but while `REDOSAVS` runs a routine, so the routine ends at `SWRETURN` only then.
It saves about 85 MCT a task run over `SAVE` and `SWRETURN`; a job can't save so, since another
job's switch could come between. Hand-written code may still end a task with `TC SAVE` / `DEC 0`,
which does the same. `SAVE` with `DEC 0` can interrupt a job in the middle of a `BANKCALL`, whose
return is in `BUF2`, and calls the routine through `SWCALL`, which uses `BUF2` too: it keeps the
job's `BUF2` across the routine (in `SAVBUF`), so the job doesn't return into `SAVE`.

**T5RUPT.** The program's T5 tasks, if it has any, are the last rows of `TASKTAB`, from `T5ROW`
in the program's tables, and T5RUPT runs them in turn, one a run: a round of `T5LAST + 1` slots,
each setting TIME5 to its `T5SET` word, the wait to the next slot's run (10 cs with none).
`TASKARM` and `TASKDSRM` arm and disarm a T5 task's entry as any task's, but `TMRLNK5`, which
`TASKSET` and the restart's relinking call, leaves an entry armed `-M` off the T3 list. A select
sets the T5 rows' armed words itself, at once (`T5SEL`), rather than leaving them to step as
`SELALL`'s rows, so a T5RUPT run never makes a catch-up. Each run runs its slot's task while the
entry is armed, in the interrupt, and its end save goes to `T5OVER` (`$runtime::end_t5_task`),
which puts the job's banks back and ends with `TCF RESUME`. `T5DISP` skips it in the restart
window, while `T3SEEN` is +0.

**Outputs.** `ENGINEON` and `ENGINOFF` set the engine discretes and their latch, `ENGONFLG`,
together. Every restart re-issues the latch.

## 5. The interface file

`runtime/interface.moon` is the only description of the runtime the compiler uses
(architecture.md section 8). It's Moonshot syntax with three extra forms, accepted only in this file.

```moonshot
extern fn $clock::now() -> time {
    label: CLOCKNOW, cost: 7mct, contexts: any,
    interrupts: any, result: AL,
}

extern output $dps::engine_on() {
    label: ENGINEON, cost: 21mct, contexts: [job, interrupt],
    interrupts: inhibited, latch: ENGONFLG,
}

extern fn $runtime::save(routine: Cadr, row: int) {
    label: SAVE, cost: 47mct, contexts: [job, interrupt, pinball],
    interrupts: inhibited, pass: { routine: A, row: inline },
}

extern path dispatch {
    cost: 156mct + 67mct * interpreting,
}
```

- **`extern fn name(params) effects -> T { fields }`** declares a routine. The name is the one a
  program writes, with its module (`$clock::now`), or bare for an intrinsic (`alarm`). Its effects
  are written as a sub's are (semantics 6.4): `once` between `)` and `->` if repeating a call does
  more, nothing if it's repeatable. None is `once` yet. A call deferred to the next save, such as
  a task request from a job, is an open question (semantics 17.3). `$runtime::` entries
  never say `once`: the analyses see the `goto`, `done` or abort they lower, not the call.
- **`extern output name(params) { fields }`** declares an output (semantics 13): like a function,
  but a program may command it from one context only, and the runtime re-issues it on restart.
  Declarations that name the same `latch` are one output.
- **`extern path dispatch { cost: … }`** declares what the runtime costs between routines: the
  scheduler's way into a job, from the job's last arrival at `CHJREL` (after a yield, a sleep, an
  end or an interrupt's exit, `CHANJOB` releases interrupts and inhibits them again there) to its
  next instruction, by its start, its resume or its wake. It's the one path, and it is required.
  The stretch that brought the leaving job there ends at the release, so the dispatch is a stretch
  of its own.
- **`$runtime::`** names the calling sequences that lowering emits for `goto`, `done`,
  saves, waits and aborts. A program can't write them.

The fields, each given at most once:

| Field | Values | Required | Meaning |
|---|---|---|---|
| `label` | a name | always | The routine's label, an `agc::runtime::Symbol` of code. Every such symbol has exactly one entry. |
| `cost` | `Nmct`, or a sum of terms such as `31mct + 24mct * jobs`; `{ ret: Nmct, leave: Nmct }` for one that returns or leaves | unless it leaves | The worst cost in memory cycles from the calling `TC`: to the instruction after the calling sequence when it returns, to the entry when it continues to one, to `CHJREL` when it yields, sleeps or leaves the job. A term may grow with `jobs`, `tasks`, `timers` (entries on the timer list, each job's wake and each task's entry) or `interpreting` (1 when a job of the program calls the interpreter, so every switch saves or restores its interpreter state; 0 when none does), and one may be a square (`2mct * jobs * jobs`). `OWNWORD` has one of each way on. An entry that leaves to a task's end, an abort, a restart or the exit has none: the timing analysis follows nothing past it. |
| `contexts` | `any`, or a list of `job`, `interrupt`, `pinball`, `restart` | always | Semantics 8.4: where it may be called. |
| `interp` | no value | no | It uses the interpreter, so a job that calls it gets a 59-word slot, with the interpreter's state and work area: `INTPRET`. |
| `interrupts` | `any`, `inhibited`, `inhibits`, `releases` | if it returns | Section 4: `inhibited` means the caller must hold `INHINT` and gets it back; `inhibits`, that it returns inhibited however it was called; `releases`, that it returns, or goes on to its entry, with interrupts enabled (`RESUMEGO`). |
| `pass` | `{ param: place, … }` | if it has parameters | Where each argument goes: `A`, `L`, `AL` (a double in A and L), `inline` (one word after the `TC`) or `inline2` (two, a `2CADR`). Inline words follow the `TC` in the order the parameters are written. |
| `result` | `A`, `AL` | if it returns a value | Where the result comes back. |
| `writes` | a list of `A`, `L` | no | Registers it loses besides its result (a yield's). With `pass` and `result`, what the overlay verifier knows it reads and writes; every call writes Q. |
| `yields`, `sleeps`, `leaves`, `returns_or_leaves`, `continues_to_entry`, `depends_on_error` | no value | no, at most one | How it goes on, if not by returning: the job gives way first and comes back (`CHANG1`); it is out until a time and comes back when its wake is due (`SLEEPJOB`); it never returns (`ENDOFJOB`, `TASKOVER`, `POODOO`); it returns or ends the job (`OWNWORD`); it goes to an entry the code before it chose (`SWRETURN`, `RESUMEGO`); it returns unless the root's `on_error` stops it (`CHKFAIL`). |
| `a_clean_on_return` | no value | no | A holds no overflow when it returns, so an interrupt can be taken after it. |
| `gap` | a time, `Ncs` | no | A sleep's least time between two wakes: a job's cycle through it is woken at most once each `gap` (`JOBSLEEP`, a crew's answer, 20 cs). |
| `items` | `{ key: Ncs, slot: Ncs, lights: Ncs }` | no | The DSKY job's work (`PINJKEY`): the least time between two keys, two display rounds and two ends of the lights test, the rates the load check charges the DSKY job at (proposal load.md section 15). |
| `dsky_round` | no value | no | A call that asks the DSKY job for one more round (`PINDISP`, `PINFLASH`), which the load check counts at its caller's rate. |
| `dsky_show` | no value | no | The DSKY job's call that shows a noun (`PINSHOW`): a state of the DSKY job that makes it runs each round; its others answer only a key, one each slot. |
| `latch` | a name | outputs only | The erasable word or flag that holds the commanded value. |

Every `cost` is trusted, so the report lists it, and crates/harness/tests/costs.rs measures each
on yaAGC so a declaration can't drift from the code. Its program is the compiler's own template
with the tables a compiled program has, at four sizes of jobs and tasks; at each it runs every
routine through the cases that cost most (where an entry is on the timer list, which way the
clock wraps, how far off T3 is), and each cost must be the model of what it measured: the same
worst at every size, or a line through the worst at each size in the quantity it grows with. A
cost made of parts, such as a walk of the timer list between fixed work, is each part's worst
summed, so it bounds every case without being one. `SELECTP`'s and `SELECTT`'s are bounds the
test checks against every case: the mask writes and one row's step, or from a task two
(docs/proposals/load.md 5.4). Another test
(`the_interface_matches_the_runtime`) checks that every symbol of `agc::runtime::Symbol` the
runtime defines is in the assembled runtime, and that the symbols of code are the ones with
entries. A routine that
returns with `TC Q` pays 2 MCT for it: `TC Q` jumps to Q, location 2, whose contents run as a `TC`
back to the caller.

`AGREE`, `LIMIT` and `EXIT` are code in the program template (crates/compiler/src/program.agc.in),
not the runtime, and get entries all the same.

Types the language doesn't have are the interface's own: `Cadr` (a save routine), `Double`. The
compiler reads the file with a parser of its own
(crates/compiler/src/interface.rs), since programs can't write `extern`; the overlay verifier, the
instruction graph, `$clock::now` and the timing analysis (`analysis::wcet`, which takes each cost at
the program's jobs, tasks and timers) go through it.

## 6. Departures from Luminary

Beyond the scheduler, which replaces Luminary's Executive, Waitlist and restart path outright, the
cuts change these behaviours. Each is marked `MOONSHOT` in the source.

- **A fresh start selects P00 and starts the program.** Luminary went to P00 and waited for a
  V37. The runtime zeroes the scheduler's words, selects P00, calls `PROGINIT` and starts `MAIN`
  (section 7), which selects the first program from code.
- **An abort ends one root and selects the abort program, and records its alarm once.**
  Luminary's `ABORT` records its code with `ALARM` and goes to P00 at once, ending everything; a
  GOJAM between the two records it again, or not at all. A `goto abort`, and a failed check under
  `on_error: OnError::Abort`, call `ABTSTAGE` (or `ABTSTGA`, with the code in A) under `INHINT`,
  which works out in `ABTREG` what `FAILREG` will hold, appending as `ALARM` does, and in `ABTSEL`
  the program it selects: the selected program's `PROGABT`, or +0 to keep the selection while an
  abort program is selected. Running it again starts from the same `FAILREG` and selection, so it
  stages the same words. `ABTGO` then sets `ABTPND` to the running root and runs the abort path
  (section 7): `ABTCOMIT` copies `ABTREG` into `FAILREG` and lights PROG (`DSPTAB +11D`, as
  `PROGLARM` does), the root ends, `SELECTP` selects the staged program and `ABTPND` is cleared.
  Nothing is recorded before `ABTPND` is set, so a GOJAM before it runs the state or the check
  again, and one after it finishes the path. With no root running (`PROGINIT`), `ABTGO` sets
  `ABTALL` instead and the restart ends everything and selects P00. `goto restart` is Luminary's
  `BAILOUT`.
- **`POODOO` ends everything and selects P00** through `V37KLEAN`, as Luminary's does; it makes
  no output safe, since the runtime's own faults have no abort program to name.
- **Alarm 1110** is new: a root that restarts `RSTLIMIT` times with no save, or a fresh start that
  never finishes.
- **Power-up records no alarm.** Luminary took erasable all zero for a failure: alarm 1107 and a
  fresh start, after which the crew's DSKY fresh start (`SLAP1`) cleared `FAILREG`. The runtime has
  no crew, so the first restart since erasable was all zero (`REDOCTR` is 1) does the fresh start
  with no alarm, and `FAILREG` starts empty. A later 1107 is still recorded.
- **Failed checks.** `CHKFAIL` records a code as `ALARM` does: the first in `FAILREG`, the second
  in `FAILREG +1`, the latest in `FAILREG +2`, with bit 15 once there have been more than three.
  The compiler's codes are 03001 to 03005. A fresh start after a restart keeps `FAILREG`, as in
  Luminary, so it still says why.
  Under `OnError::Restart` a failed check records its code and restarts as Luminary's `BAILOUT`
  does, but through `RSTCHK`, which keeps `RUNROOT`: the restart counts against the job, so a check
  that fails every time ends the job with 1110 instead of restarting the computer for ever.
- **No DAP.** `DAPIDLER` is an idler, and T5RUPT dispatches to the program's T5 task
  (`adapted/t5disp.agc`). T4RUPT keeps its clock and Luminary's `DSPOUT`, and pinball's tick watches PRO; its RCS,
  radar, IMU and DAP monitors (`T4JUMP`) are cut.
- **The display and pinball.** `DSPOUT` sends `DSPTAB` to the DSKY on channel 10 as
  Luminary's did: an entry written as the complement of its relay word (bit 11 a sign, bits 10-6
  and 5-1 two digits' relay codes) goes out at a later T4RUPT, one entry every 40 ms (each send
  turns its relays off 20 ms on), the scan looking at three entries a run so that a send stays cheap, and
  `DSPTAB +11D`'s lamps with bit 15 set. Every restart blanks the digits and resends the lamps,
  keeping PROG, GIMBAL LOCK and NO ATT, as `STARTSB2` did, and clears pinball's words (verb, noun,
  the three registers, `DSPCOUNT`, `REQRET`, `LOADSTAT`, `MONSAVE`, the key count, the flash's `CADRSTOR` and `NVDUE`, the display slot's `ENTDUE` and `HVYCNT` and the rest: 34 words, not
  the temporaries after them); a fresh start sets `DSKYFLAG`, which Luminary's first key set.
  `runtime/pinball/pinball.agc` is Luminary's pinball (proposal dsky.md section 2) cut down:
  it runs in one job, the DSKY job (row 2, `<stdlib>/job.moon`), not a `CHARIN` job a key: `KEYRUPT1`
  queues the key (a ring 16 deep; a seventeenth lights OPR ERR) and starts the job, and T4RUPT's tick (`PINT4`)
  queues PRO the same way when channel 32 bit 14 goes to 0 (Luminary's `PROCEEDE`, with `PROSEEN`
  for `IMODES33`): key code 35, which no DSKY key has, and which `CHARIN` runs as V33 (`PROCKEY`).
  A tick that sees PRO change does only that. The tick otherwise starts the job when the monitor's 0.96 s (V11-V16) or the lights test's 5 s runs out, when the display
  slot frees with an answer waiting, or when
  a select, a restart or an abort has changed `MODREG`: each leaves `SELCNT`, V37's gap, below +0
  (minus its count + 1; `MODSET` in `sched/select.agc`), and the tick that finds it so shows the
  program within a tick and counts the gap on. A fresh start leaves it above +0, and a restart or
  abort into `P00` leaves it as it was, so `P00` stays blank, as Luminary's fresh start left it, and
  starts no job to delay the program's. The job calls `PINJKEY`, which runs one thing that is due (the lights test's end, a
  queued key, the monitor's display, a key's answer, a job's `NVDUE`) and ends the job when nothing is, and
  returns to it when the program's hooks have to answer (proposal dsky.md section 5): a
  `$pinball::Key` in A and the number in `PINARG` (`MPAC`). A display or monitor verb asks the
  noun hook first, which answers through `PINSHOW` or `PINNOSHW` (after `PINSTD`, `PINSETD`,
  `PINSETO` or `PINBLANK` to fill the buffer); a load's ENTER asks the load hook, which reads the
  keyed words with `PINKEYED`; a verb above 35 asks the verb hook, and V37's ENTER the
  change_program hook; a refusal calls `OPERERR`. Two rates bound the job's work. It takes a key
  only while the key bucket (`KEYDEBT`) is under 64: a key adds 9 and each tick takes 1, so 8
  keys at once, then one each 108 cs, and a key past the bucket waits in the ring. V37's answer
  waits (in `ENTDUE`, its verb and noun held on the DSKY) until `SELCNT` runs out: `SELECTP` and
  the fresh start set it to 30 s, so the change_program hook runs at most once in 30 s of any
  select. A restart keeps `KEYDEBT`, `SELCNT` and the ring's head, and the load check charges
  both rates (proposal load.md section 15). Every call is entered with +0 in A and its
  arguments in `PINARG` and `PINVAL` (`MPAC`, `MPAC +1` and `+2`). The entries in fixed-fixed are a
  chain of `AD ONE` words falling into `PINCALL`, which so counts which was called, from 0
  (`PINJKEY`) to 11 (`PINANSR`): a word an entry, since bank 03's room is shared with the program's
  tables; `PINJAD` and `PINRTN` are in bank 02 for the same reason, which leaves the program 57 words of bank 02. `PINCALL` switches to bank 40 (superbank 0o100); `CHJSTART` and `DSPRST` write the superbank back to 0, since the job can end inside pinball, and `PJFAR` takes the calls whose code is in bank 41 there.
  A job asks the crew (proposal dsky.md section 5, semantics 9.4) with `PINFLASH`, the verb in
  `PINARG` and the noun in `PINVAL`: it returns +0 if a flash is up already or the DSKY job asks
  (`$dsky::flash` raises 01502), else sets `CADRSTOR` to the running job's row, leaves the verb
  and noun in `NVDUE` for the DSKY job, starts it, and returns 1; the job then sleeps on
  `JOBSLEEP`. The crew's V33, V34, or ENTER on the flashed load, V32 or a please verb writes
  `LOADSTAT` and `PJRECAL` (Luminary's `RECALTST`) wakes the row with `JOBWAKEA` and clears
  `CADRSTOR`; `PINANSR` maps `LOADSTAT` to 1 (proceed), 2 (terminate) or 3 (entered). `PINDISP`
  leaves a verb and noun in `NVDUE` to show without flashing, as Luminary's `NVSUB`, and is dropped
  while a flash is up. The DSKY job's `PINJKEY` takes `NVDUE` before the keys queued (`PJNV2`).
  A round that asks the program's hooks, a key's answer or the monitor's display, runs only in the
  display slot, at most one each 96 cs: taking it sets `HVYCNT` to 9, and each tick counts it down; the tick after it runs out finds it free.
  A key's answer that finds the slot taken waits in `ENTDUE` (`PJDEFER`), the keys and displays
  after it wait behind it, and the tick that frees the slot starts the job, which gives it
  (`PJGIVE`). So an ENTER shows at once if no round ran in the last 96 cs, and else within 0.96 to
  1.20 s; the load check charges the DSKY job on these rates (proposal load.md section 15).
  `JOBSLEEP`, the flash's sleep, declares `gap: 20cs`: each wake is a crew's key, and the crew
  keys no faster than one each 20 cs.
  Its verbs are V01-V06 and V11-V16 (display and monitor, octal or decimal), V21-V25 (load), V32
  (recycle), V33 (proceed), V34 (terminate) and V35 (lights test). They work on a three-register
  buffer (`BUFLO`, `BUFHI`, `BUFFMT`) instead of `NOUNADD`, and the nouns are the runtime's: N09
  shows `FAILREG`'s three alarms (V21-V25 N09 load them, V05 shows them, as Luminary's tests did)
  and N36 the clock, `TIME2`/`TIME1` as hours, minutes and centiseconds (right below 273 hours):
  `PINSTD`'s two, which the default noun hook shows. A program noun's load is decimal: a sign
  and five digits, or OPR ERR. Its work is the job's, at the
  job's priority (24): in the interrupts, held off, a key costs at most 98 MCT (`KEYRUPT1` to
  `RESUME`) and T4RUPT's tick at most 89 more (`PINT4` to `RESUME`); T4RUPT's dearest run, the 120 ms
  one with the lights test and a monitor due as it sends the lamps, is 254 MCT in all, a
  relays-off run 69 and a send 164
  (crates/harness/tests/costs.rs). A call of `PINJKEY` returns within 700 MCT
  or ends the job within 150, and one of `PINSHOW` is at most 2800 MCT, as their interface entries say; the
  dearest measured is 2755 MCT, a monitor's round with the interrupts it takes (`pinballs_worst_key_and_tick` in crates/harness/tests/runtime.rs
  measures them). The interpreter is
  Luminary's, with its `EXIT` renamed `INTEXIT` (`EXIT` is the program's end) and its fixed-fixed
  part split across banks 02 and 03.
- **Save routines are limited to banks 00-37**, and their EBANK is the caller's (section 4).

## 7. The scheduler

`runtime/sched/` is the jobs proposal's scheduler ([jobs-and-scheduler.md](proposals/jobs-and-scheduler.md)
sections 3 and 4). This section is its interface: what a program lays out, the words, and the
calling sequences compiled code uses.

| File | What it is |
|---|---|
| `sched/sched.agc` | Dispatch: `CHANJOB`, the yield, sleeps, `OWNWORD`, the end of a job, the requests a save applies to jobs, the idle loop. |
| `sched/timers.agc` | The timer list on T3: task requests, `SLEEPJOB`, `T3RUPT`, `TASKOVER`, and `RESUME`, the exit of every interrupt. |
| `sched/save.agc` | `SAVE` and `REDOSAVS`, with a save-pending word per job. |
| `sched/restart.agc` | The restart and fresh-start paths and the abort path; the fresh start zeroes the scheduler's and hardware words in bank 01 (`FRESHGO`). |
| `sched/select.agc` | `SELECTP`: the select of a program, which a save routine and the abort path call, in steps: it writes the program and the masks and steps at most two rows; `SELSTEP`, `CHANJOB`'s, steps the rest one a stretch, the catch-ups (`STCATCH`, `SELCATCH`) step a row before `TASKARM` or T3RUPT changes it, `T5SEL` sets the T5 rows at once, and `JOBSTOP` and `TASKDSRM` drop a row's pending step (`SJCLEAR`, `STCLEAR`). |

### The words

| Word | Values |
|---|---|
| resume word (`JWORD +N-1`) | 0: ended or never started. 1 to the job's number of points: resume there after a restart. `JSNEW` (`BIT14`): started, not yet entered; `CHANJOB` enters it at point 1, writing 1 first. |
| save-pending word | 0, or the CADR of the save routine under way. |
| slot | +0, +1: `LOC` and `BANKSET`. +2 to +5: the job's wake entry, the first 4 words of a timer entry. In a 59-word slot only, +6 to +13D: `MPAC` to `MPAC +7` (`MODE` last), +14D, +15D: the `PUSHLOC` pair, with `OVFIND` in `PUSHLOC`'s sign, and +16D to +58D: the job's 43-word interpretive work area, where `FIXLOC` points while it runs. `JOBIN` and `JOBOUT` copy what the row's size says; a start and a restart give the area an empty push-down list (`JOBVAC`). |
| ready word (`RDYW`) | A bit a job row, its `RDYMASK` word: set while the row's resume word isn't 0 and its wake entry isn't armed. Each routine that changes either changes the bit under the same `INHINT` (`RDYSET`, `RDYCLR`; `T3RUPT`'s wake sets it too), so `CHANJOB1` runs the lowest bit set without walking the rows: 156 MCT however many jobs there are. A GOJAM between the two writes leaves them apart, so a restart sets every bit again before it dispatches (`RDYALL1`). |
| timer entry | +0, +1: the due time, absolute, as `TIME2`, `TIME1`. +2, armed: 0 disarmed, N a job row's wake, -M task row M's. +3, link: 0 off the list, else the next entry, or -1 at the end. A task's entry only: +4, its GOJAMs as the running root since its last run ended. |

A save routine sets a job's restart point by writing its resume word (`CAF TWO` / `TS JWORD +N-1`).
A job's wake entry is armed only while the job sleeps; a task's entry is armed while the task is
due, and stays armed, off the list, while it runs.

### Calling sequences

Each file's header has them in full. The yield, the sleeps and `ENDOFJOB` inhibit interrupts
themselves and never return to an inhibited caller; everything else needs `INHINT` and returns
with it.

| From | Call | What it does |
|---|---|---|
| a job | `CCS NEWJOB` / `TC CHANG1` | Yield to a job that outranks it. Loses A, L and Q. Compiled code yields at each state's entry and loop head (semantics 8.1). |
| a job | `TC OWNWORD` / `DEC N` | The test at a save's call site, before and after `SAVE`: a word of 0 ends the job, `JSNEW` sends it to its start, anything else returns, still inhibited. |
| a job | `DCA` due / `TC SLEEPJOB` | Sleep until the due time, then go on at the return. Tests the word as `OWNWORD` does. |
| a job | `TC JOBSLEEP` | Sleep until a `JOBWAKE`. |
| a job | `TC ENDOFJOB` | Done: word 0. |
| a job | `CAF` cadr / `TC SAVE` / `DEC N` | A save (section 4). |
| a job | `TC SAVE` / `DEC N` / `TC OWNWORD` / `DEC N` / `TCF RESUMEGO` | After a save whose routine the code doesn't know, an exit's through its table (`INDEX` site / `CAF` table): `RELINT`, then go on at the point the save committed, as a restart would. |
| a periodic task | `EXTEND` / `DCA` period / `TC TASKNEXT` | At the top of its run: its next due time into `TASKNXT`, its entry's due time a period on, or as many periods as it takes not to be before now, up to 4. So the grid is kept, a run missed beyond one is lost, and a run again after a restart works out the same time. A task more than 4 periods late (a long restart, since `TASKARM` never arms in the past) starts its grid again at now: a bounded loop, not a `DV`, since a 1 cs task armed far back would otherwise step in T3RUPT long enough to be restarted there until alarm 1110. |
| a task | `CA EBANK` / `TS SAVEB` / `CAF` cadr / `TS JSAVE`, the routine, `CCS SVREDO` / `TCF SWRETURN` / `TS JSAVE` | Its end save (section 4), then `TCF TASKOVER`. `CAF` cadr / `TC SAVE` / `DEC 0` does the same. |
| a task | `TCF TASKEND` | End with no end save, disarmed: where a program built with `--verify-analyses` finds a check that can't fail failing. |
| a save routine, `PROGINIT` | `TC JOBSTART` / `DEC N` | `JSNEW` over a 0, otherwise nothing. |
| a save routine | `TC JOBSTOP` / `DEC N` | Word and count 0, wake disarmed. |
| a save routine | `TC JOBWAKE` / `DEC N` | Wake N if it sleeps. |
| a save routine, `PROGINIT` | `DCA` due / `TC TASKARM` / `DEC M` | Arm task M for the due time, or now if that's before now, unless it's armed: then it does nothing, and the time it had stays. |
| a periodic task's end save | `DCA TASKNXT` / `TC TASKAGN` | Its own entry, off the list while it runs, gets its next due time; `TASKOVER` puts it back on the list. A restart empties the list before `REDOSAVS`, so a redone end save finds it off the list too. |
| a save routine | `TC TASKDSRM` / `DEC M` | Disarm task M. |

A save routine is straight-line, entered through `SWCALL` under `INHINT`, ends at `SWRETURN`, and
reads no word it writes, so `REDOSAVS` can run it again from the top after a GOJAM and get the
same answer. Every request above keeps to that, so a save may make any number of them. A job's
save is wrapped in `OWNWORD`, because another save, a task's, may have stopped or restarted the
job in the meantime; and an interrupt that zeroes the running job's word, or sets it to `JSNEW`,
returns the job to `OWNEND` instead of the interrupted instruction (`RESUME`). Code that runs with
interrupts on holds none of the scheduler's words, so that is safe anywhere. Compiled code keeps
that invariant: it touches the scheduler only through the calls above, under `INHINT`.
`jobs-rupt.agc` fails if `SAVE` stops keeping `BUF2` or `RESUME` stops redirecting.

### The timer list

Armed entries are linked in order of due time, then of armed word, highest first: entries due
together run job wakes first, then tasks in row order, whatever order they were armed in. The
restart relinks every armed entry, so an order that depended on arming would change across a
GOJAM; this one doesn't. T3 is set for the head, or 16000 cs on when that is further. Due times
compare modulo 2^28, so any two may be up to half the clock's range apart.

### Restarts

A GOJAM enters `GOPROG`; `BAILOUT` and an abort's restart enter `ENEMA`; a failed check under
`OnError::Restart` enters `RSTCHK`. The restart:
1. re-initialises the counters, T5 and the latched outputs, empties the timer list (every link 0)
   and disarms every job's wake;
2. opens the restart window (`RSTWIN`): interrupts on until T3RUPT, due within 1 cs, has run once.
   With the list empty it runs nothing, but it ends the stretch the GOJAM began, so the rest of the
   restart is a stretch of its own (docs/proposals/load.md 5.2);
3. finishes a whole-program abort under way (`ABTALL`, below);
4. goes on with a fresh start already under way (`FSTRTPND`), up to `RSTLIMIT` times, then
   aborts the program with 1110;
5. checks the selected program's row (`SELPROG`), which it keeps, and rebuilds `MODREG` from it;
   finishes the abort path if it was under way (`ABTPND`); otherwise, after a GOJAM or at `RSTCHK`,
   counts one against the running root (`RUNROOT`) unless it has ended with no save pending, and past
   `RSTLIMIT` ends it through the abort path with 1110. A job's count is `JCOUNT`, zeroed by each
   save of its own that completes; a task's is its entry's +4, zeroed when a run of it ends. The
   count comes before the save is redone, and `RUNROOT` is cleared only after, so a save that
   crashes every time is counted too;
6. redoes the pending save;
7. walks the jobs: a word of 1 to the number of points puts that point's 2CADR in the slot; `JSNEW`
   and 0 are left as they are;
8. walks the tasks, relinking each armed entry;
9. sets T3, sets the ready word again from the resume words and the wake entries (`RDYALL1`), and
   dispatches.

A word out of range, an entry armed as another's, or more than one pending save is corruption:
alarm 1107 and a fresh start, counted in `FSTRTPND` before the alarm, so a GOJAM in it makes the
fresh start again without recording 1107 twice. The first GOJAM after erasable was all zero is
power-up, a fresh start with no alarm. A fresh start zeroes every word, slot and entry, selects
P00, calls `PROGINIT` and starts `MAIN`. A job that sleeps when a restart comes resumes at its restart point
with its wake disarmed: the point's code sleeps again if it must.

**The abort path.** `goto abort`'s, a failed check's and escalation's: it stages the alarm and
the program it selects (`ABTSEL`), sets `ABTPND` to the root it ends (job row N, or task -M),
records the alarm, ends the root with its pending save, which may be what crashes, selects the
program (`SELECTP`) and clears `ABTPND`, so a GOJAM anywhere in it finishes it once. A job is
ended, a task disarmed, and a task's staged writes dropped. Escalation stages 1110.

The program it selects is staged from `SELPROG` as the abort finds it. So an escalation of a root
whose select save crashes after `SELECTP` has written `SELPROG`, which it does first, selects the
new program's abort program: the save is dropped, and the abort's `SELECTP` sets every row for
the abort program, so all that's left of the half-done select is which abort program it chose.
When the new program is itself an abort program, the abort selects nothing more, so first it
finishes the masks of the select the save had under way: `SELBUSY` is nonzero from before
`SELECTP` writes `SELPROG` until it has written `SELTODO`, and while it is, `ABTFIN` sets every row
to step (`SELFIN`). Then it ends the root, with no step of it left pending, so a select that lists
the root doesn't start it again. No row outside the selected program runs after a dropped select,
and the root stays ended (tests/runtime/jobs-selabort.agc).

**Selects in steps.** A select is too long for one stretch: each row's start, stop, arm or disarm
may walk the timer list. So `SELECTP` writes `SELPROG`, `MODREG` and the masks, first merging
into `SELSTOP` the pending rows the pending select's program (`SELPROG` until then) doesn't list,
whose stops that select still owes (tests/programs/restart/select_twice.moon), and steps at
most two rows: the running root's and, from a task, the job it interrupted. A task's save calls it as `SELECTT`, the same
code with the cost of both steps; a job's, as `SELECTP`, with one. Every other row is stepped one
a stretch, by `CHANJOB` after its release and before it picks a job, or by a catch-up in
`TASKARM` and T3RUPT's run of a task, before they change the row. `JOBSTOP` and `TASKDSRM` drop
the row's pending step instead: the stop or disarm leaves the row as an atomic select then the
request would. A row's step stops it first if its `SELSTOP` bit is set, then starts, stops, arms
or disarms it as the selected program says, then clears its bits, so a GOJAM in a step does it
again. No row runs, and no request changes one, before its step, so
each row ends as an atomic select of every program selected since its last step would leave it.
A restart keeps the masks, and the steps go on from `CHANJOB`. `CHANJOB` clears `RUNROOT` before
it steps, so a GOJAM in a step counts against no root (tests/runtime/jobs-selstep.agc).
`TASKARM`'s cost holds its catch-up, a whole step of its row. The WCET analysis charges a whole
walk, a step for every row, to each switch in a program that selects, since the yield's
`CHANJOB` may step them all before it dispatches (tests/programs/select_walk_yield.moon).
An abort while an abort program is selected keeps the selection and ends only the root that failed, so a failure in
an abort program's own job leaves PROG lit, the abort program selected and, unless another of its
roots runs, nothing running; E0916 keeps the abort job from failing in a way the compiler can see.

**Membership.** `JOBSTRTA` and `TASKARMR` refuse a start or arm of a root some program lists
while the selected program doesn't: that is what keeps a program's roots from running beside
another's. The compiler rejects a request refused every time (E0918), so a refusal at run time
needs a caller that may run in more than one program: a root in no program, or one whose save
selects, as `tests/programs/select_save.moon` does.

**Aborting the program.** `POODOO` runs `V37KLEAN`, which ends every job, disarms every task,
drops every pending save and selects P00, as section 6 says; the restart that follows finds nothing
to run. `ABTALL` keeps such an abort under way until `V37KLEAN` is done: set, a restart skips
everything else, records the staged alarm, runs `V37KLEAN` again and dispatches to
the idle loop, so a GOJAM partway never resumes the rows not yet ended. `V37KLEAN` sets it on entry
from `POODOO`, staging `FAILREG` as it is, since `ALARM` has recorded the code already, and clears
it last. A fresh start that never finishes stages 1110 and sets it itself. From `POODOO`'s `ALARM`
to the moment `V37KLEAN` sets `ABTALL` a GOJAM is still an ordinary restart: the job that called
`POODOO` resumes, meets its fault again and records the alarm a second time. Compiled code's
own aborts leave no such gap: `ABTGO` sets `ABTPND`, or `ABTALL` with no root running, before
anything is recorded (section 6).

**What it costs.** The relinks are the restart's main cost, each a walk of the list: with seven
tasks armed, a GOJAM to dispatch is about 1440 MCT, 17 ms, and a task due in that time runs that
late.

**Not yet.** Escalation counts only GOJAMs and failed checks under
`Restart`; a software restart (`ENEMA`) counts nothing.

### Memory

The scheduler's own words are 26 of unswitched erasable after `ABTREG` (`CURJOB`, `RUNROOT`,
`TMRHEAD`, `ABTPND`, `ABTALL`, `TASKNXT` and temporaries), then 15 for the selected program and
the select (`SELPROG`, `MODREG`, `ABTSEL`, `SELBUSY`, `SELPEND`, `T3SEEN` and the select's
temporaries), the last below `END-UE`. Each job's and task's
words are the program's (section 3).

## 8. Tests

`tests/runtime/` holds one assembly program per test, each on the scheduler with a job table of
its own. `crates/harness/tests/runtime.rs` runs the runtime's own: the T5 task across a
restart and in a superbank, the engine latch across a software restart, failed checks under `Abort` and `Continue`, a label
the runtime defines failing to assemble in a program, and the interface check.

The scheduler's programs are `tests/runtime/jobs-*.agc`, run by
`crates/harness/tests/scheduler.rs`: booting and ending, priorities and yields, the timer list's
order and times (and after a GOJAM in the middle of an insert), `OWNWORD` at each place a job
meets its own word, a task interrupting a job in `BANKCALL`, a far bank or `CHKFAIL` and leaving
it or stopping it there, a save redone after a GOJAM with its word already written, corruption,
escalation and the abort path under GOJAM, a save that crashes every time and a task that crashes
every run, restarts that make progress, a fresh start that never finishes and a GOJAM at every
cycle of its abort, a GOJAM at every cycle of `V37KLEAN` after a `POODOO`, and Checkpoint C's
sweep: two jobs and a task (`jobs-sweep.agc`), once for each instruction from power-up to `EXIT`
with a GOJAM there, checking every run ends as an undisturbed one does. By default the sweeps
take a sample by place in the code: one GOJAM at each address, and a few around the restart
path. `MOONSHOT_SWEEP=full` takes every instruction ([testing.md](testing.md#restart-sweeps)).

Compiled programs run on the same runtime, so every program test in `tests/programs/` and the
restart sweep of `tests/programs/restart/` test it too.

Writing one of these by hand: [testing.md](testing.md) lists the yaAGC and yaYUL traps that
catch hand-written programs out.
