# Proposal: jobs, tasks and programs on a scheduler of our own

Status: **proposal, for Ryan's review.** Nothing here is built. It settles semantics 8 (jobs, tasks,
shared data) and 9 (programs, nouns, verbs, crew dialogue), which are marked unsettled, before
phase 4 starts. It replaces docs/proposals/programs-and-jobs.md, which assumed Luminary's
Executive, Waitlist and restart groups would stay. It builds on restart-model.md (a state is its
parameters) and state-exits.md (exits, arms, waits as states).

**Headline: the compiler doesn't know what a job is.** It provides five general facilities for
concurrency, chiefly **roots** (constants of a library type marked as starting a concurrent
context) and **code that runs inside a save**, and does only what it alone can: find what each root
reaches, allocate memory per root, give each root a resume table, and check the contexts against
each other (section 2). The scheduler is library and runtime code on those facilities, as an async
executor is in Rust. This proposal's scheduler, `<stdlib>`'s, replaces Luminary's Executive,
Waitlist and restart groups with a static one (section 3): every job has a slot of its own, a job
is the index of the restart point it's in, timers are a sorted list of static entries, and a
restart resumes each job where its word says. The guarantees stay (section 5); the interpreter and
most of pinball stay imported (section 4). For the descent sample (7.1), erasable for scheduling
drops from 381 words to about 140. The decisions for Ryan are in section 12.

## 1. Why

Phase 2 imported Luminary's runtime with as few changes as possible, which got a first program
onto the AGC. But Luminary was written for jobs and tasks created at run time by code the assembler
couldn't see. Moonshot's compiler sees every job, state and timer before the program runs, so most
of what Luminary allocates at run time can be allocated at build time, and most of its limits
needn't exist. Checked against runtime/ and the compiler at d9f2bdf:

| What | Where | What it costs Moonshot |
|---|---|---|
| **6 restart groups** | `NUMGRPS`, `PHASE1`-`PHASE6` | One group per job: at most six jobs, fewer if tasks need groups too (tests/runtime/groups.agc) |
| **63 restart points a group** | the 7-bit phase in `PHSCHNGX`'s word | Every state, arm and `wait` copy is a phase. Past 63, `Lir::phase_word` silently spills into the option bits: nothing checks it |
| **8 core sets, 5 VAC areas** | `MPAC` … `PRIORITY +83D`, `VAC1`-`VAC5` | 316 words whatever the program; 1201/1202 when more jobs exist at once |
| **9 Waitlist slots, 16383 cs** | `LST1 +7`, `LST2 +17D`, 14-bit deltas | 1203 at ten pending timers; the old `Period` type came from the deltas |
| **3 `DELAYJOB` slots** | `DELAYLOC +2` | `SLEEPUNT` loops in 160 s steps (program.agc.in) |
| **A two-step job start** | `PHSCHNGX`, then `NOVAC` | The restart path rebuilds a job the save activated but `NOVAC` never made; `ALM_JOB_RUNNING` |

Two refinements: a core set isn't only bookkeeping, since the interpreter keeps its
registers in the running job's set at fixed addresses (so a slot keeps that layout, 3.2); and the
16383 cs limit belongs to the Waitlist's deltas, not the hardware, except on T5. Two more leaks:
**pinball starts a job per keystroke** (`KEYRUPT1` does `NOVAC CHARIN`), which a static design
replaces with a key queue (4.2), and **V30 and V31 start any address** the crew types, which go.

## 2. What the compiler provides

The split is Rust's: the language gives futures, `Waker` and `Send`; tokio decides how tasks run.
Here the facilities are lower level, because erasable is 2K words fixed at build time and the
hardware is driven directly, but the compiler likewise provides only what needs the whole
program's code, and the scheduler's design lives in `<stdlib>` and runtime/.

### 2.1 The five facilities

| Facility | What the compiler does | Today | Why only the compiler can |
|---|---|---|---|
| **1. Roots** | A record type marked `@context(…)` starts a concurrent context; each constant of it the program reaches is a **root**. A parameter marked `@context(…)` or `@runs_in(R)` makes the references in its argument roots, or code of root R. The mark gives the **kind** (`resumable`: has states and saves, pre-empted only at yield points; `interrupt`: runs to completion, pre-empting anything) and which fields hold the entry, priority or period, and the **shares** group that one interrupt runs back to back | **New.** Today `main` is the one root, implicitly; the interface's `contexts: [job, interrupt]` is the seed of the kinds | Only the compiler sees what each root reaches, through `goto`, calls and references |
| **2. Allocation per root** | Frames, workspaces and staging for each root's code at fixed addresses; **a copy per root** of a state or sub reached from several; the per-root storage the mark asks for, and an interpreter area if the root reaches interpretive code; then a **table per root type** in fixed memory saying where it put each | **Extends** today's allocation and overlay (semantics 11), which assumes one context | Static allocation is the memory model; the runtime can find what the compiler placed only through the tables |
| **3. Resume points and saves** | Each resumable root gets a **resume word** (0: not running; *k*: at its *k*-th restart point), a save-pending word, and a **resume table** of `2CADR`s. `goto` lowers to a save that writes the resume word last. A sub marked **`@in_save`** runs inside the caller's save, checked repeatable | **Exists** for one root: group 1's phase word, restart table and `SAVE`. New: per root, no 63 ceiling, and `@in_save` | Only the compiler knows the restart points, and the save is its lowering |
| **4. Modes** | A record type marked `@mode(roots: …, safe: …)` lists roots that run only while a constant of it is selected. Roots with no mode in common may overlay; one writer is checked per mode; a mode whose roots command an output needs its `safe` field | **New** | It's an input to allocation and to the one-writer check |
| **5. The checks** | Per kind: what interrupt code may reach (no `goto`, `wait`, `done`, interpretive maths, `commit`; within budget). Across roots: one writer per datum and output; untorn reads, from which kind pre-empts which; yield points placed by the timing analysis; the load check from priorities, periods and shares groups | **New**, except the once rule and range analysis, which apply per root unchanged | They're whole-program analyses |

That's all it knows. It doesn't know what starting, stopping, priority order, a timer, a program
change, a restart policy or a DSKY is:

```moonshot
// <stdlib>/job.moon
@context(kind: resumable, entry: entry, priority: priority, storage: 16)
type Job = {
    entry: state(),
    priority: Priority,
    on_error: OnError,
};

@in_save
sub start(job: Job) {
    if $context::resume_word(root: job) == 0 {
        $context::set_resume_word(root: job, to: 1);   // its entry, restart point 1
    }
}

// <stdlib>/task.moon
@context(kind: interrupt, entry: run, period: period, shares: timer)
type Periodic = {
    run: sub(),
    period: Period,
    timer: Timer,
};

extern fn schedule(task: @context(kind: interrupt, shares: Timer::T3) sub(), after: time) { … }

// <stdlib>/program.moon
@mode(roots: [jobs, tasks], safe: safe)
type Program = {
    number: ProgramNumber,
    jobs: [Job],
    tasks: [Periodic],
    on_error: OnError,
    safe: Option<sub() repeatable>,
};
```

`$context::resume_word` reads a root's resume word; `set_resume_word`, allowed only in `@in_save`
code, writes it. Everything else is an ordinary record, sub or annotation.

**A mark is a promise**, as an interface cost is: `Program`'s promises that only the selected
program's roots run, and `select` must keep it. The compiler checks code, not promises; the
runtime's tests and the restart sweep check these (section 11).

### 2.2 What's lost if the compiler knows nothing

If the scheduler took addresses at run time, as Luminary's `NOVAC` does, the compiler couldn't tell
which code runs concurrently. Then there are **no static frames** for code two jobs share (it's
Luminary's run-time core sets and VAC areas, with 1201 and 1202, or corruption); **no interrupt
checks** (a task could `goto` or use the interpreter); **no one-writer or untorn-read checks**, so
semantics 8's guarantees become conventions; **no resume tables**, so restarts need hand-assigned
phases; and **no load check or yield placement**. That's Luminary's model, which Moonshot exists
not to be.

### 2.3 Can it be smaller?

The irreducible facts are two: **what may run concurrently with what, and how it pre-empts**, and
**where each context resumes after a restart**. Roots carry both. What else could go:

- **Modes.** Without them every root is concurrent with every other: correct, but stricter. P63 and
  P66 both write the throttle (7.1), which is one writer per mode and two per program, and overlay
  across programs is most of the erasable saved. Kept.
- **Hand-off parameters**, if every root were a constant of a marked type. A scheduled task is a
  plain sub, and a noun's subs run in pinball's job; marking the parameter is simpler. Kept, as
  part of facility 1.
- **`@in_save`**, if a start were a plain store of the resume word. It can't be: a value staged in
  the caller's body is written by its save whatever happened between, so a job started meanwhile
  by another and gone on to its fifth state would be sent back to its entry. The test must run in
  the save. Kept.

### 2.4 What another scheduler could choose on the same facilities

| Choice | `<stdlib>`'s | What another library could do |
|---|---|---|
| A paused job's registers | A slot per root (`storage: 16`) | A pool of core sets at run time, as Luminary's (`storage: 0`) |
| Order | Priority, at yield points | Round robin; or a cyclic executive: interrupt roots for minor frames, `main` the only job |
| Starting a running job | Does nothing (3.2) | An alarm, or restart from its entry: another `@in_save` body |
| Instances | One per `Job` | Several, with an `instances:` property in the mark (a small extension) |
| Timers | A sorted list on T3, one task on T5 | A scan of entries; a timer per task |
| After a restart | Every job resumes at its word | Only `Restart` jobs resume; or every restart is a fresh start |
| Program change | Ends jobs the new program doesn't list | Keeps every job; or no program change |

What a library can't choose is what the facilities guarantee: the save protocol and the once rule,
yield placement, what interrupt code may do, and the checks.

## 3. The `<stdlib>` scheduler

**A job is a resumable root with a slot, and its resume word, here called its state word, is the
job**: 0 when it isn't running, otherwise its restart point. A save writes the word with the
state's parameters, so starting a job is writing its word in the starter's save, ending one is
writing 0, and a restart walks the job table and resumes every job whose word isn't 0. That extends
"a state is its parameters" to the program: **a program is its jobs' state words, their states'
parameters, its shared data, the selected program and the timers' due times**. Everything else
(who is ready, the timer list, `NEWJOB`) is rebuilt after a restart.

### 3.1 Records and types

The library declares these; the language gains **constant records and tables** (`[T]`, in fixed
memory, length known at build) and **references to subs and states** (a sub's name as a value, one
word, its CADR; the type carries the effect, so `sub() repeatable` takes only a repeatable sub). A
record holding a reference or table can only be a constant. At a call through a reference the
compiler knows the finite set of subs it may be, and the analyses take the union. No keyword is
added; `job`, `task`, `program`, `noun`, `verb`, `start` and `shared` leave semantics 1.1, and
shared data is a module-level `var`. `Job`, `Periodic` and `Program` are in 2.1; the others:

| Record | Fields |
|---|---|
| `Noun` | `number: NounNumber`, `show: sub() -> Readout`, `load: Option<sub(keyed: Keyed) -> bool>`, `octal: bool` |
| `Verb` | `number: ExtendedVerb`, `run: sub()` |
| `Computer` | `programs: [Program]`, `nouns: [Noun]`, `verbs: [Verb]`, `start: Program` |
| `Readout`, `Keyed` | `r1`, `r2`, `r3`: `Option<Digits>` |

| Type | Definition | Why |
|---|---|---|
| `ProgramNumber`, `NounNumber`, `VerbNumber` | `int in 0 .. 99` | Two DSKY digits |
| `ExtendedVerb` | `int in 40 .. 99` | Below 40 are pinball's |
| `Priority` | `int in 1 .. 31` | Relative. Pinball's jobs are 30, so a job above 29 outranks the DSKY |
| `Period` | `time in 1cs .. 1_296_000s` | T3's resolution; 15 days is half the clock's wrap, so due times compare |
| `Timer` | `T3`, `T5` | The timer list, or T5RUPT of its own |
| `Digits` | `dp<B28> in -99_999 .. 99_999` | Five digits and a sign |
| `OnError` | `Restart`, `Abort`, `Continue` | Semantics 10.2 |

### 3.2 Jobs

A job is a `Job` constant (7.1 declares three); `$job::start(job: J)`, `$job::stop(job: J)` and
`$job::running(job: J)` act on it.

- **A job is its entry state**, which takes no parameters; two `Job`s naming one entry must agree.
  A job is a singleton. Its states are those the entry reaches; one reached from two jobs, such as
  `wait`, is copied per job (facility 2).
- `main` stays the program's entry. `<stdlib>` declares
  `const MAIN: Job = Job { entry: main, priority: 20, on_error: <--on-error> }`; a fresh start
  starts it.

**The slot.** The compiler's job table has, per job, the `Job`'s address, its state word,
save-pending word and resume table, and its 16 words of storage:

| Slot word | Words | Kept across a restart | What it is |
|---|---|---|---|
| state word | 1 | **yes**, written only by saves | Range-checked at a restart: past the table's end is a fresh start (1107) |
| save-pending | 1 | **yes** | The save routine running, or 0 (adapted/save.agc, per job) |
| restart count | 1 | **yes**, zeroed by a save | For escalation (semantics 10.3), per job |
| registers | 12 | no: the job resumes at its state's entry | Luminary's core-set layout, `MPAC` … `PRIORITY` |
| wake, flags | 3 | no | Its timer entry's due time; ready, asleep, its list link |
| interpreter area | 44 | no | Only if it reaches interpretive code (4.1) |

So a job costs 18 words, 62 with the interpreter, plus its frames as now. There's no count to
exceed: the build fails when erasable runs out, as any build does, and jobs of programs that never
run together share slots and frames (facility 4).

**Dispatch** keeps Luminary's protocol, so the interpreter, pinball and the Night Watchman keep
working, and replaces how jobs are found:
- The running job's registers stay at core set 0's addresses; a job change copies them out to its
  slot and the next job's in. (Luminary swaps sets; with fixed slots a job must come home.)
- `NEWJOB` at 067 is non-zero when a ready job outranks the running one. A job yields only at
  `CCS NEWJOB / TC CHANG1`, which the compiler places at state entries and in long bodies, and at
  the interpreter's `CHANG2`. The timing analysis checks the longest stretch against 0.64 s.
- `CHANGJOB` picks the highest-priority ready job by walking the table (ties to the earlier row).
  **It never resumes a job whose state word is 0**: that job was ended while paused (by a program
  change, `$job::stop` or `abort`), and is dropped with its unsaved working copies. That's
  semantics 9.1's ending-job rule, in one place.
- `JOBSLEEP` sleeps the running job; `JOBWAKE n` wakes job *n* by slot, not by searching for a
  return address. `PRIOCHNG` goes: priority is a field.

**Starting and ending.** `$job::start` is section 2.1's `@in_save` sub: in the caller's save it
writes 1 over a 0, and nothing over a running job's word. A restart before the save drops the
start with the rest of the body; one inside redoes it and the redo finds the same answer. After
the save the caller does `JOBWAKE`; a restart doesn't need it, since the walk makes every job with
a word ready. `$job::stop` writes 0, and disarms the job's timer entry, in the caller's save; a job
ends itself with `done`, which writes 0 in its own save, then `ENDOFJOB`. `$job::running` reads the
saved word, one word, never torn. From a task these happen in the task's save (3.3), from a verb or
a load in the key job's save. They're library code, so the old proposal's "saved calls" kind of
runtime entry goes; the once rule allows them after a `commit`, as it allows shared-data writes.
That settles semantics 17.3.

**Starting a job that's running** is the library's choice, in `start`'s body. Recommended:
**it does nothing, and J goes on.** That's repeatable, so re-running the body or redoing the save
gives the same result, and a cycle that starts its helper every pass needs no test; restarting J
from its entry takes `stop`, then `start` in the next save. An alarm, as `ALM_JOB_RUNNING`, would
fire falsely on the redo; a precondition to prove, like `requires`, can rarely be proven, since
whether J runs depends on timing. And with it Apollo 11's 1202 can't happen as it did: an
overrunning cycle doesn't make a second job, it runs late, and the load check (semantics 12.3)
says whether it can.

### 3.3 Timers and tasks

`TIME3` carries **the timer list**: periodic tasks on `T3`, scheduled tasks, job wakes, pinball's
timers. `TIME4` stays Luminary's (DSKY output, flashing, relays). `TIME5` runs one periodic task a
program on `T5`, the DAP, at most 16383 cs; `TIME6` times jets if a DAP needs it (phase 9).

**Entries.** Every user of T3 has an **entry of its own**: its due time (absolute, two words), an
armed flag and a link. So no timer runs out, and 1203 and 1104 go. Armed entries form a list sorted
by due time; T3 is set for the head, or for 16000 cs if it's further off, so a due time can be any
distance away and `LONGCALL`, `DELAYJOB` and `SLEEPUNT`'s loop go. After a restart the links are
dropped and the armed entries sorted again (6.3 compares a scan with no list).

**Waits** stay library states in `<stdlib>/waits.moon`, with the deadline as their parameter. The
entry is `DCA DEADLINE / TC SLEEPJOB`: arm the job's entry, sleep, return when due. A restart while
waiting re-enters the wait, which arms the same deadline. A job waits for one thing at a time, so
one entry a job is enough, and a **wait for an event** (the crew's key, 3.5) is the same entry woken
a second way, by slot.

**Tasks.** A task is a parameterless sub run at interrupt level, because a `Periodic` names it
(7.1's `RADAR`) or it's passed to `$task::schedule(task: beep_off, after: 2s)`. No `task` keyword.


- A periodic task runs while a program that lists it is selected. Its entry keeps its *nominal*
  time, never overlaid; each run advances it by the period, so it doesn't drift.
- `schedule` arms the sub's entry for `now + d`, `now` taken in the caller's body, in its save.
  Scheduling an armed task moves it (last wins), so the call is repeatable; Luminary would run it
  twice. `cancel` disarms it. An entry is disarmed when its task starts.
- **A task's end is a save.** Its double-buffer flip (semantics 8.2), the nominal time's advance and
  any `start` or `schedule` it made are one save routine under the interrupt context's one
  save-pending word (interrupts don't nest), which the restart path redoes.
- After a restart a periodic task is armed at its kept nominal time; if that's past it runs once
  at once and goes back on its grid, so a restart neither loses a run nor bunches several.
- **Interrupt rules** are semantics 8.2's, from the kind: no `goto`, `wait`, `done`, interpretive
  maths or `commit`; `@in_save` subs allowed; within `@budget` or 1 ms; stores of data it owns,
  double-buffered past one word. And one new rule: `Periodic`'s mark says `shares: timer`, so the
  load check bounds T3RUPT as the sum of the budgets of the selected program's T3 tasks, which
  counts as blocking time for every other interrupt, T5RUPT's DAP among them.

### 3.4 Restarts

| Kept: written only by saves, never overlaid while live | Rebuilt by the restart path |
|---|---|
| state words, save-pending words, restart counts | ready and sleeping flags, `NEWJOB`, registers |
| the frames their words name; shared data | the timer list, T3, T5 |
| `MODREG` and the abort word `ABTREG` | job wakes: each wait state re-arms its own |
| nominal times; scheduled tasks' due times and flags | the DSKY: the state that asked for a display asks again |

A **restart** (GOJAM, or `goto restart`, which is `BAILOUT`): (1) escalation, per job (`RSTLIMIT`,
1110); (2) redo every pending save, the jobs' and the interrupt context's; (3) if `ABTREG` holds an
abort, run the selected program's `safe:`, select P00; (4) walk the job table and make ready each
job with a word in range, at that point's `2CADR`, with its interpreter area set; (5) arm the
selected program's tasks at their nominal times, its T5 task and every flagged scheduled task, and
sort the list; (6) re-issue the engine latch and the DSKY output; (7) dispatch. Steps 4 and 5
replace `RESTARTS`, its tables, phase types A/B/C, `TBASE` and `PHSPRDT`.

A **fresh start** (power-up, V36, an escalated loop, a corrupt word) clears every slot, entry and
pending save, initialises shared data and writes 1 into `MAIN`'s word. `FSTRTPND` stays. `SYSMAIN`
and `SYSEXIT` go: `main` is a job like any other, and a test ends at `EXIT` when no job runs and no
timer is armed.

**With the restart model** nothing changes; it gets one level wider. A job is its state word plus
its state's parameters. The save stays one routine per `goto` under `INHINT`: the staged
arguments, the working copies, the `@in_save` code, and last the state word, a `TS` where today
there's `PHSCHNGX`:

```
SAV12   EXTEND                  # goto rod_hold(commanded: cmd, clicks_seen: c)
        DCA     STG.ROD+0
        DXCH    FR.RODHOLD+0
        CA      STG.ROD+2
        TS      FR.RODHOLD+2
        CA      JS.CHECK        # $job::start(job: CHECKER): 1, only over a 0
        EXTEND
        BZF     +2
        TCF     +3
        CAF     ONE
        TS      JS.CHECK
        CAF     SEVEN           # ROD's restart point 7, rod_hold's entry
        TS      JS.ROD          # the job's own state word, last
        TCF     SWRETURN
```

The once rule (E0412) is unchanged. A `commit` phase and an arm are restart points of their job, as
each is a phase in group 1 today. `requires` and `goto … else` check in the caller's body, before
the save, and don't touch the scheduler.

**With state exits.** `goto abort` stages its code, and its save writes `ABTREG` and 0 into every
state word; the restart path runs `safe:` (repeatable, so a GOJAM inside it runs it again) and
selects P00. A test program has no `safe:` or P00 and ends at `EXIT`. **Arms read captures in
place** (semantics 6.7, exits.rs): that's sound because nothing writes the caller's frame while its
return is pending, and with several jobs it still holds. No other job writes it: a state belongs to
one job, and the per-job copies of `wait` give each job its own sites, `$site` dispatch and E0425
check; without them job B's `goto wait(…)` would overwrite the site word A's pending return reads.
Tasks, verbs and loads write only shared data. A stopped job's arm never runs, since the scheduler
drops a job with word 0 first. Pre-emption mid-arm is harmless: frames and workspaces are per
root. One thing semantics 6.7 should say: an arm that names a **shared** variable reads it when the
arm runs, not as captured. Phase 4 updates exits.rs's module doc and sweeps a two-job program with
both jobs waiting on a pending arm.

### 3.5 Programs, nouns, verbs and crew dialogue

The old proposal's design holds here: these are values (7.1 declares `P63`, `P66` and a
`Computer`), and `main` hands over to an ordinary library state, `fly`, which calls
`$dsky::attach(computer: computer)` (a hand-off: the nouns' and verbs' subs run in the key job) and
then `goto select(program: computer.start)`. What changes is what a program change does.

**`goto $program::select(program: P)`** is a library state like `abort`. Its save, in one routine,
writes `MODREG`; writes 0 into each running job P doesn't list and 1 into each listed job that
isn't running, leaving a job in both alone; disarms the old tasks P doesn't list and arms P's new
ones a period on; sets to `None` each shared `Option` whose writer ends with no writer in P
(semantics 8.3); and writes the caller's own word, 0, or 1 if P lists it, so it starts again from
its entry. A restart before the save stays in the old program, one after is in P. V37 does the
same. That's what keeps `Program`'s mark true. A program's `on_error` covers its tasks, verbs and
loads; `safe:` is what an abort leaves the outputs at.

- **Nouns**: `show` returns R1 to R3, `None` blanking one; `as Digits` is the format check. `load`
  converts, range-checks and stores the crew's entry, `false` lighting OPR ERR; its writes are saved
  when it returns, the key job their one writer. `$dsky::show(verb: 16, noun: N60)` selects a
  monitor display, repeatably, so a restart that re-enters the state puts it back. Pinball reads
  these records instead of `NNADTAB` and `NNTYPTAB`.
- **Verbs**: an extended verb's `run` runs to completion in the key job, saved when it returns; one
  that needs more calls `$job::start`. V06, V16, V21-V25, V35-V37 stay; V30 and V31 go.
- **Crew dialogue**:

```moonshot
// <stdlib>/dsky.moon
state confirm(verb: VerbNumber, noun: Noun) exits {
    proceed,
    terminate,
} {
    match $dsky::flash(verb: verb, noun: noun) {   // repeatable: requests the flash, the key so far
        Some(Key::Proceed) => { exit proceed; },
        Some(Key::Terminate) => { exit terminate; },
        _ => { goto wait(for: 20cs) then goto confirm(..); },
    }
}
```

A restart re-runs it and the request flashes again, as in Luminary. It polls every 200 ms first;
phase 7 can wake it on the key instead (3.3), with the same signature. `$dsky::enter(noun: N)`
asks for a load the same way.

## 4. What stays imported from Luminary

### 4.1 The interpreter (phases 5 and 6)

Imported nearly whole. It needs the running job's registers at core set 0's addresses (kept,
3.2); a work area per interpretive job, the slot's interpreter area, which the walk points
`PUSHLOC` and `FIXLOC` at in place of `FINDVAC`'s search; and its `CCS NEWJOB / TCF CHANG2`
check in `DANZIG`, which calls the new `CHANGJOB` unchanged. Tasks can't run interpretive code; a
verb or load runs in the key job, which gets an area if pinball's decimal conversions need it.

### 4.2 Pinball (phase 7)

Imported and adapted. Its jobs are runtime roots, `Job` constants in runtime/interface.moon with
assembly entries, no states, and nothing kept across a restart:

| Luminary | Here |
|---|---|
| `KEYRUPT1`: `NOVAC CHARIN`, a job per key | KEYRUPT queues the key (4 deep) and wakes the **key job** (priority 30), which drains the queue. A fifth key before it runs is dropped with OPR ERR |
| `MONREQ`: a Waitlist task each second doing `NOVAC MONDO` | The **monitor job** (30) and its entry, armed while a V16 display is up |
| `TSTLTS`, `VBRQWAIT`, flashing | Entries of their own; flashing stays in T4RUPT |
| `ENDIDLE`, `NVSBUSY`: `JOBWAKE` by return address | `JOBWAKE` by the slot recorded |
| `NNADTAB`, `NNTYPTAB`, scale routines | `Noun` records |
| V30, V31 | Removed |

After a restart the queue is empty and a half-typed verb is lost, as in Luminary. `GOFLASH`,
`GODSP` and `PRIOLARM` aren't imported: `$dsky::` calls replace them.

### 4.3 What of runtime/luminary goes

EXECUTIVE (340 words) is **rewritten** as runtime/sched.agc: `NEWJOB`, `CHANGJOB`, `CHANG1`,
`JOBSLEEP`, `JOBWAKE`, `ENDOFJOB` and `DUMMYJOB` keep their names and protocol; `NOVAC`, `FINDVAC`,
`SPVAC` and `PRIOCHNG` go. WAITLIST (240) is **rewritten** as runtime/timers.agc, keeping
`T3RUPT`'s entry and exit. PHASE_TABLE_MAINTENANCE, adapted/phschngx, RESTARTS_ROUTINE and
RESTART_TABLES (360) **go**. FRESH_START_AND_RESTART is **rewritten in part**: hardware set-up,
`GOJAM`, `ENEMA` and V36 stay; `STARTSUB`'s wiping and `GOPROG` are replaced by 3.4's walk.
adapted/save and adapted/escalate are kept, per job; everything else stays.

## 5. The guarantees, and how this keeps each

| Guarantee | Compiler facility | `<stdlib>` and runtime |
|---|---|---|
| **A journaled job start** | `@in_save`, under the starter's save-pending word | `start` writes the word only over 0: before the save, dropped; inside, redone; after, resumed (3.2) |
| **Priority checks at suspension points** | Yield points placed by timing | `CHANG1`, `CHANG2`, every sleep and `ENDOFJOB`; `NEWJOB` at 067 |
| **The context analysis** | Roots and kinds | `Job` resumable, tasks interrupt, pinball's jobs as roots |
| **One writer per datum and output** | Per mode | `select` ends what the new program doesn't list (3.5) |
| **Untorn reads** | From the kinds; inhibits around exposed multi-word reads of interrupt data | Saves under `INHINT`; a state word is one word |
| **Tasks re-established after a restart** | — | Nominal times and scheduled entries kept; the walk arms them (3.4) |
| **The abort state, repeatable `safe:`** | `safe:`'s type `sub() repeatable`; the mode's `safe` field | `abort`'s save writes `ABTREG` and every word; the walk runs `safe:`, selects P00 |

## 6. Options considered

### 6.1 What the compiler knows

1. **Jobs**: `Job`, `Periodic` and `Program` are types with rules in the compiler, as the old
   proposal had. Direct, but the scheduler's design is fixed in the compiler, with three kinds of
   runtime entry (fn, output, saved call).
2. **Facilities** (section 2): every check of 1, and the scheduler can change without the compiler
   (2.4); the cost is marks to learn, each a promise the compiler can't check.
3. **Nothing**, run-time addresses as Luminary: the smallest compiler, and 2.2's losses.

**Recommendation: 2.**

### 6.2 Whose scheduler

On option 2 each of these is library and runtime, so the choice can be revisited without the
compiler.

| | Option | For | Against |
|---|---|---|---|
| A | **Keep Luminary's** | Flight-proven, imported and swept (tests/runtime/sweep.agc) | Section 1's limits; 381 words whatever the program; the two-step start |
| B | **Luminary's, tables sized by the compiler** | Least new code | Keeps the 7-bit phase, two-step start, restart tables, deltas, `ALM_JOB_RUNNING`; `NUMGRPS` is patched in loops all through code kept for its history |
| C | **Our own, static** (section 3) | No counts; a job is a state word, which the restart model already understands; erasable falls with the program | New code where Luminary's was flight-proven; pinball adapted |

Where programs differ:

```moonshot
const TELEMETRY: Job = Job { entry: telemetry_start, priority: 5, on_error: OnError::Continue };
// A seventh job. A: "more than 6 restart groups". B, C: fine, if erasable has room.

state guide(due: time) {
    $job::start(job: DISPLAY_REFRESH);
    goto wait_until(time: due) then goto guide(due: due + 2s);
}
// A, B: ALM_JOB_RUNNING whenever the helper hasn't finished. C: started if it isn't running.

goto wait(for: 240s) then goto check_landing_radar;
// A, B: SLEEPUNT, 160 s then 80 s on one of 3 DELAYJOB slots. C: one entry, armed once.

const HEALTH: Periodic = Periodic { run: health, period: 300s, timer: Timer::T3 };
// A, B: a range error past 16383 cs. C: fine.
```

**Recommendation: C.** B keeps most of A's indirections to avoid writing a scheduler that's small
next to phase 4's compiler work. A's flight record is real, but here the restart sweep, run on
every build, is what makes the runtime proven (section 11).

### 6.3 Smaller choices within C

- **Timer list, not a scan**: a scan has nothing to rebuild but costs about 14 MCT an entry in
  every T3RUPT (2.6 ms with 16), all latency for the DAP.
- **State word an index, not a `2CADR`**: one word, and a corrupt one is caught by the range check.
- **Registers copied, not swapped**: with fixed slots a job must come home; 24 words a change.

## 7. Sample programs

### 7.1 Descent: P63 and P66, a noun, a periodic task, three jobs

```moonshot
type Rate = sp<B9, m/s>;
type Cmd = Rate in -10.0m/s .. 1.0m/s;
type Altitude = dp<B24, m> in 0.0m .. 30_000.0m;

const CLICK: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a ROD click
// braking_thrust, rod_thrust, tenths_fps, feet and integrate_step are program subs, not shown.

var altitude_rate: Option<Rate> = None;    // written by read_radar (interrupt)
var altitude: Altitude = 15_000.0m;        // written by the servicer
var commanded: Cmd = -1.0m/s;              // written by rod_hold; N60 shows it

const SERVICER: Job = Job { entry: servicer_start, priority: 20, on_error: OnError::Restart };
const BRAKING: Job = Job { entry: braking_start, priority: 21, on_error: OnError::Abort };
const ROD: Job = Job { entry: rod_start, priority: 22, on_error: OnError::Restart };

state servicer_start() {
    goto servicer(due: $clock::now() + 2s);
}

state servicer(due: time) {
    altitude = integrate_step(alt: altitude);
    goto wait_until(time: due) then goto servicer(due: due + 2s);
}

state braking_start() {
    goto braking(clicks_seen: $lm::rod_clicks(), due: $clock::now() + 2s);
}

state braking(clicks_seen: int, due: time) {
    if $lm::att_hold() and $lm::rod_clicks() != clicks_seen {
        goto $program::select(program: P66);   // Luminary's P64 to P66, at a guidance pass
    }
    $dps::set_thrust(value: braking_thrust(alt: altitude));
    goto wait_until(time: due) then goto braking(due: due + 2s, ..);
}

state rod_start() {
    $dsky::show(verb: 16, noun: N60);
    goto rod_hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());
}

state rod_hold(commanded: Cmd, clicks_seen: int) {
    let clicks = $lm::rod_clicks();
    let cmd = saturate((commanded + CLICK * wrap(clicks - clicks_seen)) as Cmd);
    $dps::set_thrust(value: rod_thrust(cmd: cmd, measured: altitude_rate));
    goto wait(for: 200ms) then goto rod_hold(commanded: cmd, clicks_seen: clicks);
}

@budget(150mct)
sub read_radar() {
    altitude_rate = $lr::velocity_z();
}

const RADAR: Periodic = Periodic { run: read_radar, period: 100ms, timer: Timer::T3 };

sub engine_safe() {
    $dps::set_thrust(value: 4_500.0N);
}

const P63: Program = Program {
    number: 63,
    jobs: [SERVICER, BRAKING],
    tasks: [],
    on_error: OnError::Abort,
    safe: Some(engine_safe),
};

@load_limit(85%)
const P66: Program = Program {
    number: 66,
    jobs: [SERVICER, ROD],                      // the servicer runs on undisturbed
    tasks: [RADAR],
    on_error: OnError::Restart,
    safe: Some(engine_safe),
};

const N60: Noun = Noun { number: 60, show: n60, load: None, octal: false };

sub n60() -> Readout {
    return Readout {
        r1: Some(tenths_fps(rate: commanded)),
        r2: match altitude_rate {
            Some(r) => Some(tenths_fps(rate: r)),
            None => None,                     // blank when there's no data
        },
        r3: Some(feet(alt: altitude)),          // 0..30 km is 0..98,425 ft: proven to fit
    };
}

const FLIGHT: Computer = Computer {
    programs: [$program::P00, P63, P66],
    nouns: [N60],
    verbs: [],
    start: P63,
};

state main() {
    goto $program::fly(computer: FLIGHT);
}
```

What the compiler finds, knowing only the marks:
- **Roots**: `MAIN`, `SERVICER`, `BRAKING`, `ROD`, `RADAR`, pinball's two jobs; `n60` runs in the
  key job through `attach`'s hand-off. `BRAKING` and `ROD` share no mode, so they share a slot and
  frames, and so does `MAIN`, which ends at `fly`'s `select`: four slots of 18 words.
- **Resume tables**: `SERVICER`'s entry, `servicer`, its copy of `wait_until`, the arm: four
  points. `ROD`'s likewise.
- **One writer per mode**: the throttle by `BRAKING` in P63 and `ROD` in P66; `altitude` by
  `SERVICER`, `commanded` by `ROD`, `altitude_rate` by `RADAR`.

What the library does at `braking`'s `select`: one save writes `MODREG`, 0 into `BRAKING`'s word,
1 into `ROD`'s, leaves `SERVICER`'s alone and arms `RADAR`. A restart before it stays in P63; one
after is in P66 with `ROD` at its entry.

### 7.2 A test: two jobs and a periodic task

```moonshot
// The restart sweep runs this with a GOJAM at every cycle: no tick may be lost or repeated, and
// CHECKER must run once, whatever the restart hits.

var ticks: int in 0 .. 100 = 0;    // written by tick (interrupt)
var seen: int in 0 .. 100 = 0;     // written by the counter job

sub tick() {
    ticks = saturate(ticks + 1);
}

const TICK: Periodic = Periodic { run: tick, period: 10cs, timer: Timer::T3 };
const COUNTER: Job = Job { entry: count_start, priority: 10, on_error: OnError::Abort };
const CHECKER: Job = Job { entry: check, priority: 5, on_error: OnError::Abort };

const TEST: Program = Program {
    number: 1,
    jobs: [COUNTER],
    tasks: [TICK],
    on_error: OnError::Abort,
    safe: None,                        // it commands no outputs
};

state main() {
    goto $program::select(program: TEST);
}

state count_start() {
    $job::start(job: CHECKER);         // in the save of the goto below
    goto count;
}

state count() {
    seen = ticks;                      // a one-word read: never torn
    goto wait(for: 5cs) then goto count;
}

state check() {
    goto wait(for: 2s) then {
        elapsed => {
            if ticks >= 19 and ticks <= 21 and seen <= ticks {
                goto $tests::pass;
            }
            goto $tests::fail(code: 1);
        },
    }
}
```

A restart before `count_start`'s save re-runs it. One inside redoes the save, whose `start` finds
CHECKER's word already 1 and leaves it. One after resumes `COUNTER` at `count` and `CHECKER` at its
entry or its wait. `CHECKER` is in no mode, so it's treated as concurrent with everything.

## 8. What it changes, layer by layer

**Language.** Added: constant records and tables, references with effects in their types,
module-level `var`; for libraries, `@context`, `@runs_in`, `@mode`, `@in_save` and the two
resume-word intrinsics. Seven keywords leave semantics 1.1 (none is in the grammar, so crates/syntax
loses nothing); `@interrupt(T5RUPT)` and `@period` go; `@load_limit` goes on a `Program`. New
library files: `<stdlib>/job.moon`, `task.moon`, `program.moon` (`select`, `fly`, `P00`),
`dsky.moon`.

**Semantics.** Section 8 is rewritten in two parts, the facilities (2.1) then `<stdlib>`'s jobs,
tasks and timers (3.2, 3.3); 9 and 10 follow 3.5 and 3.4; 17.3 is settled (3.2); 6.7 gains the
several-jobs argument (3.4); 7, 11, 12 and 14 lose `DELAYJOB`, the capacity counts and the
`PHSCHNGX` lowering, and gain slots, entries and T3RUPT's sum.

**Compiler.** Nothing names `Job`, `Periodic` or `Program`. Roots are found from marked constants
and hand-offs, code is copied per root, root and resume tables emitted; `Lir::phase_word` and
`Lir.restarts` become a per-root list, and the 7-bit phase and its silent spill go. A save's last
step writes the resume word, `@in_save` subs inlined before it. The analyses are those of
facility 5. program.agc.in loses `PROGSTRT`, `SYSMAIN`, `SYSEXIT`, `SLEEPUNT` and the restart
table; `Body.wakes_at` goes. The only new IR is the resume word, a place kind.

**Runtime.** Section 4.3; runtime/interface.moon loses `$runtime::phase_change`, `start`,
`schedule` and `sleep`, and gains `SLEEPJOB`, the tables and pinball's roots.

**Tests.** The restart sweep stays the main tool and sweeps more: the two-job arm program (3.4),
7.2, a program change mid-wait, a `stop` of a job paused at a yield point, a GOJAM inside `safe:`.
tests/runtime/ loses `groups` and `phschngx`, rewrites the Executive and Waitlist tests, and gains
a GOJAM mid-insert in the timer list and a state word out of range. A deliberately broken restart
walk must fail the sweep, as the broken save does today.

## 9. What it costs

Estimates; the build report gives real numbers.

- **Erasable.** Luminary's tables (core sets 96, VAC 220, Waitlist 26, `DELAYLOC` 3, phase tables
  12, `TBASE`/`PHSPRDT` 12, save-pending 6, restart counts 6) take **381 words** whatever the
  program. Here: 18 words a job, 44 more with the interpreter, overlaid across programs; 4 a timer
  entry; 4 for the key queue. For 7.1, **about 140 words**.
- **Fixed.** About 950 words of Executive, Waitlist, phase tables and restart routine go; about 550
  come back (scheduler 200, timer list 150, restart walk 120, saves 60).
- **Work.** About what the old proposal's would be, spent differently: no groups, phase encoding,
  two-step start or rules for `Job` and `Program`; instead the marks, `@in_save`, the tables and
  modes, each testable with a root type a test library declares. The scheduler is small but
  flight-critical, so its tests are the work.

## 10. Order of work

Nothing built uses jobs, tasks or programs, so no program changes.

1. **Constant records, tables and references**, before phase 4.
2. **The facilities and the scheduler under today's one job**: marks, tables, `@in_save`, slots,
   the walk, the timer list, `SLEEPJOB` in place of group 1, with `MAIN` the only root. Every
   program and the full sweep stay green, which tests the new restart path against all of phase 3.
3. **Several jobs**: `start`/`stop`/`running`, copies per root, yield points, `examples/jobs.moon`.
4. **Tasks**: `Periodic`, `schedule`/`cancel`, T5, the interrupt checks; Checkpoint E.
5. **Programs and abort**: modes, `select`, `safe:`, P00.
6. **The interpreter's areas** (phase 6), then **pinball** (phase 7): the key queue, `Noun`,
   `Verb`, `Computer`, `confirm`, `examples/dsky.moon`.

## 11. Risks

What Luminary's code gave us, and must now be tested instead:
- **Dispatch under load**: Luminary's flew through Apollo 11's 1202s; ours is new. A sweep runs one
  timing, so interleaving runs and a load test (overrunning jobs, a task storm) cover it.
- **The timer list**: a GOJAM mid-insert leaves it half linked; it's rebuilt, and a test does that.
- **Pinball and the interpreter**: written for `NOVAC`, `JOBWAKE` by address and swapped core sets;
  each call is adapted by hand, and `CHANG2` under a GOJAM is a phase 6 sweep case.
- **Marks the compiler trusts**: a `select` that let an unlisted job run on would make the
  one-writer and overlay checks wrong without an error. The sweep runs programs that fail if it did.
- **Losing the 1202 class**: overload shows as lateness, not an alarm that sheds work; the load
  check is the defence (question 10).

## 12. Open questions for Ryan

1. **The compiler provides five facilities (roots, allocation per root, resume points and saves
   with `@in_save`, modes, the checks) and knows nothing of jobs, tasks or programs?**
   Recommended: yes (6.1, option 2). The rest assume it.
2. **On them, a scheduler of our own (C), rather than Luminary's (A) or Luminary's with sized
   tables (B)?** Recommended: C (6.2). The rest assume it.
3. **Keep modes, rather than reduce the facilities further (2.3)?** Recommended: yes.
4. **Starting a running job does nothing, with `$job::running` to ask?** Recommended: yes; it's the
   one answer that stays right when a restart redoes the save.
5. **`start`, `stop`, `schedule` and `cancel` are `@in_save` library subs, settling semantics
   17.3?** Recommended: yes.
6. **Job entries without parameters, jobs as singletons?** Recommended: yes; instances can come
   later as a mark property (2.4).
7. **Program change as `goto $program::select(program: P)`, ending the caller's job unless P lists
   it?** Recommended: yes.
8. **Module-level `var` instead of `shared`; constant records, tables and references with effects
   in their types?** Recommended: yes.
9. **Smaller defaults, each recommended yes:** add `$job::stop`; scheduling a scheduled task moves
   it; a state word without a complement, range-checked; drop V30 and V31; pinball's keys through
   a queue of 4; `confirm` polls every 200 ms until phase 7 wakes it on the key.
10. **No run-time alarm for a job running late; the load check is the defence?** Recommended: yes
    for now; revisit with a real P66 in phase 9.

**`on_error`, deferred.** A state-level handler (state-exits, option F) would be a header clause,
`} on_error { … } {`, after `requires` and `exits`, refining the `Job`'s `on_error` field, which
stays the fallback. Here it would be a second column of the resume table the compiler emits: per
restart point, the handler's entry or 0, which the library's restart walk reads. Nothing here
gets in its way.
