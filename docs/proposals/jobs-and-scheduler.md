# Proposal: jobs, tasks and programs on a scheduler of our own

Status: **proposal, for Ryan's review.** Nothing here is built. It settles semantics 8 (jobs, tasks,
shared data) and 9 (programs, nouns, verbs, crew dialogue), which are marked unsettled, before
phase 4 starts (docs/implementation-plan.md). It replaces docs/proposals/programs-and-jobs.md,
which assumed Luminary's Executive, Waitlist and restart groups would stay as they are. It builds
on docs/proposals/restart-model.md (a state is its parameters) and docs/proposals/state-exits.md
(exits, arms, waits as states).

**Headline:** the compiler doesn't know what a job is. It provides a few general facilities for
concurrency, chiefly **context roots** (constants of a library type marked as starting a concurrent
context) and **code that runs inside a save**, and does only what it alone can: find what each
root reaches, allocate memory per context, give each root a resume table, and check the contexts
(section 2, option 2 of 10.1). The scheduler is library and runtime code on those facilities, as
an async executor is in Rust. This proposal's scheduler replaces Luminary's Executive, Waitlist
and restart groups with a static one (option C of 10.2): every job has a slot of its own, a job is
the index of the restart point it's in, timers are a sorted static list, and a restart resumes each
job where its word says. Moonshot's guarantees stay as they are (section 9); the interpreter and
most of pinball stay imported (section 8). For the descent sample (11.1) erasable for scheduling
drops from 381 words to about 140 (section 13). The decisions for Ryan are in section 16.

## 1. Why

Phase 2 imported Luminary's runtime with as few changes as possible, and that was right for
getting a first program onto the AGC. But the runtime was written for a program whose jobs and
tasks were created at run time, by code the assembler couldn't see. Moonshot's compiler sees every
job, every state and every timer before the program runs. Most of what Luminary allocates at run
time, the compiler can allocate when it builds, and most of the limits that come with Luminary's
tables don't need to exist.

These are the limits and indirections Moonshot inherited, checked against runtime/ and the
compiler at d9f2bdf:

| What | Where | What it costs Moonshot |
|---|---|---|
| **6 restart groups** | `NUMGRPS`, `PHASE1`-`PHASE6`, `SAVE1 +5`, `RSTCNT1 +5` | One group per job, so at most six jobs, fewer if tasks need restart groups too (Luminary restarts a task through a group: tests/runtime/groups.agc) |
| **About 62 restart points a group** | the 7-bit phase in `PHSCHNGX`'s word; `Lir::phase_word` | Every state, arm and `wait` copy is a phase today. Past 63 restart points `phase_word` silently spills into the option bits: no check catches it (crates/compiler/src/lower.rs, `phase_word`) |
| **8 core sets, 5 VAC areas** | `MPAC` … `PRIORITY` `+83D`, `VAC1`-`VAC5` | 96 and 220 words of erasable, whatever the program; 1201/1202 if the program creates more jobs than that at once |
| **9 Waitlist slots** | `LST1 +7`, `LST2 +17D` | 1203 when ten timers are pending: periodic tasks, scheduled tasks and every job's pending wait share them |
| **16383 cs per Waitlist call** | `LST1`'s 14-bit deltas, `TIME3` | The old proposal's `Period` type came from it; `LONGCALL` exists in Luminary to get round it |
| **3 `DELAYJOB` slots, 162.5 s** | `DELAYLOC +2` | `SLEEPUNT` loops `DELAYJOB` in 160 s steps (crates/compiler/src/program.agc.in) |
| **A two-step job start** | `PHSCHNGX`, then `NOVAC`/`FINDVAC` | The restart path must reconstruct a job the save activated but `NOVAC` never created; `ALM_JOB_RUNNING` for a start of a running job |
| **Restart tables** | `1.3SPOT`, `SIZETAB`, 3 words an entry | An indirection from phase to `2CADR`, built for hand-assigned phases |

The coordinator's brief listed five of these. Checked, each holds, with these corrections:

1. *Six jobs is arbitrary.* Yes, and it's tighter than that: a restartable task takes a group too,
   and every group has a ceiling of about 62 restart points, which the compiler doesn't check. A
   real P63 with its arms and wait copies would come near it.
2. *Core sets and VAC areas can be a fixed slot per job.* Yes. But a core set isn't only the
   Executive's bookkeeping: the interpreter keeps its registers in it (`MPAC`, `MODE`, `PUSHLOC`)
   at fixed addresses, the running job's set. So the slot keeps Luminary's 12-word layout, and the
   running job's registers stay where the interpreter expects them (section 4.2).
3. *Timers can be static.* Yes. The 16383 cs limit belongs to the Waitlist's deltas, not to the
   hardware: with absolute due times it goes. T5 is different: `TIME5` is reloaded every
   interrupt, so a T5 period really is at most 16383 cs (section 5.1).
4. *Saved calls exist to journal a Luminary job start.* Yes. With a state word per job, starting a
   job is writing that word in the starter's save. The start still happens at the save, since
   that's what makes it journaled, but it's now a write of runtime data, which the rule for a
   job's writes (saved with its `goto`) already covers. No third kind of call is needed (4.3).
5. *Starting a running job is a check on its slot.* Yes, with a catch: the check must give the
   same answer when the restart path redoes the save. "Start it unless it's running" does; an
   alarm decided inside the save doesn't, because the redo finds the job running, started by the
   first try, and raises the alarm falsely (4.3).

Two more the brief didn't list:
- **Pinball starts a job per keystroke.** `KEYRUPT1` does `NOVAC CHARIN` for every key, with the
  key code in the new job's `MPAC`, so a fast typist has several `CHARIN` jobs at once. With one
  slot per job, pinball needs a small key queue instead (section 8.2).
- **V30 and V31 start any address as a job or Waitlist task**, typed by the crew. A static job
  table can't do that, and nothing needs it: they're debugging verbs. They go.

What doesn't change, whatever the scheduler: a journaled job start; priority checks at suspension
points; the context analysis; one writer per shared datum and per output; untorn reads; tasks
re-established after a restart; the abort state, with a repeatable `safe:` sub. Section 9 shows
how this design keeps each.

## 2. What the compiler provides, and what the library does

**The compiler doesn't know what a job is.** It provides a few facilities for concurrency, and the
scheduler, with its jobs, tasks, timers, programs and their rules, is library and runtime code built
on them. It's how Rust supports async executors without shipping one: the language gives futures,
`Waker` and `Send`; tokio decides how tasks are scheduled. On the AGC the facilities are lower
level, because erasable is 2K words, allocated when the program is built, and the hardware is
driven directly, but the split is the same. Section 2.1 lists the facilities and why each can only
be the compiler's; sections 3 to 7 are one scheduler built on them, `<stdlib>`'s; section 2.4 shows
what another could do differently on the same facilities.

### 2.1 The facilities

| Facility | What the compiler does | Why only the compiler can |
|---|---|---|
| **Context roots** | A library record type marked `@context(…)` starts a concurrent context: each constant of it the program reaches is a root. The mark gives the context's **kind** (`resumable`: it has states, saves and a place it resumes after a restart, and is pre-empted only at yield points; `interrupt`: it runs to completion at interrupt level, pre-empting anything) and which fields hold its **entry**, its **priority** or **period**, and the **shares** group of roots run back to back by one interrupt | Only the compiler sees which code each root reaches, through `goto`, calls and references (3.2) |
| **Hand-off parameters** | A library parameter marked `@context(…)` or `@runs_in(R)` says the references in its argument run in another context: `$task::schedule(task: s)` makes `s` an interrupt root; `$dsky::attach(computer: c)` says `c`'s nouns and verbs run in pinball's key job | The same: reachability through values passed to the runtime |
| **Allocation per context** | Frames, sub workspaces and staging areas for each root's code, at fixed addresses; **a copy per root** of a state or sub reached from several; overlay of what's never live at once, including across roots that never run together (modes, below). Plus the **per-root storage** the mark asks for: the scheduler's slot, and the interpreter's area if the root reaches interpretive code | Static allocation is the whole memory model (semantics 11); without knowing the contexts it can't give two concurrent roots separate frames |
| **Resume points** | For each resumable root, a **resume word** and a **resume table** (a `2CADR` for each restart point: state entries, arms, `commit` phases), and a save-pending word. Every save writes the resume word last. The word is 0 when the root isn't running | Only the compiler knows the restart points; they're how it lowers `goto`, arms and `commit` (restart model) |
| **Saves and in-save code** | `goto` lowers to a save routine, as now. A library sub marked `@in_save` runs **inside** the caller's save, under its save-pending word: that's how library writes to runtime tables become transactional. The compiler checks it's repeatable: it stores only its arguments and constants, and tests only what it stores | The save is the compiler's lowering; redo-safety is the once rule's (E0412) |
| **Yield points** | The interface names the yield check (`CCS NEWJOB / TC CHANG1` today) and the compiler places it in resumable code where the timing analysis needs one | Placement needs the timing analysis |
| **Modes** | A record type marked `@mode(roots: …)` lists roots that run only while a constant of it is selected. Roots in no common mode may share memory, and one writer per datum is checked per mode. `safe:` names a field that must hold a sub when the mode's roots command an output | It's an input to allocation and to the one-writer check |
| **The checks** | Per context: what interrupt code may reach (no `goto`, `wait`, `done`, interpretive maths, `commit`; within its budget); one writer per datum and per output; untorn reads, from which kind pre-empts which; the load check, from priorities, periods and shares groups | They're analyses of the whole program's code |
| **Tables** | For each root type, a table of its roots in fixed memory: the constant's address and the per-root storage, resume word and resume table the compiler allocated | The runtime can't find what the compiler placed any other way |

That's all the compiler knows. It doesn't know what starting, stopping, priority order, a timer, a
program change, a restart policy or a DSKY is. `Job`, `Periodic`, `Program`, `$job::start`,
`$task::schedule`, `select` and `fly` are library code (section 3 on), and dispatch, the timer
list and the restart walk are runtime code.

**A mark is a promise**, as an interface cost is. `Program`'s mark promises that only the selected
program's roots run, and `select` must keep it; `Job`'s promises the runtime resumes a job only at
its resume table's entries. The compiler checks code, not promises: the runtime's tests and the
restart sweep check these (section 12.5).

```moonshot
// <stdlib>/job.moon: the library's declarations, using the facilities
@context(kind: resumable, entry: entry, priority: priority, storage: 16)
type Job = {
    entry: state(),
    priority: Priority,
    on_error: OnError,
};

@in_save
sub start(job: Job) {
    if $context::resume_word(root: job) == 0 {
        $context::set_resume_word(root: job, to: 1);   // the entry, its first restart point
    }
}

// <stdlib>/task.moon
@context(kind: interrupt, entry: run, period: period, shares: timer)
type Periodic = {
    run: sub(),
    period: Period,
    timer: Timer,
};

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

`$context::resume_word` reads a root's resume word, and `set_resume_word` writes it: they're the
compiler's intrinsics, and the write is allowed only in `@in_save` code and the runtime. Everything
else in that sample is an ordinary record, sub or annotation.

### 2.2 What's lost if the compiler knows nothing

The other end: the scheduler is entirely runtime, and the compiler sees calls that take an address,
as Luminary's `NOVAC` does. Then:

- **No static frames.** The compiler can't tell whether a state runs in two jobs at once, so it
  can't give it fixed frames. Either every state's frame is allocated at run time (Luminary's core
  sets and VAC areas, with 1201 and 1202 when they run out), or two jobs that share a state corrupt
  each other.
- **No interrupt checks.** Nothing stops a task from calling `goto` or the interpreter, or from
  running past its budget.
- **No one-writer or untorn-read checks**, since the compiler can't tell who runs concurrently with
  whom. Semantics 8's guarantees become conventions.
- **No resume tables.** The restart path needs to know where each job resumes; with no compiler
  help that's Luminary's hand-assigned phases and restart groups.
- **No load check or yield placement**, since priorities and periods are run-time arguments.

That's Luminary's model, and it's what Moonshot exists not to be.

### 2.3 Can it be smaller?

The irreducible facts are two: **which code may run concurrently with which, and how it pre-empts**
(the kinds), and **where each concurrent context resumes after a restart** (resume points). Context
roots are the smallest carrier of both. What could go:

- **Modes.** Without them every root is assumed concurrent with every other: no overlay across
  programs, and one writer per datum over the whole program. That's correct, only stricter. It's
  kept because P63 and P66 both write the throttle command (11.1), which is one writer per mode
  and two over the program, and because overlay across programs is most of the saving in
  section 13.
- **Hand-off parameters**, if every root were a constant of a marked type. But a scheduled task is
  a plain sub, and pinball's nouns are called from a runtime job; marking the parameter is simpler
  than wrapping each in a record.
- **In-save code**, if starting a job were a plain store of its resume word. It can't be: a store
  staged by the caller would be written by its save whatever the job did in between, so a job
  started meanwhile by another and gone on to its fifth state would be sent back to its entry. The
  test has to run inside the save.
- **The kind's field names** (`entry:`, `priority:`), if the compiler fixed a record layout. That
  would make the compiler know the record, which is what the split avoids.

### 2.4 What another scheduler could choose on the same facilities

| Choice | `<stdlib>`'s (this proposal) | What a different library could do |
|---|---|---|
| Where a paused job's registers live | A slot per root (`storage: 16`) | A pool of core sets allocated at run time, as Luminary's: `storage: 0` |
| Order | Priority, at yield points | Round robin; or a cyclic executive with no resumable roots but `main` and minor frames as interrupt roots |
| Starting a running job | Does nothing (4.3) | An alarm, or restart from the entry: a different `@in_save` body |
| Instances | One per `Job` constant | Several: a `Job` with `instances: 3` and a storage per instance (the compiler would need the count in the mark: a small extension) |
| Timers | A sorted list of static entries on T3, one task on T5 | A scan of the entries; a timer per task |
| After a restart | Every job resumes where its word says | Only jobs marked `Restart` resume; or any restart is a fresh start |
| Program change | Ends the jobs the new program doesn't list | Keeps every job; or one program at a time with no change at all |
| Keys | A queue and one key job | A job per key, with instances |

What a library can't choose is what the facilities guarantee: the save protocol and the once rule,
the yield points' placement, what interrupt code may do, and the checks.

### 2.5 The `<stdlib>` scheduler in one paragraph

**Each job is a root of kind `resumable`, and has a slot**, the per-root storage its mark asks for:
its registers while it's paused, its wake time, its flags, and its interpreter area if it uses the
interpreter. **A job's state word, the resume word the compiler gives each root, is the job**: 0
when it isn't running, otherwise which of its restart points it's in. A save writes the word with
the state's parameters, so starting a job is writing its word in the starter's save, ending one is
writing 0, and a restart walks the job table and resumes every job whose word isn't 0, at that
point's entry. That extends "a state is its parameters" to the whole program: **a program is its
jobs' state words, their states' parameters, its shared data, the selected program and the timers'
due times**. Everything else the scheduler keeps (who is ready, who is running, the timer list,
`NEWJOB`) is rebuilt from those after a restart. Timers work the same way: each periodic task,
scheduled task and job wake has its own entry, so none can run out. Jobs, tasks, programs, nouns
and verbs are declared as **constants of library record types**, as the old proposal had them;
that part holds, and is kept.

## 3. Declarations: records the library declares

A job, a periodic task, a program, a noun, a verb and the flight computer's table of them are
constants of record types in `<stdlib>/`. Their fields name states and subs, so the language gains
two general features: **constant records and tables** in fixed memory, and **references to subs
and states**. No keyword is added; `job`, `task`, `program`, `noun`, `verb`, `start` and `shared`
go.

| Record | Fields |
|---|---|
| `Job` | `entry: state()`, `priority: Priority`, `on_error: OnError` |
| `Periodic` | `run: sub()`, `period: Period`, `timer: Timer` |
| `Program` | `number: ProgramNumber`, `jobs: [Job]`, `tasks: [Periodic]`, `on_error: OnError`, `safe: Option<sub() repeatable>` |
| `Noun` | `number: NounNumber`, `show: sub() -> Readout`, `load: Option<sub(keyed: Keyed) -> bool>`, `octal: bool` |
| `Verb` | `number: ExtendedVerb`, `run: sub()` |
| `Computer` | `programs: [Program]`, `nouns: [Noun]`, `verbs: [Verb]`, `start: Program` |
| `Readout`, `Keyed` | `r1`, `r2`, `r3`: `Option<Digits>` |

| Type | Definition | Why |
|---|---|---|
| `ProgramNumber`, `NounNumber`, `VerbNumber` | `int in 0 .. 99` | Two DSKY digits |
| `ExtendedVerb` | `int in 40 .. 99` | Verbs below 40 are pinball's own |
| `Priority` | `int in 1 .. 31` | Relative only. Pinball's jobs are 30 (section 8.2), so a program's job above 29 outranks the DSKY |
| `Period` | `time in 1cs .. 1_296_000s` | T3's resolution; 15 days is half the clock's wrap, so due times still compare |
| `Timer` | `T3`, `T5` | The shared timer list, or T5RUPT of its own (section 5.1) |
| `Digits` | `dp<B28> in -99_999 .. 99_999` | Five digits and a sign |
| `OnError` | `Restart`, `Abort`, `Continue` | Semantics 10.2 |

### 3.1 Constant records and tables

```moonshot
const BRAKING_GAINS: Gains = Gains { k_alt: ~0.25, k_rate: ~1.5 };
const SITES: [Site] = [
    Site { lat: ~0.674deg, lon: ~23.47deg },
    Site { lat: ~2.27deg, lon: ~1.42deg },
];
```

- A `const` of a record type lives in fixed memory, laid out as the record is in erasable.
- `[T]` is a **table**: a constant list of `T`, written only in a `const` or as a literal where a
  table is expected. Its length is known when the program is built. `t[i]` needs `i` in
  `0 .. len`, proven or checked as `vec`'s index is; `for x in t` is bounded by the length.
- Tables are read-only and cost no erasable. There are still no arrays in erasable.
- **A record that holds a reference or a table can only be a constant** (`Job`, `Program`, …). It's
  passed as one word, the address of the constant. Records of numbers stay values, as now.

### 3.2 References to subs and states

```moonshot
const N60: Noun = Noun { number: 60, show: n60, load: None, octal: false };
sub n60() -> Readout { … }
```

- A sub's name, written as a value, has its signature as its type: `sub() -> Readout`,
  `sub(keyed: Keyed) -> bool`. A state with no parameters has the type `state()`. One word, its
  CADR. The type includes the effect, between `)` and `->` as in a declaration: a `sub() repeatable`
  takes only a repeatable sub.
- `r.show()` calls through a reference, a `BANKCALL` with the CADR in A.
- A reference to a state is only passed on, in a `Job`. There's no `goto` through one: a job's
  states stay the ones its code names.
- **The analyses follow constants.** A reference comes only from a constant, so at each call
  through one the compiler knows the finite set of subs it may be. The context analysis, effects,
  timing and the one-writer check take the union over that set.

Both are general: a program can use them for a table of gains, of landing sites, or of subs
dispatched on a mode.

### 3.3 What the compiler knows about these types

Only their marks (2.1). `Job` and `Periodic` are context-root types and `Program` is a mode type;
`$task::schedule`'s `task:` and `$dsky::attach`'s `computer:` are hand-off parameters. The compiler
finds every root from the constants the program can reach (the `Job`s and `Periodic`s in the
`Computer`'s programs, the ones passed to `$job::start`, the subs passed to `$task::schedule`) and
from the runtime's own roots in runtime/interface.moon (pinball's key and monitor jobs, 8.2). It
doesn't know what a `Noun` or a `Computer` is: their subs are reached through references, and run
in the key job because `attach` hands them off to it. `fly`, `select` and `confirm` are library code
like any other.

## 4. Jobs

### 4.1 The job table and a job's slot

```moonshot
const SERVICER: Job = Job {
    entry: servicer_start,
    priority: 20,
    on_error: OnError::Restart,
};
```

- **A job is its entry state.** Two `Job` values that name the same entry must agree in every
  field, or it's an error showing both. A job is a singleton: there's no second instance of it.
- **The entry takes no parameters.** It reads what it needs and goes to the job's first real state,
  so a start writes one word and copies nothing into another job's frame.
- **The job's states** are those its entry reaches by `goto`, arms and library states included.
  A state reachable from two jobs, such as `wait`, gets **one copy per job**, as a sub gets one
  workspace copy per context. The report lists the copies.
- `main` stays the program's entry, the one name the compiler already knows. `<stdlib>` declares
  `const MAIN: Job = Job { entry: main, priority: 20, on_error: <--on-error> }`, which makes it a
  root, and the runtime's fresh start starts it.

The compiler emits the **job table**, its table of `Job` roots (2.1): for each, the constant's
address, its resume word, save-pending word and resume table (here called its state word and state
table), its 16 words of storage, and its interpreter area if it reaches interpretive code. Together
they make the job's slot in erasable:

| Slot word | Words | Kept across a restart | What it is |
|---|---|---|---|
| state word | 1 | **yes**, written only by saves | 0: not running. *k*: in its *k*-th restart point (a state's entry, an arm's, a phase). Range-checked at a restart |
| save-pending | 1 | **yes** | The CADR of the save routine running, or 0 (runtime/adapted/save.agc, per job instead of per group) |
| restart count | 1 | **yes**, zeroed by a save | Restarts since the job's last save, for escalation (semantics 10.3) |
| registers | 12 | no: the job resumes at its state's entry | Luminary's core-set layout: `MPAC` ×7, `MODE`, `LOC`, `BANKSET`, `PUSHLOC`, `PRIORITY` |
| wake | 2 | no: re-armed when its wait state re-enters | Its timer entry's due time (section 5.2) |
| flags and link | 1 | no | Ready, sleeping, its place in the timer list |
| interpreter area | 44 | no | Only if it uses the interpreter: Luminary's VAC area, now its own (section 8.1) |

So a job costs 18 words of erasable, 62 with the interpreter, plus its states' frames and staging
area as now. Luminary's tables cost 381 words whatever the program (section 13).

**The state table** replaces the restart tables. Each job has a table in fixed memory, one `2CADR`
per restart point: two words where Luminary's restart tables use three, and indexed by a 15-bit
word, so there's no ceiling of 62. The state word 0 means "not running", so a restart point's
index starts at 1. A restart that finds a state word past its table's end treats the slot as
corrupt and does a fresh start (alarm 1107, as Luminary's `-PHASE` check does). Luminary keeps a
complement word beside each phase for that; with every write of the word inside a save, which the
restart path redoes if it was torn, a range check is enough. (Open question 11.)

### 4.2 Dispatch

The scheduler keeps Luminary's protocol, so that the interpreter, pinball and the hardware all
keep working, and replaces how it finds jobs.

- **The running job's registers** stay at Luminary's core set 0 (`MPAC` … `PRIORITY`, the
  addresses the interpreter and pinball use). A job change copies them into the paused job's slot
  and the next job's out of its own. Luminary swaps them instead, which moves a job to another set;
  with a slot per job, a job's registers must come back to its own.
- **`NEWJOB` at 067** is non-zero when a ready job outranks the running one. A job yields only at
  a **priority check**, `CCS NEWJOB / TC CHANG1`, which the compiler inserts at state entries and
  inside long bodies, as the timing analysis requires (semantics 8.1). The interpreter's own check
  (`CHANG2`) works unchanged. Reading `NEWJOB` is what keeps the Night Watchman quiet, so the
  timing analysis still checks the longest stretch without a check against 0.64 s.
- **`CHANGJOB`** saves the running job's registers into its slot, picks the highest-priority ready
  job by walking the job table (ties go to the earlier row, so it's deterministic), and loads it.
  **It never resumes a job whose state word is 0**: such a job was ended while it was paused (by a
  program change, `$job::stop`, or `abort`), and the scheduler drops it instead, with its unsaved
  working copies. That's the ending-job rule of semantics 9.1, kept in one place in the scheduler
  instead of in a test at every suspension point.
- **Sleep and wake** are by slot: `JOBSLEEP` marks the running job asleep and changes job;
  `JOBWAKE n` marks job *n* ready and sets `NEWJOB` if it outranks the running one. Luminary's
  `JOBWAKE` searches the core sets for a return address; this one is told which job.
- **Idle** is Luminary's `DUMMYJOB` loop, which reads `NEWJOB`.

`PRIOCHNG` (a job changing its own priority) isn't offered. Priority is a field of the `Job`.

### 4.3 Starting and ending jobs

```moonshot
$job::start(job: CHECKER);     // CHECKER runs from its entry, unless it's running already
$job::stop(job: CHECKER);      // CHECKER ends where it is, unless it isn't running
let up = $job::running(job: CHECKER);
```

- **`$job::start` writes the job's state word in the caller's save**: 1 (its entry) if it's 0,
  nothing if the job is running. A restart before the save drops the start, with the rest of the
  unsaved body; one in the middle of the save redoes it, and the redo writes the same word. After
  the save the caller calls `JOBWAKE`, which a restart doesn't need: the restart path makes every
  job with a state word ready.
- **`$job::stop`** writes 0 in the caller's save. The stopped job, paused at a priority check or
  asleep, is dropped by the scheduler the next time it would run (4.2), and its timer entry is
  disarmed in the same save. A job can't stop itself; it ends with `done`.
- **`$job::running`** reads the word: one word, never torn. It reads the saved word, not what the
  caller's own unsaved body has staged.
- **`done`** writes 0 into the job's own state word in its save, then `ENDOFJOB`.
- **From a task**, these happen in the task's save, at its end (5.4); **from a verb or a load**, in
  the key job's save when it returns.

**They're `@in_save` subs (2.1), not runtime calls of a kind of their own.** The old proposal made
`$job::start` a "saved call", marked `at: save`, because under Luminary's Executive a start was a
phase change plus a `NOVAC` that the restart path had to reconstruct. Here each is a few lines of
library code that run inside the caller's save, as section 2.1's `start` shows, and the compiler
checks them as it checks any `@in_save` sub: repeatable, so the once rule (E0412) allows them after
a `commit`, as it allows a write of shared data. The test runs in the save, not in the caller's
body, because that's what makes a start merge: a start writes 1 only over 0, so two jobs that both
start a third don't fight, and a job started meanwhile by another isn't sent back to its entry.
That settles semantics 17.3, and in a general form: any library table that must change with a
`goto` uses the same facility.

**Starting a job that's running.** The library decides, in `start`'s body. The candidates:

| | `$job::start(job: J)` with J running | For | Against |
|---|---|---|---|
| a | **does nothing; J goes on** (recommended) | A start is "make sure J runs", which is repeatable: re-running the caller's body, or redoing its save, gives the same result. The common case, a cycle that starts its helper every pass, needs no test | A start meant to restart J from its entry doesn't; that's `$job::stop` in one save and `$job::start` in the next |
| b | an alarm, as `ALM_JOB_RUNNING` was | Shows a design mistake on the PROG light | Must be decided before the save, staged, and applied by it, or the redo alarms falsely; a cycle that starts a helper must test `running` first |
| c | a precondition the compiler must prove, like `requires` | Mistakes become compile errors | Whether J runs depends on timing, so it can rarely be proven; the program would test `running` everywhere |

With (a), Apollo 11's 1202 can't happen the way it did: an overrunning cycle doesn't create a
second job, it runs late, and the load check (semantics 12.3) is what says whether it can.

### 4.4 How many jobs

There's no count to exceed. A job costs its slot, its frames and its state copies, and the build
fails, as any build that doesn't fit, when erasable runs out, with the memory report listing the
largest users. Jobs of programs that never run together (P63's braking and P66's rate of descent)
can overlay their slots and frames (semantics 11), because a program change writes 0 into an
ending job's word before the new program's jobs start, and the scheduler never resumes a job with
a 0. A job both programs list keeps its slot, and isn't overlaid.

## 5. Timers

### 5.1 Which hardware timer does what

| Timer | Interrupt | Used for | Who claims it |
|---|---|---|---|
| `TIME3` | T3RUPT | **The timer list**: periodic tasks with `timer: T3`, scheduled tasks, job wakes, pinball's monitor and lamp-test timers | The runtime; any number of entries |
| `TIME4` | T4RUPT | Luminary's T4RUPT: the DSKY's display output every 120 ms and its flashing (phase 7), the relays it drives | The runtime only |
| `TIME5` | T5RUPT | One periodic task per program, `timer: T5`: the DAP, whose timing mustn't depend on the list | A program; at most one `T5` task per program, period at most 16383 cs |
| `TIME6` | T6RUPT | Jet on-times, if a DAP needs them (phase 9) | The runtime, through an output |

`TIME1`/`TIME2` stay the mission clock. `@interrupt(T5RUPT)` goes: it's the `timer` field.

### 5.2 Timer entries and the list

Every user of `TIME3` has an **entry of its own**: each `Periodic` with `timer: T3`, each sub used as
a scheduled task, each job (for its wait), and pinball's timers. An entry is its due time, absolute
(two words, mission-clock time), an armed flag, and a link. So no timer can run out, and the
1203 and 1104 alarms go.

The armed entries form a list sorted by due time, as Luminary's Waitlist is. T3 is set for the
head, or for 16000 cs if the head is further off, in which case the interrupt finds nothing due and
sets T3 again. So **a due time can be any distance away**: `LONGCALL`, `DELAYJOB` and `SLEEPUNT`'s
160 s loop go. T3RUPT runs the head while it's due, then sets T3 for the next, as Luminary's
`T3RUPT` and `TASKOVER` do. Arming an entry inserts it in order, a walk of the list.

**The list is rebuilt after a restart.** What survives is each entry's truth: a periodic task's
nominal time, a scheduled task's due time and armed flag (written in saves), and each job's wait,
which its wait state's entry arms again. The links don't survive; the restart path sorts the armed
entries into a new list.

The alternative, no list and a scan of every entry at each T3RUPT, is simpler and has nothing to
rebuild, but costs about 14 MCT an entry in the interrupt, 2.6 ms with 16 entries, all of it
latency for the DAP. Section 10.3 compares them.

### 5.3 Waits

`wait(for: d)` and `wait_until(time: t)` stay library states in `<stdlib>/waits.moon` (semantics 7),
with the deadline as their parameter. Their entry is now short:

```
        EXTEND
        DCA     DEADLINE        # the wait's parameter, a mission-clock time
        TC      SLEEPJOB        # arm the job's entry for it, sleep; return here when it's due
```

`SLEEPJOB` writes the job's due time, inserts its entry and sleeps the job; T3RUPT wakes it when
it's due, or at once if the time has passed. A restart while the job waits resumes it at the wait's
entry, which arms the same deadline again: the timer doesn't start from zero, as now.

A job waits for one thing at a time, so one entry a job is enough. **A wait for an event** (the
crew's key, section 7.5) is the same entry with a second way to wake: the event wakes the job by its
slot. It needs nothing the scheduler doesn't have, which is new.

### 5.4 Periodic and scheduled tasks

```moonshot
@budget(150mct)
sub read_radar() {
    altitude_rate = $lr::velocity_z();
}

const RADAR: Periodic = Periodic { run: read_radar, period: 100ms, timer: Timer::T3 };
const DAP: Periodic = Periodic { run: dap, period: 100ms, timer: Timer::T5 };

$task::schedule(task: beep_off, after: 2s);   // from a state: in its save
$task::cancel(task: beep_off);
```

- **A task is a sub with no parameters** run at interrupt level, because a `Periodic` names it or
  it's passed to `$task::schedule`. There's no `task` keyword.
- **A periodic task** runs while a program that lists it is selected. Its entry keeps its
  *nominal* time, the time it was due, in erasable that's never overlaid. Each run's save advances
  it by the period, so the task doesn't drift.
- **`$task::schedule(task: s, after: d)`** arms `s`'s entry for `now + d`, in the caller's save.
  Scheduling a task that's armed moves it to the new time: the last schedule wins, so the call is
  repeatable. (Luminary would run it twice.) `$task::cancel` disarms it. Both are writes of the
  timer table, saved like `$job::start` (4.3). An entry is disarmed when its task starts, so a
  restart after that doesn't run it again.
- **A task's end is a save.** A task's stores are all or nothing (semantics 8.2): it writes the
  other copy of its double-buffered data and flips the selector. Now the flip, the nominal time's
  advance and any start or schedule it made are one save routine, under the interrupt context's
  save-pending word, which the restart path redoes. Like every save it copies staged values, so a
  redo writes the same words. One save-pending word serves every task, since interrupts don't
  nest.
- **After a restart** a periodic task is armed at its kept nominal time. If that's already past,
  it runs once at once, and its next run goes back on its grid, skipping the periods it missed:
  a restart neither loses a run nor bunches several together. A scheduled task's entry is armed if
  its saved flag says so.

### 5.5 Interrupt context

What runs at interrupt level: T3RUPT and the tasks it runs; the program's `T5` task; T4RUPT's
display output; KEYRUPT, which only queues the key (8.2); the counter interrupts. The context
analysis knows the tasks as roots of kind `interrupt`: every `Periodic` (a marked type) and every
sub passed to `$task::schedule` (a hand-off parameter). It keeps semantics 8.2's rules for
everything they reach:

- no `goto`, `wait`, `done`, interpretive maths or `commit` (a task has no saved state, so nothing
  could stop a restart from repeating a `once` action);
- `@in_save` subs (`$job::start`, `$job::stop`, `$task::schedule`, `$task::cancel`) are allowed,
  in the task's save;
- the worst case fits `@budget`, or 1 ms;
- stores of shared data the task owns, double-buffered when they're more than one word.

**The timer list adds one rule.** Several tasks can come due in one T3RUPT, which runs them all
before it returns. They're one shares group (`Periodic`'s mark says `shares: timer`), so the load
check (semantics 12.3) bounds T3RUPT as the sum of the budgets of the group's roots in the selected
mode, and that sum counts as blocking time for every other interrupt, the DAP's T5RUPT among
them. A program over the limit can give a task `timer: T5`, or shorten its tasks.

## 6. Restarts

### 6.1 What survives, and what's rebuilt

| Kept: written only by saves, never overlaid while live | Rebuilt by the restart path |
|---|---|
| each job's state word, save-pending word and restart count | ready and sleeping flags, `NEWJOB` |
| the frames of the states their words name, and shared data | each job's registers |
| the selected program (`MODREG`) and the abort word (`ABTREG`) | the timer list and its links, T3, T5 |
| each periodic task's nominal time, each scheduled task's due time and flag | each job's wake: its wait state arms it again |
| the interrupt context's save-pending word | the DSKY: the state that asked for a display asks again (7.2) |

### 6.2 A restart, and a fresh start

A **restart** (GOJAM, or `goto restart`, which is `BAILOUT`):

1. Escalation: the restart counts and `RSTLIMIT` (6.5).
2. **Redo the pending saves**: every job's save-pending word, and the interrupt context's, as
   `REDOSAVS` does now, before anything reads a state word.
3. **The abort word.** If `ABTREG` holds an abort, run the selected program's `safe:` sub, select
   P00, and go on (6.4).
4. **Walk the job table.** Each job whose state word is 1 to its table's length is made ready, at
   that restart point's `2CADR`, with its priority, and its interpreter area set if it has one. A
   word past the end is a fresh start (alarm 1107).
5. **Arm the timers**: the selected program's periodic tasks at their nominal times, its `T5` task,
   and every scheduled task whose flag is set; sort them into the list; set T3.
6. Re-issue the engine latch (runtime/adapted/latch.agc) and restart the DSKY's display output.
7. Dispatch the highest-priority job.

A **fresh start** (power-up, V36, an escalated restart loop, a corrupt state word) clears every
slot, timer entry and pending save, initialises shared data, and writes 1 into `main`'s state word.
`FSTRTPND` still counts fresh starts that don't finish (runtime/adapted/escalate.agc). There's no
`SYSMAIN` phase that restarts until `main` is entered, and no `SYSEXIT`: `main` is a job like any
other, and a test ends when no job is running and no timer is armed, at `EXIT`.

Compared with Luminary's restart path, steps 4 and 5 replace `RESTARTS` and its table, variable
and type A/B/C phases, `TBASE` and `PHSPRDT`; and `STARTSB2`'s wiping of the Waitlist, core sets,
VAC areas and `DELAYLOC` becomes "clear the flags and the list", since there's nothing allocated to
take back.

### 6.3 With the restart model

Nothing in the restart model changes; it gets one level wider.

- **A state is its parameters** (restart-model.md, 2): a job is its state word plus those
  parameters, and the save writes both, under the job's save-pending word.
- **The save** stays one routine per `goto`, run through `SAVE` under `INHINT`: it copies the
  staged arguments, the working copies of shared data, the table writes of `$job::` and `$task::`,
  and last the job's own state word. Today's last step is `PHSCHNGX`; it becomes one `TS`:

```
SAV12   EXTEND                  # the arguments of goto rod_hold(commanded: cmd, clicks_seen: c)
        DCA     STG.ROD+0
        DXCH    FR.RODHOLD+0
        CA      STG.ROD+2
        TS      FR.RODHOLD+2
        CA      JS.CHECK        # $job::start(job: CHECKER): only over a 0
        EXTEND
        BZF     +2
        TCF     +3
        CAF     ONE             # CHECKER's entry, its restart point 1
        TS      JS.CHECK
        CAF     SEVEN           # ROD's restart point 7, rod_hold's entry
        TS      JS.ROD          # the job's state word, last
        TCF     SWRETURN
```

- **The once rule** (E0412) is unchanged: nothing may fail between a committed action and the
  save. Writes of the job and timer tables are repeatable, as shared-data writes are.
- **A `commit`, a phase** (semantics 6.3) and an arm are restart points of their job, one entry
  each in its state table, as each is a phase in group 1 today.
- **`requires` and `goto … else`** don't touch the scheduler: the check runs in the caller's body,
  before the save.

### 6.4 With state exits

- **`goto abort`** (semantics 6.6) stages its code, and its save writes `ABTREG` and 0 into every
  job's state word, in one routine. A restart in the middle of it redoes it. The restart path then
  sees the abort, runs `safe:`, which is repeatable, so a GOJAM inside it just runs it again, and
  selects P00 (step 3). In a test program there's no `safe:` and no P00: the abort ends at `EXIT`, as
  now. This is phase 4's "abort whole", with the `SYSABORT` phase replaced by the abort word.
- **`goto restart`** is `BAILOUT`, and the restart path above.
- **Waits as states** keep working as section 5.3 says, with one copy of `wait` and `wait_until`
  per job that uses them.
- **Arms read their captures in place** (semantics 6.7, crates/compiler/src/exits.rs). The argument
  is that nothing writes the caller's frame while its return is pending: only the caller's own body,
  or a save into it, does. exits.rs's module doc proves it for one job. With several:
  - **No other job writes it.** A state belongs to one job, and a library state reached from two
    jobs is copied per job (4.1). Without the copies job B's `goto wait(…)` would overwrite the site
    word job A's pending return reads; with them each job has its own sites, `$site` dispatch and
    E0425 cycle check.
  - **Tasks, verbs and loads don't write it.** They write only shared data, never a state's
    parameters.
  - **Shared data isn't a capture.** An arm that names a shared variable reads it when the arm runs,
    and another writer may have changed it since the `goto`. That's what reading shared data means
    everywhere; semantics 6.7 should say it, since captures do the opposite.
  - **A stopped job's arm never runs.** `$job::stop`, a program change and `abort` write 0 into its
    word in a save; the scheduler drops a job with a 0 before it runs anything (4.2), so the arm
    can't read a frame that's been overlaid since.
  - **Pre-emption in the middle of an arm** changes nothing: the other job has its own frames, and
    subs have a workspace copy per context.

  So the argument holds with per-job copies, and the ending-job rule now lives in one place.
  Phase 4 updates exits.rs's module doc and adds a restart program with two jobs that both wait
  with a pending arm (section 12.5).

### 6.5 Escalation

`RSTLIMIT` and alarm 1110 (semantics 10.3) work per job instead of per group: a job that restarts
more than `RSTLIMIT` times without saving escalates to `abort`. A save the restart path redoes
isn't progress, as now.

## 7. Programs, nouns, verbs and crew dialogue

The old proposal's design here holds: these are values, and `main` hands over to an ordinary
library state. What the scheduler changes is what a program change does.

### 7.1 Programs and changing program

```moonshot
@load_limit(85%)
const P66: Program = Program {
    number: 66,
    jobs: [SERVICER, ROD],
    tasks: [RADAR],
    on_error: OnError::Restart,     // for its tasks, verbs and loads (semantics 10.2)
    safe: Some(engine_safe),        // what an abort leaves the outputs at
};
```

**`goto $program::select(program: P)`** changes program. It's a runtime state, like `abort`, and its
save does, in one routine:
- writes `MODREG`;
- writes 0 into the word of every running job P doesn't list, and 1 into the word of every job P
  lists that isn't running; a job in both goes on undisturbed;
- disarms the old program's periodic tasks that P doesn't list, and arms P's new ones, due one
  period from now;
- sets to `None` every shared `Option` whose writer ends and that P gives no other writer
  (semantics 8.3);
- saves the caller's working copies, and writes the caller's own word: 0 if P doesn't list its job,
  1 if it does, so a listed caller starts again from its entry.

A restart before the save stays in the old program; one after it is in the new one. V37 does the
same from the keyboard. The ending jobs are dropped by the scheduler (4.2), so P's jobs can reuse
their memory at once.

`safe:` must be repeatable, which its type says (`sub() repeatable`), and a program whose roots
command an output must have one. That second rule is a mode's, so `Program`'s mark names the
field: `@mode(roots: [jobs, tasks], safe: safe)`. An abort runs the selected program's `safe:`,
then selects P00.

A test program with no `Computer` runs as today: `main`'s job; it may `select` a `Program` to get
periodic tasks or a `safe:` sub.

### 7.2 Nouns

```moonshot
const N60: Noun = Noun { number: 60, show: n60, load: None, octal: false };

sub n60() -> Readout {
    return Readout {
        r1: Some(tenths_fps(rate: commanded)),
        r2: match altitude_rate {
            Some(r) => Some(tenths_fps(rate: r)),
            None => None,                     // a blank register when there's no data
        },
        r3: Some(feet(alt: altitude)),
    };
}
```

- `show` returns what R1 to R3 show; `None` blanks a register. The program converts to display
  units itself, and `as Digits` is the format check: range analysis proves it, or a check remains.
- `show` runs in the key job, so its reads of interrupt-written data are untorn, as any
  job's are.
- `load` converts, range-checks and stores the crew's entry, returning `false` to light OPR ERR.
  Its writes are saved when it returns; the key job is then their one writer.
- `octal: true` shows the low 15 bits in octal (N09, the alarms).
- `$dsky::show(verb: 16, noun: N60)` selects a monitor display. It's repeatable, so a restart that
  re-enters the state that called it puts the display back.

Pinball reads these records instead of Luminary's `NNADTAB` and `NNTYPTAB`: the noun's sub does the
scaling, so pinball's display code needs only "call `show`, show five digits and a sign per
register".

### 7.3 Verbs

```moonshot
const V58: Verb = Verb { number: 58, run: toggle_r2 };

sub toggle_r2() {
    radar_r2_enabled = not radar_r2_enabled;
}
```

An extended verb's `run` runs to completion in the key job and its writes are saved when
it returns. A verb that needs more calls `$job::start`. Pinball's own verbs (V06, V16, V21-V25,
V35, V36, V37) stay; V30 and V31 go (section 1).

### 7.4 The flight computer, and `main`

```moonshot
const FLIGHT: Computer = Computer {
    programs: [$program::P00, P63, P66],
    nouns: [N60, N62],
    verbs: [V58],
    start: $program::P00,
};

state main() {
    goto $program::fly(computer: FLIGHT);
}
```

`fly` is an ordinary state in `<stdlib>/program.moon`:

```moonshot
state fly(computer: Computer) {
    $dsky::attach(computer: computer);   // repeatable: where pinball finds the tables, one word
    goto select(program: computer.start);
}
```

The program, noun and verb numbers in a `Computer` must differ. V36 is a fresh start, which runs
`main` again, so it attaches again. The compiler finds `FLIGHT`'s roots and modes through its
fields; `fly`, `select` and `attach` are library code it knows nothing special about.

### 7.5 Crew dialogue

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

A restart re-runs it, which flashes again: the crew sees the request come back, as in Luminary.
It polls every 200 ms, a short segment a poll. With a slot per job a wake on the key is cheap
(5.3): pinball's key job wakes the job whose slot asked for it, and `confirm` keeps its signature.
`$dsky::enter(noun: N) exits { entered, terminated, }` asks for a load the same way. (Open
question 10.)

## 8. What stays imported from Luminary

### 8.1 The interpreter (phases 5 and 6)

Imported nearly whole. It needs from the scheduler:
- the running job's registers at core set 0's addresses (`MPAC`, `MODE`, `LOC`, `BANKSET`,
  `PUSHLOC`, `FIXLOC`), which 4.2 keeps;
- a work area per interpretive job: the job's own interpreter area, which the job start points
  `PUSHLOC` and `FIXLOC` at, in place of `FINDVAC`'s search. The compiler knows which jobs use it
  (semantics 16.4 says so for the servicer);
- its job-change check (`CCS NEWJOB / TCF CHANG2` in `DANZIG`), which calls the scheduler's
  `CHANGJOB` unchanged.

Tasks can't run interpretive code: the interrupt kind forbids it. A verb or a load runs in the key
job, which gets an interpreter area if anything it reaches is interpretive, as any root does.
Pinball's own decimal conversions are, in Luminary, so the key job likely has one; phase 7 measures.

### 8.2 Pinball (phase 7)

Imported and adapted. In Luminary it runs as several jobs and Waitlist tasks; here as the runtime's
own roots, `Job` constants declared in runtime/interface.moon with assembly entries, with no states
and nothing kept across a restart. The compiler gives them slots like any job's, and the nouns' and
verbs' subs run in the key job because `$dsky::attach`'s parameter hands them off to it:

| Luminary | Here |
|---|---|
| `KEYRUPT1`: `NOVAC CHARIN`, a new job per key, the key in its `MPAC` | KEYRUPT puts the key in a queue of 4 and wakes the **key job** (priority 30), which takes keys until the queue is empty. A fifth key before the job runs is dropped and lights OPR ERR |
| `MONREQ`: a Waitlist task every second, which does `NOVAC MONDO` | The **monitor job** (priority 30) and its timer entry, armed while a monitor display (V16) is up |
| `TSTLTS` lamp test, `VBRQWAIT`, flashing | Timer entries of their own; flashing stays in T4RUPT |
| `ENDIDLE`, `NVSBUSY`: a job sleeps until the crew answers or the DSKY is free, and `JOBWAKE` finds it by return address | The waiting job's slot is recorded, and `JOBWAKE` wakes it by slot (4.2) |
| `NNADTAB`, `NNTYPTAB`, scale routines | The program's `Noun` records (7.2) |
| V30, V31: start any address as a job or task | Removed |

After a restart pinball's jobs are idle and its queue is empty, so a verb or noun half typed is lost,
as in Luminary: the crew sees the display come back blank and types it again. A program's display
comes back when the state that selected it runs again.

Luminary's DISPLAY_INTERFACE_ROUTINES (`GOFLASH`, `GODSP`, `PRIOLARM`) aren't imported: `$dsky::`
calls replace them.

### 8.3 What of runtime/luminary goes, stays or is rewritten

| File | Words (about) | What happens |
|---|---|---|
| EXECUTIVE.agc | 340 | **Rewritten** as runtime/sched.agc: `NEWJOB`, `CHANGJOB`, `CHANG1`, `JOBSLEEP`, `JOBWAKE`, `ENDOFJOB`, `DUMMYJOB` keep their names and protocol; `NOVAC`, `FINDVAC`, `SPVAC`, `PRIOCHNG` and the core-set search go |
| WAITLIST.agc | 240 | **Rewritten** as runtime/timers.agc: the sorted list of static entries; `T3RUPT`'s entry and exit kept; `WAITLIST`, `FIXDELAY`, `VARDELAY`, `LONGCALL`, `DELAYJOB` go |
| PHASE_TABLE_MAINTENANCE.agc | 170 | **Goes**, with `PHASCHNG`, `2PHSCHNG` and runtime/adapted/phschngx.agc |
| RESTARTS_ROUTINE.agc, RESTART_TABLES.agc | 190 | **Go**; the restart walk of 6.2 replaces them |
| FRESH_START_AND_RESTART.agc | 220 | **Rewritten in part**: the hardware set-up, `GOJAM` entry, `ENEMA`, V36 kept; `STARTSUB`'s table wiping and `GOPROG`'s groups replaced by 6.2 |
| ALARM_AND_ABORT.agc | 100 | **Stays**; `POODOO` and `BAILOUT` go to the new restart path |
| INTERRUPT_LEAD_INS, T4RUPT_PROGRAM, DAPIDLER_PROGRAM, SERVICE_ROUTINES, INTER-BANK_COMMUNICATION, FIXED-FIXED_CONSTANT_POOL, SELF-CHECK | | **Stay** |
| adapted/save.agc | | **Kept, changed**: a save-pending word per job and one for the interrupt context, not per group; `SAVBUF` keeps `BUF2` as now |
| adapted/escalate.agc | | **Kept, changed**: counts per job |
| adapted/t5disp.agc, adapted/latch.agc | | **Stay** |

## 9. The guarantees, and how this keeps each

| Guarantee | Compiler facility | `<stdlib>` and runtime |
|---|---|---|
| **A journaled job start** | `@in_save`: `start` runs in the starter's save, under its save-pending word, which the restart path redoes | `start` writes the state word only over 0: a restart before the save drops the start, one inside redoes it, one after finds the word set and resumes the job (4.3) |
| **Priority checks at suspension points** | Yield points placed by the timing analysis | `CCS NEWJOB / TC CHANG1`, the interpreter's `CHANG2`, and every sleep and `ENDOFJOB`; `NEWJOB` stays at 067 for the Night Watchman (4.2) |
| **The context analysis** | Roots and their kinds, found from marked constants and hand-off parameters (2.1, 5.5) | Declares the kinds: `Job` resumable, `Periodic` and scheduled subs interrupt, pinball's jobs as roots of its own |
| **One writer per shared datum and per output** | Checked per mode, `Program` being the mode type | `select` ends the jobs and tasks the new program doesn't list, which is what makes per-mode checking true (7.1) |
| **Untorn reads** | From the kinds: resumable roots pre-empt each other only at yield points, interrupt roots anywhere; the compiler inhibits around exposed multi-word reads of interrupt-written data | Saves run under `INHINT`; a state word is one word |
| **Tasks re-established after a restart** | — | Nominal times and scheduled entries are kept; the restart path arms them (5.4, 6.2) |
| **The abort state, with a repeatable `safe:`** | `safe:`'s type is `sub() repeatable`: a reference's type carries its effect, so only a repeatable sub fits | `abort`'s save writes `ABTREG` and every state word; the restart path runs `safe:`, again after any restart inside it, and selects P00 (6.4) |

## 10. Options considered

### 10.1 The headline: what the compiler knows

| | Option | For | Against |
|---|---|---|---|
| 1 | **The compiler knows jobs**: `Job`, `Periodic` and `Program` are types it has rules for, as the old proposal had them | Direct: each rule says what it's about; the least machinery | The scheduler's design is fixed in the compiler: a different start rule, timer scheme or restart policy is a compiler change; the compiler has three kinds of runtime call (fn, output, saved) |
| 2 | **Facilities only** (this proposal, section 2): context roots, hand-off parameters, per-context allocation, resume points, `@in_save`, yield points, modes, the checks | The scheduler is library and runtime code that can change without the compiler (2.4); `@in_save` and modes are general, and replace saved calls; the compiler stops knowing record layouts | A layer of marks to learn and to keep right; a mark is a promise the compiler can't check, as an interface cost is |
| 3 | **The compiler knows nothing**: the scheduler takes addresses at run time, as Luminary's does | Smallest compiler | No static frames for concurrent code, no interrupt, one-writer or untorn-read checks, no resume tables, no load check (2.2): Moonshot's guarantees become conventions |

**Recommendation: 2.** It's 1's checks with the scheduler's design moved out of the compiler, and
3 gives up what Moonshot is for. With 1 or 2, the scheduler itself is the next choice.

### 10.2 Whose scheduler

On option 2's facilities each of these is a library and runtime, so this choice can be revisited
later without changing the compiler. A and B on them would still have Luminary's ceilings.

| | Option | For | Against |
|---|---|---|---|
| A | **Keep Luminary's**, as phase 2 imported it | Flight-proven, imported and swept already (tests/runtime/sweep.agc, Checkpoint C's program); pinball and the interpreter call it as they were written | 6 jobs, 62 restart points a job, 8 core sets, 5 VAC areas, 9 timers, 16383 cs; 381 words of erasable whatever the program; a start in two steps the restart path must reconstruct; run-time allocation where nothing is dynamic |
| B | **Luminary's code, tables sized by the compiler**: `NUMGRPS`, core sets, VAC areas and Waitlist slots generated to fit | Least new code; the counts follow the program | The 7-bit phase and its ceiling stay, and so do the two-step start, the restart tables, the deltas and `ALM_JOB_RUNNING`. `NUMGRPS` is a constant in loops all through PHASE_TABLE_MAINTENANCE and RESTARTS_ROUTINE, so it's a patch in many places of code we'd be keeping only for its history |
| C | **Our own, static** (this proposal) | No counts to exceed; a job is a state word, which the restart model already understands; erasable falls with the program; the restart path is a walk of a table | New code where Luminary's was flight-proven: the Executive and Waitlist rewritten, the restart path in part; pinball adapted (key queue) |

The difference shows less in the programs than in what can go wrong. What a program writes is
nearly the same under all three; these are the places it isn't:

```moonshot
// A seventh job.
const TELEMETRY: Job = Job { entry: telemetry_start, priority: 5, on_error: OnError::Continue };
// A: error, "more than 6 restart groups". B, C: fine, if erasable has room.

// A cycle that starts a helper every pass.
state guide(due: time) {
    $job::start(job: DISPLAY_REFRESH);
    goto wait_until(time: due) then goto guide(due: due + 2s);
}
// A, B: ALM_JOB_RUNNING every pass the helper hasn't finished, unless `guide` tests first.
// C: the helper is started if it isn't running.

// A wait of four minutes.
goto wait(for: 240s) then goto check_landing_radar;
// A, B: SLEEPUNT waits 160 s, then 80 s, on DELAYJOB, one of 3 slots.
// C: one entry, armed once.

// A periodic task every five minutes.
const HEALTH: Periodic = Periodic { run: health, period: 300s, timer: Timer::T3 };
// A, B: a range error: Period ends at 16383 cs. C: fine.
```

**Recommendation: C.** B keeps most of A's indirections to save writing a scheduler that is small
next to the compiler work phase 4 does anyway. A's flight record is real, but what made it
flight-proven is the restart sweep's job here, and the sweep runs on every build (section 15).

### 10.3 Smaller choices within C

- **Timer list or a scan.** A sorted list (5.2) keeps T3RUPT short: it runs what's due and stops.
  A scan of every entry at each interrupt has no list to rebuild after a restart, but costs about
  14 MCT an entry inside the interrupt (2.6 ms with 16 entries), which is latency for the DAP.
  **List**, rebuilt from the entries' kept due times after a restart.
- **State word: an index or a `2CADR`.** Storing the restart point's `2CADR` itself would save the
  state table, but takes two words a job, and a corrupt word can't be told from a good one. **An
  index**, range-checked.
- **A complement word beside each state word**, as Luminary keeps `-PHASE`. Every write is inside a
  save the restart path redoes, so a tear can't survive; the complement would only catch erasable
  corruption, which the range check catches in part. **No complement** (open question 11).
- **Registers in the slot, or a swap** as Luminary's `CHANGJOB` does. The swap moves a job to
  another core set; with fixed slots, it must come home. **Copy out and in**, 24 words a change.
- **Job entries with arguments** (`$job::start(job: ROD, args: …)`): the start would copy into
  another job's frame in the starter's save, and needs a state-with-arguments value. Not while an
  entry can read shared data.
- **Program change as a call, `$program::change(to: P)`.** The caller's job ends anyway when P
  doesn't list it, and `goto` says so where it happens, as `abort` does. **A `goto`.**
- **Keywords or annotations** instead of library records: six grammar forms for six uses, or a
  second language for lists. The old proposal compared them (its section 9); nothing in the
  scheduler changes that comparison. **Records.**

## 11. Sample programs

### 11.1 Descent: P63 and P66, a noun, a periodic task, three jobs

```moonshot
type Rate = sp<B9, m/s>;
type Cmd = Rate in -10.0m/s .. 1.0m/s;
type Altitude = dp<B24, m> in 0.0m .. 30_000.0m;

const CLICK: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a ROD click
// braking_thrust, rod_thrust, tenths_fps, feet and integrate_step are program subs, not shown.

var altitude_rate: Option<Rate> = None;    // written by read_radar (interrupt)
var altitude: Altitude = 15_000.0m;        // written by the servicer
var commanded: Cmd = -1.0m/s;              // written by rod_hold; N60 shows it

// ── Jobs ──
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

// ── Interrupt level ──
@budget(150mct)
sub read_radar() {
    altitude_rate = $lr::velocity_z();
}

const RADAR: Periodic = Periodic { run: read_radar, period: 100ms, timer: Timer::T3 };

// ── Programs ──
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

// ── The DSKY ──
const N60: Noun = Noun { number: 60, show: n60, load: None, octal: false };

sub n60() -> Readout {
    return Readout {
        r1: Some(tenths_fps(rate: commanded)),
        r2: match altitude_rate {
            Some(r) => Some(tenths_fps(rate: r)),
            None => None,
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

What the compiler finds:
- **Jobs and slots.** Four program jobs (`main`, `SERVICER`, `BRAKING`, `ROD`) and pinball's two.
  `BRAKING` and `ROD` are never in one program, so they share a slot and frames; `main` ends at
  `fly`'s `select`, so it shares with them too. Four slots of 18 words where Luminary has 381 words
  of tables.
- **State tables.** `SERVICER`: its entry, `servicer`, its copy of `wait_until`, the arm: four
  restart points. `ROD`: `rod_start`, `rod_hold`, its copy of `wait`, the arm.
- **Timers.** One entry per job for its wait, `RADAR`'s entry, pinball's monitor entry while N60 is
  up. Nothing to run out.
- **The change to P66** at `braking`'s `select`: one save writes `MODREG`, 0 into `BRAKING`'s word,
  1 into `ROD`'s, leaves `SERVICER`'s alone, arms `RADAR` 100 ms on. A restart before it stays in
  P63; one after it is in P66, with `ROD` at its entry.
- **One writer each**: `altitude` by `SERVICER`, `commanded` by `ROD`, `altitude_rate` by the
  interrupt context; the throttle by `BRAKING` in P63 and `ROD` in P66. `altitude_rate` is set to
  `None` on leaving P66 for P00.

### 11.2 Go for ignition: crew dialogue

```moonshot
const N62: Noun = Noun { number: 62, show: n62, load: None, octal: false };

state ignition_go(tig: time) {
    goto $dsky::confirm(verb: 99, noun: N62) then {
        proceed => { goto ullage(tig: tig); },
        terminate => { goto $program::select(program: $program::P00); },
    }
}

state ullage(tig: time) {
    $task::schedule(task: ullage_on, after: (tig - 7500ms) - $clock::now());
    $task::schedule(task: engine_arm, after: (tig - 100ms) - $clock::now());
    goto wait_until(time: tig) then goto ignition;
}
```

`confirm` is the job's own copy, with its arm reading `tig` in place. The two tasks each have an
entry, scheduled in `ullage`'s save: a restart before it re-runs `ullage`, which schedules both
again, to the same times; one after it finds them armed, or disarmed if they've run.

### 11.3 A test: a program, two jobs and a periodic task

```moonshot
// A periodic task counts; one job copies the count, another checks it after 2 s. The restart
// sweep runs it with a GOJAM at every cycle: no tick may be lost or repeated, and CHECKER must
// run once, whatever the restart hits.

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

`CHECKER` starts once, with restarts anywhere. A restart before `count_start`'s save re-runs it; the
start was unsaved. A restart inside the save redoes it, and the redo writes 1 over CHECKER's word,
which the first try already made 1: still at its entry, since `CHECKER` hasn't run. A restart
after it resumes `COUNTER` at `count` and `CHECKER` at its entry or its wait. `TICK`'s nominal time
is kept, so a restart neither loses a tick nor runs two together.

## 12. What it changes, layer by layer

### 12.1 Language and syntax

- **Added**: constant records and tables (`[T]`), references to subs and states (with their effect
  in the type), module-level `var` for shared data. No keyword.
- **Added, for libraries**: the marks `@context(…)` on a record type or a parameter, `@runs_in(R)`
  on a parameter, `@mode(…)` on a record type, `@in_save` on a sub, and the intrinsics
  `$context::resume_word` and `set_resume_word`. A program can write them, but only a scheduler
  needs to.
- **Removed from semantics 1.1**: `job`, `task`, `program`, `noun`, `verb`, `start`, `shared`.
  None is in the grammar today, so nothing in crates/syntax goes; the doc's list shrinks.
- **Library**: `<stdlib>/job.moon` (`Job`, `Priority`, `OnError`, `$job::start`, `stop`,
  `running`), `<stdlib>/task.moon` (`Periodic`, `Period`, `Timer`, `$task::schedule`, `cancel`),
  `<stdlib>/program.moon` (`Program`, `Computer`, `select`, `fly`, `P00`), `<stdlib>/dsky.moon`
  (`Noun`, `Verb`, `Readout`, `Keyed`, `Digits`, `show`, `attach`, `confirm`, `enter`).
- **Annotations**: `@interrupt(T5RUPT)` goes (the `timer` field). `@period` stays for a job whose
  rate the compiler can't work out; on a task it goes (the `period` field). `@budget`,
  `@deadline` and `@load_limit` stay; `@load_limit` goes on the `Program` constant.

### 12.2 Semantics (docs/semantics.md)

| Section | Change |
|---|---|
| 1.1 Keywords | Seven keywords go |
| 2.1 | `Task` and `Noun` stop being declaration names |
| 6.2 `done` | Writes 0 into the job's state word, not the `SYSEXIT` phase |
| 6.4 Effects, last paragraph | "Saved runtime operations" become writes of the job and timer tables, saved like shared data |
| 6.6 abort | The abort word and every job's state word in one save; `safe:`, P00 |
| 6.7 Exits | The several-jobs argument (6.4 here), and that an arm reads shared data when it runs |
| 7 Waiting | A wait arms its job's own entry, any distance away; `DELAYJOB`, `SLEEPUNT`'s loop and "one Waitlist slot per pending wait" go |
| 8 Jobs, tasks, shared data | Rewritten in two parts: the concurrency facilities (section 2.1: roots, kinds, hand-offs, resume points, `@in_save`, yield points, modes, the checks), then `<stdlib>`'s scheduler on them (sections 3 to 5: job slots, state words, start/stop/running, timer entries, tasks' saves) |
| 9 Programs, nouns, verbs | Rewritten on section 7 |
| 10.2, 10.3 | Policies on `Job` and `Program`; escalation per job |
| 11 Memory model | Rows for job slots and timer entries replace "the runtime's core sets, VAC areas, restart words" |
| 12.2 Annotations | As 12.1 above |
| 12.3 Load check | T3RUPT bounded by the tasks due together (5.5) |
| 12.4 Capacity | The restart-group, core-set, VAC and Waitlist counts go; erasable is the limit |
| 14 Lowering summary | `start` and `PHSCHNGX` rows replaced |
| 16.4, 16.5 | Rewritten in this syntax; 16.6 and 16.7 change where they show `PHSCHNGX` |
| 17.3 Open | The saved-calls question is settled: `@in_save` (4.3) |
| 18 Appendix | Runtime modules: `NOVAC`, `FINDVAC`, `PHASCHNG`, Waitlist go |

### 12.3 Compiler

Everything here is the facilities of section 2.1; none of it names `Job`, `Periodic` or `Program`.

- **Front end**: tables and references (types with effects, layout in fixed memory, calls through
  a CADR, the constant-only rule); module-level `var`; the marks, checked for well-formedness (a
  `@context` type's `entry:` field is a `state()` or `sub()`, and so on).
- **Roots**: find them from marked constants and hand-off parameters; the code each reaches,
  copying a state or sub reached from two; the root tables, resume tables, per-root storage and
  interpreter areas. `Lir::phase_word` and `Lir.restarts` become a per-root list of restart
  points; group 1 and the 7-bit phase go, and so does the silent spill past 63.
- **Saves**: the last step writes the resume word; `@in_save` subs are inlined into the save, after
  the staged copies and before the resume word, and checked repeatable.
- **Analyses**: the context analysis from kinds and the union over references; one writer per
  mode; untorn reads from the kinds; double-buffered interrupt stores; yield points placed by
  timing; the load check with each shares group summed; overlay across modes.
- **Template** (crates/compiler/src/program.agc.in): `PROGSTRT`, `SYSMAIN`, `SYSEXIT`, `SLEEPUNT`
  and the restart-table block go; the root tables and resume tables are generated.
- **MIR and LIR**: a `Body` gets its root; `Body.wakes_at` goes, since a wait is now library code
  calling `SLEEPJOB`. No new IR node beyond the resume-word intrinsics, which are stores and loads
  of a new place kind.

### 12.4 Runtime

As section 8.3: the Executive and Waitlist rewritten small, phase tables and restart tables gone,
the restart path rewritten in part, the adaptations changed to per-job. runtime/interface.moon
loses `$runtime::phase_change`, `$runtime::start`, `$runtime::schedule`, `$runtime::sleep` and
gains the table writes and `SLEEPJOB`. docs/runtime.md's erasable section and its list of
adaptations change with it.

### 12.5 Tests

- **The restart sweep** (crates/moonshot/tests/sweep) stays the main tool, unchanged in how it
  works: a GOJAM at every cycle, one run each, the final result checked. What it sweeps grows:
  - the two-job arm program of 6.4: two jobs, both waiting with a pending arm;
  - 11.3: a periodic task, a start from a save, a job that must run once;
  - a program change in the middle of a wait, and a `$job::stop` of a job paused at a priority check;
  - `abort` with a GOJAM inside `safe:`;
  - a scheduled task and a `cancel` in one save.
- **The runtime's assembly tests** (tests/runtime/): `groups.agc` and `phschngx.agc` go;
  `boot`, `priorities`, `sleep`, `waitlist`, `save`, `sweep`, `escalate`, `progress` and `fsloop`
  are rewritten for slots and entries; `latch`, `t5`, `tasksave`, `chkabort` and `chkfail` stay;
  `costs` measures the new calls. New: a timer list with entries armed out of order and a GOJAM in
  the middle of an insert; a state word past its table's end gives a fresh start.
- **Interleaving runs** (implementation plan, phase 4): the same program at different start times
  and with injected delays, which matters more now that dispatch is our code.

### 12.6 Implementation plan

| Phase | Change |
|---|---|
| 2 (done) | Stays as history: the import got a program onto the AGC. Its Checkpoint C program (tests/runtime/sweep.agc) is rewritten in phase 4 for slots |
| 4 | Starts with the scheduler: job table, slots, state words, the timer list, the restart walk, before the language parts. The checklist loses "one restart group per job" and gains the sweeps of 12.5 |
| 5 | The capacity check shrinks to erasable; the load check adds T3RUPT's sum |
| 6 | The interpreter's area per job, in place of `FINDVAC` |
| 7 | Pinball adapted to runtime jobs, the key queue, timer entries and `Noun` records |
| 9 | A real P66 on all of it; a measure of how near the limits it comes |

## 13. What it costs

Estimates; the build report gives real numbers.

**Erasable.**
- **Luminary's tables today**, whatever the program: core sets 96, VAC areas 220, Waitlist 26,
  `DELAYLOC` 3, phase tables 12, `TBASE`/`PHSPRDT` 12, save-pending 6, restart counts 6: **381
  words**.
- **This design**: 18 words a job, 44 more for one using the interpreter, overlaid across programs;
  4 words a timer entry (due time, flag and link), the nominal times never overlaid; one word for
  the interrupt context's save-pending. For 11.1: four slots (72), one interpreter area if the
  servicer uses it (44), five or six entries (24): **about 140 words**, with pinball's key queue (4).
- **Unchanged from the old proposal**: frames, staging, working copies, double-buffered task data,
  a word per reference or table parameter, pinball's display registers (about 40).

**Fixed.**
- **Runtime**: about 950 words of Executive, Waitlist, phase tables and restart routine go; about
  550 come back (scheduler 200, timer list 150, restart walk 120, saves 60, measured when written).
- **Per state**: 2 words in its job's state table, where the restart tables take 3.
- **Records**: `Job` 3 words plus 3 the compiler adds; `Periodic` 3, `Program` 5, `Noun` 4, `Verb`
  2; a table one word plus its entries. 11.1's are about 70 words.

**Work, compared with the old proposal.**
1. Constant records, tables and references: the same.
2. **The scheduler**: new. Medium: the code is small, but it's flight-critical, so its tests are
   the work (12.5).
3. **The facilities in the compiler**: about the same size as the old proposal's jobs work, spent
   differently. Gone: groups to assign, the phase encoding, the two-step start, the saved-call
   effect class, rules for `Job`, `Periodic` and `Program` themselves. New: the marks, hand-off
   parameters, `@in_save` inlining and its repeatable check, root and resume tables, modes. Each
   is general, so its tests don't need a scheduler: a test library can declare a root type of its
   own.
4. **Programs and pinball**: the same, plus the key queue and runtime jobs, minus Luminary's noun
   tables.

## 14. Order of work

Nothing built uses jobs, tasks, programs, nouns or verbs, so no program changes; the docs do, and the
runtime does under the existing programs.

1. **Constant records, tables and references**, each with an example and tests, before phase 4.
2. **The facilities, and the scheduler under the one job programs have today** (phase 4, first).
   The compiler side: `@context` and `@mode` marks, root tables, resume tables, `@in_save`, the
   resume-word intrinsics, with `<stdlib>`'s `MAIN` the only root. The runtime side: slots, state
   words, the restart walk, the timer list, `SLEEPJOB`, in place of group 1 and its restart table.
   Every existing program and the full sweep must stay green, which tests the new restart path
   against everything phase 3 built. tests/runtime/ moves over in the same step.
3. **Several jobs** (phase 4): `Job` constants as roots, `$job::start`/`stop`/`running`, per-root
   copies, yield points, the two-job arm sweep, `examples/jobs.moon`.
4. **Tasks** (phase 4): `Periodic`, hand-off parameters and `$task::schedule`/`cancel`, tasks'
   saves, T5, the interrupt kind's checks, one writer, untorn reads; Checkpoint E.
5. **Programs and abort whole** (phase 4): modes, `Program`, `select`, `safe:`, P00, without
   pinball.
6. **The interpreter's areas** (phase 6).
7. **Pinball and the DSKY** (phase 7): runtime jobs, the key queue, `Noun`, `Verb`, `Computer`, `fly`,
   `confirm`, `examples/dsky.moon`.

Semantics 1.1, 2.1, 6.2, 6.4, 6.6, 6.7, 7, 8, 9, 10, 11, 12, 14, 16 and 18 are rewritten as each part
lands, describing the language as it then is.

## 15. Risks

What Luminary's code gave us, and what must now be tested instead:

- **Dispatch under load.** Luminary's Executive ran through Apollo 11's 1202s. Ours is new. The
  interleaving runs and a load test (jobs that overrun their cycles, a task storm) cover it; the
  sweep doesn't, because a sweep only runs one timing.
- **The restart path.** `GOPROG` and `RESTARTS` were exercised in flight. The walk of 6.2 is simpler,
  and the sweep exercises it at every cycle of every restart program, which is more than Luminary's
  restarts ever got in test. A deliberately broken restart walk must fail the sweep, as the broken
  save does today (`the_sweep_fails_a_runtime_that_forgets_pending_saves`).
- **The timer list.** An insert interrupted by GOJAM leaves a half-linked list. Only the entries'
  due times and flags survive, so it's rebuilt; a runtime test GOJAMs in the middle of an insert.
- **Pinball's assumptions.** It was written for `NOVAC` and `JOBWAKE` by address. Every call is
  adapted by hand, and the key queue is new behaviour (a fifth key is dropped). Phase 7 measures
  this before committing to it, and tests a fast typist.
- **The interpreter's register layout.** Copying the running job's registers in and out must keep
  every word the interpreter uses. `CHANG2` in the middle of interpretive code, with a GOJAM
  around it, is a sweep case for phase 6.
- **Losing the 1202 class.** A job can't be started twice, so overload shows as lateness, not as an
  alarm and a restart that sheds work. The load check is the defence; whether the runtime should
  also alarm on a late wait is open question 12.
- **Marks the compiler trusts.** A wrong mark, such as a `Program` whose `select` lets an unlisted
  job run on, makes the one-writer and overlay checks wrong without an error. The marks live in
  `<stdlib>` and the interface only, a few lines each, and the restart sweep and the runtime's
  tests run programs that would catch each promise broken: two programs that overlay, a program
  change in the middle of a wait.
- **Bugs that hide in both.** The 7-bit phase spill today is the reminder: a limit nobody checks is
  a miscompile waiting. Every table this design keeps has its size from the compiler, and its
  range checked at a restart.

## 16. Open questions for Ryan

1. **The compiler provides facilities (context roots, hand-off parameters, per-context allocation,
   resume points, `@in_save`, yield points, modes, the checks) and knows nothing of jobs, tasks or
   programs, which are library and runtime code?** Recommended: yes (option 2 of 10.1). It keeps
   every check and moves the scheduler's design out of the compiler. The questions below assume it.
2. **On those facilities, a scheduler of our own (option C of 10.2), rather than Luminary's (A) or
   Luminary's with compiler-sized tables (B)?** Recommended: C. Each job gets a slot, a job is its
   state word, timers have an entry each, and the limits of 6 jobs, 62 restart points, 8 core sets,
   5 VAC areas, 9 timers and 16383 cs go. The questions below assume C.
3. **Keep modes, rather than reduce the facilities further (2.3)?** Recommended: yes; one writer
   per program and overlay across programs need them.
4. **Starting a running job does nothing (it goes on), with `$job::running` to ask?** Recommended:
   yes. It's the one answer that stays right when a restart redoes the save, and it makes a start
   repeatable.
5. **`$job::start`, `$job::stop`, `$task::schedule` and `$task::cancel` are `@in_save` library subs,
   with no "saved call" kind of runtime entry?** Recommended: yes. Settles semantics 17.3.
6. **Add `$job::stop`?** Recommended: yes. A program change needs it anyway; it's the same write.
7. **Scheduling a scheduled task moves it to the new time (last wins), rather than running it
   twice?** Recommended: yes; a task has one entry.
8. **Job entries take no parameters, and jobs are singletons?** Recommended: yes, as before.
   Instances are a later extension of the mark (2.4).
9. **Program change as `goto $program::select(program: P)`, ending the caller's job unless P lists
   it, which then starts again from its entry?** Recommended: yes.
10. **`$dsky::confirm` polls every 200 ms first, and wakes on the key in phase 7?** Recommended: yes;
    the slot makes the wake small, and the signature doesn't change.
11. **A state word without Luminary's complement word, range-checked at a restart?** Recommended:
    yes. Saves already make its writes whole.
12. **No run-time alarm when a job runs late; the load check is the defence?** Recommended: yes for
    now; revisit with a real P66 in phase 9.
13. **Drop V30 and V31 (start any address)?** Recommended: yes.
14. **Pinball's keys through a queue of 4, dropping a fifth with OPR ERR?** Recommended: yes, sized
    again in phase 7.
15. **Module-level `var` instead of `shared`; constant records, tables and references (with their
    effect in the type) as the general features?** Recommended: yes, as the old proposal had them.

**`on_error`, deferred.** A state-level handler (state-exits, option F) would be a header clause,
`} on_error { … } {`, after `requires` and `exits`, refining the `Job`'s `on_error` field, which
stays the fallback. In this design it's a second column of the resume table the compiler emits:
for each restart point, the handler's entry or 0, which the library's restart walk reads. Nothing
here gets in its way.
