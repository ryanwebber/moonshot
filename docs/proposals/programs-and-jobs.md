> Superseded by [jobs-and-scheduler.md](jobs-and-scheduler.md), which redesigns jobs, tasks,
> programs, nouns and verbs on a scheduler of Moonshot's own instead of Luminary's.

# Proposal: jobs, tasks, programs, nouns and verbs as values

Status: **proposal, for Ryan's review.** Nothing here is built. It settles semantics 8 (jobs, tasks,
shared data) and 9 (programs, nouns, verbs, crew dialogue), which are marked unsettled, before
phases 4 and 7 start (docs/implementation-plan.md). It builds on docs/proposals/restart-model.md
(a state is its parameters) and docs/proposals/state-exits.md (exits, arms, waits as states).

## 1. Why

Semantics 8 and 9 sketch six declarations, each a keyword with its own field list: `job`, `task`,
`program`, `noun`, `verb`, and `start` to start a job. Each is a grammar form that the parser, the
resolver and the docs carry for one use. Ryan would rather:

- start a job with a standard-library call, its priority and error policy as arguments;
- declare programs, nouns and verbs as values, not four keywords;
- not have a runtime state that the compiler treats specially, such as an `agc::fly` that `main`
  hands tables to;
- still let `main` jump into a flight routine from the library, driven by nouns and verbs.

Waits showed the way: `after` and `at` became `wait` and `wait_until`, ordinary states in
`<stdlib>/waits.moon`. This proposal does the same for jobs, tasks, programs, nouns and verbs, and
says honestly what the compiler still has to know.

What the runtime guarantees doesn't change with the syntax, and every option below keeps it:
a journaled job start; one restart group per job; priority checks at suspension points; the
context analysis; one writer per shared datum and per output; untorn reads; tasks re-established
after a restart; and the abort state, with a repeatable `safe:` sub.

## 2. The model in one paragraph

A job, a periodic task, a program, a noun, a verb and the flight computer's table of them are
**constants of record types the standard library declares**: `Job`, `Periodic`, `Program`,
`Noun`, `Verb`, `Computer`. Their fields name states and subs, so the language gains **references
to declarations** (a constant value naming a sub or a state) and **constant tables** in fixed
memory. Starting a job is a call, `$job::start(job: SERVICER)`, saved with the caller's next
`goto`. Changing program is a `goto $program::select(program: P66)`, a runtime state like
`abort`. A flight program's `main` is `goto $program::fly(computer: FLIGHT)`, an ordinary library
state. No keyword is added, and six go.

The library's records and their fields. The numbers are ranged types, so a program numbered 100,
or an extended verb numbered 16, is a range error where the constant is written.

| Record | Fields |
|---|---|
| `Job` | `entry: state()`, `priority: Priority`, `on_error: OnError` |
| `Periodic` | `run: sub()`, `period: Period`, `timer: Timer` (`Waitlist` or `T5`) |
| `Program` | `number: ProgramNumber`, `jobs: [Job]`, `tasks: [Periodic]`, `on_error: OnError`, `safe: Option<sub()>` |
| `Noun` | `number: NounNumber`, `show: sub() -> Readout`, `load: Option<sub(keyed: Keyed) -> bool>`, `octal: bool` |
| `Verb` | `number: ExtendedVerb`, `run: sub()` |
| `Computer` | `programs: [Program]`, `nouns: [Noun]`, `verbs: [Verb]`, `start: Program` |
| `Readout`, `Keyed` | `r1`, `r2`, `r3`: `Option<Digits>` |

| Type | Definition | Why |
|---|---|---|
| `ProgramNumber`, `NounNumber`, `VerbNumber` | `int in 0 .. 99` | Two DSKY digits |
| `ExtendedVerb` | `int in 40 .. 99` | Verbs below 40 are pinball's own |
| `Priority` | `int in 1 .. 31` | Luminary's range |
| `Period` | `time in 1cs .. 16383cs` | Waitlist's longest delay |
| `Digits` | `dp<B28> in -99_999 .. 99_999` | Five digits and a sign |
| `OnError` | `Restart`, `Abort`, `Continue` | Semantics 10.2 |

## 3. What can be built from today's features, and what can't

Today's features are states, exits and arms, records, enums, `Option`, `vec`, ranged types,
`match`, consts of numbers, subs, `@asm`, and stdlib modules (`<stdlib>/waits.moon`,
`<stdlib>/tests.moon`).

**Buildable today, in Moonshot, in the library:**
- crew dialogue: `$dsky::confirm` is a state with exits that polls the key (section 8);
- `fly`: a state that attaches the tables and selects the first program (section 7.3);
- what a noun shows: a sub that reads shared data and converts it to display units, with ranged
  types proving it fits five digits (section 7.1);
- an extended verb's body, a program's `safe:` sub, every job's states.

**Not buildable today, however it's spelled.** The compiler must see, before the program runs:
- every job, to give it a restart group, its phases and a core set, and to know which states
  are its;
- every context root: which subs run at interrupt level, which in the pinball job, so it can
  copy workspaces per context, check one writer per datum, and read shared data untorn;
- every program, to know which jobs and tasks are live together (one writer per program, the
  ending-job rule, the load check).

So the compiler can't be ignorant of jobs and programs. What it can avoid is new syntax and a
special state. **The minimum is three general features and a few library types the compiler
recognises:**

1. **Constant records and tables in fixed memory** (section 4.1). A `const` may be a record, or a
   table `[T]` of them. Ryan's "compile-time tables in fixed memory".
2. **References to declarations** (section 4.2): a sub or a state named as a constant value, of a
   type like `sub() -> Readout` or `state()`, called through.
3. **Calls saved with the next `goto`** (section 5.2): `$job::start` and `$task::schedule`. This
   settles semantics 17.3, which phase 4 had to settle anyway.

The library types (`Job`, `Periodic`, `Program`, `Noun`, `Verb`, `Computer`) are ordinary records
in `<stdlib>/`. What's special is that the analyses read constants of those types, the way they
read `Option` or `time`: a `Job` constant is a restart group, a `Periodic`'s `run` sub is an
interrupt-level root, a `Noun`'s subs run in the pinball context. That's knowledge about types,
not a state the program has to go through.

## 4. Two general features

### 4.1 Constant records and tables

```moonshot
const BRAKING_GAINS: Gains = Gains { k_alt: ~0.25, k_rate: ~1.5 };
const SITES: [Site] = [
    Site { lat: ~0.674deg, lon: ~23.47deg },
    Site { lat: ~2.27deg, lon: ~1.42deg },
];
```

- A `const` of a record type lives in fixed memory, laid out as the record is in erasable.
- `[T]` is a **table**: a constant list of `T`, made only in a `const` or as a literal where a
  table is expected. Its length is known at compile time. `t[i]` needs `i` in `0 .. len`, proven
  or checked as `vec`'s index is; `for x in t` is bounded by the length.
- There are still no arrays in erasable. Tables are read-only, so they cost no erasable at all.
- **A record that holds a reference or a table can only be a constant** (`Job`, `Program`, …).
  References come only from constants, so nothing is lost. Its values are passed as one word,
  the fixed-memory address of the constant: a `Program` parameter costs one erasable word,
  whatever the record's size. Records of numbers stay values, as now.

### 4.2 References to subs and states

```moonshot
const N60: Noun = Noun { number: 60, show: n60, load: None, octal: false };   // a sub
sub n60() -> Readout { … }
```

- A sub's name, written as a value, has the type `sub(params) effects -> T`, its signature:
  `sub() -> Readout`, `sub(keyed: Keyed) -> bool`. A state with no parameters has the type
  `state()`. One word: its CADR.
- `r.show()` calls through a reference, with named arguments as usual. It's a `BANKCALL` with
  the CADR in A, a few words more than a direct call.
- A reference to a state is only passed on, to `$job::start` or in a `Job`. There's no `goto`
  through one: a job's states stay the ones its code names.
- **The analyses follow constants.** A reference can only come from a constant, so the compiler
  knows, at each call through one, the finite set of subs it may be: those of that type in the
  constants that can reach it. The context analysis, effects (a call through a `once` sub needs
  `commit`), the timing analysis and the one-writer check take the union over that set. A
  runtime index into a table is fine for the same reason.

That's all the language gains. It's general: a program can use the same features for a table of
gains or landing sites, or a table of subs dispatched on a mode.

## 5. Jobs

### 5.1 Declaring a job

```moonshot
const SERVICER: Job = Job {
    entry: servicer_start,
    priority: 20,
    on_error: OnError::Restart,
};

state servicer_start() {                     // semantics 16.4's first_interval
    let due = $clock::now() + 2s;
    let last = $pipa::counts();
    goto wait_until(time: due) then goto integrate(last: last, due: due);
}
```

- `Job`'s fields are in section 2. No field has a default, so the error policy is always
  written, as semantics 10.2 requires.
- **A job is its entry state.** Two `Job` values that name the same entry must agree in every
  field; otherwise it's an error, which shows both. So `$job::start(job: Job { … })` with the
  record written inline is fine too: that's Ryan's "call into `$job::` with its priority and error
  policy as arguments", and a program that lists the job and code that starts it can share one
  constant instead.
- **The entry takes no parameters.** It reads what it needs (the clock, shared data) and goes to
  the job's first real state. A job's start then copies nothing into another job's workspace: it
  only activates a group at a phase, which makes the journaled start small (5.2). The cost is one
  state per job, a few words of fixed memory and none of erasable. (Open question 1.)
- The job's states are those its entry reaches by `goto`, arms included. A state reachable from
  two jobs, such as `wait` or a library state, gets **one copy per job**, as a sub gets one
  workspace copy per context (semantics 5.1). The report lists the copies. Today two jobs reaching
  one state is an error (semantics 8.1); with library states it can't be. (Open question 3.)
- `main` stays: a program with `state main` gets the job
  `Job { entry: main, priority: 20, on_error: <--on-error> }`, as the template does today.

### 5.2 Starting one: `$job::start`

```moonshot
$job::start(job: SERVICER);              // in a state: takes effect at this state's next save
```

- From a state, the start is **saved with the state's next `goto`, `exit` or `done`**. The call
  sets the job's bit in the caller's staging area. The save routine activates each set bit's
  group at its entry phase with `PHSCHNGX`, under the caller's save-pending word, so a GOJAM in the
  middle of the save redoes it, and the restart path creates the job (`NOVAC`, or `FINDVAC` if it
  uses the interpreter) from its group even if the `NOVAC` after the save never ran. A restart
  before the save drops the start, as it drops every other part of the unsaved body.
- From a task, it happens at once: the task already runs with interrupts inhibited.
- From an extended verb, at the verb's own save (section 7.2).
- **It's not an effect.** It can't fail and doesn't repeat, so it's allowed anywhere a repeatable
  call is, after a `commit` too. The interface marks such calls `at: save`, and the compiler treats
  them as repeatable for E0412. That settles semantics 17.3; `$task::schedule` is the same.
- Starting a job that's running is dropped inside the save, with `ALM_JOB_RUNNING`, as semantics
  8.1 says.
- `done` ends the job and deactivates its group, as now.

What doesn't change: priority checks at waits and long back-edges, inserted by the timing
analysis (semantics 8.1), the Night Watchman limit, and the capacity check against Luminary's
six restart groups, eight core sets and five VAC areas.

## 6. Tasks

A task is a **sub with no parameters** that runs at interrupt level. There's no `task` keyword:
what makes a sub a task is that a `Periodic` names it, or it's passed to `$task::schedule`.

```moonshot
@budget(150mct)
sub read_radar() {
    altitude_rate = $lr::velocity_z();
}

const RADAR: Periodic = Periodic { run: read_radar, period: 100ms, timer: Timer::Waitlist };
const DAP: Periodic = Periodic { run: dap, period: 100ms, timer: Timer::T5 };   // T5RUPT

$task::schedule(task: beep_off, after: 2s);   // from a state: saved with its next goto
```

- A `Periodic` runs while a program that lists it is selected (section 7), rescheduled from its
  nominal time. `Timer::T5` is semantics 8.2's `@interrupt(T5RUPT)`: at most one per program.
- `$task::schedule(task: s, after: d)` takes any `sub()`. From a state, it's saved with the next
  `goto`, as `$job::start` is, so a restart before the save drops it and one after re-arms it.
  From a task, its record is part of the task's all-or-nothing store (semantics 8.2), so the
  restart path re-arms it too.
- Every task rule in semantics 8.2 stays and follows from the context analysis: a sub reached
  from interrupt level can't make a `once` call, use interpretive math, or exceed its budget; its
  stores are double-buffered behind a selector. A sub that's both a task and called from a job
  gets a copy for each.
- The restart path re-establishes the selected program's periodic tasks at their next nominal
  time, scheduled tasks from their saved records, and every job's pending wait (semantics 8.2).

## 7. Programs, nouns and verbs

```moonshot
const P66: Program = Program {
    number: 66,
    jobs: [SERVICER, ROD],
    tasks: [RADAR],
    on_error: OnError::Restart,   // for its tasks, verbs and loads (semantics 10.2)
    safe: Some(engine_safe),      // what an abort leaves the outputs at
};
```

- `Program`'s fields are in section 2. Annotations go on the constant:
  `@load_limit(85%) const P66: Program = …`.
- **Entering** a program starts its jobs from their entries and its periodic tasks. **Leaving**
  ends the old program's jobs that the new one doesn't list, including jobs they started, by
  the ending-job rule (semantics 9.1): an ending job tests its group when it resumes and ends.
  A job in both keeps running.
- **`goto $program::select(program: P)`** changes program. It's a runtime state, like `abort`:
  its save records the new program (`MODREG`), saves the caller's working copies, deactivates the
  ending groups, activates the new ones, and sets to `None` every shared `Option` the new program
  doesn't write. The caller's job ends with it; if the new program lists that job, it starts
  again from its entry. V37 does the same from the keyboard.
- **`safe:`** is required when the program's contexts command an output. It must be repeatable
  (semantics 10.2): the compiler checks that it makes only repeatable calls and no `commit`.
  An abort runs the selected program's `safe:`, then selects P00.
- A test program with no program constant runs as today: `main`'s job, aborts end at `EXIT`. A
  test that wants periodic tasks or `safe:` writes a `Program` and selects it from `main`.

### 7.1 Nouns: a sub that says what to show

```moonshot
const N60: Noun = Noun { number: 60, show: n60, load: None, octal: false };
const N89: Noun = Noun { number: 89, show: n89, load: Some(load_n89), octal: false };

sub n60() -> Readout {
    return Readout {
        r1: Some(tenths_fps(rate: horizontal_velocity)),
        r2: match altitude_rate {               // a blank register when there's no data
            Some(r) => Some(tenths_fps(rate: r)),
            None => None,
        },
        r3: Some(feet(alt: altitude)),
    };
}
```

- `Readout` and `Digits` are in the table in section 2: what a DSKY register shows. `None`
  blanks the register.
- **The program converts to display units itself**, with the units and ranged types it already
  has (`tenths_fps` is a one-line sub). Semantics 9.2's check that "the format can show the
  variable's whole range" becomes the ordinary `as Digits`: range analysis proves it, or a check
  remains and the report lists it. No format strings, no compile-time conversion tables.
- `show` runs in the pinball context, so its reads of interrupt-written data are untorn, as any
  job's are. A value whose registers must agree goes in one record, as semantics 8.3 says.
- **Loads** (V21 to V25): `load` is `sub(keyed: Keyed) -> bool`, with `Keyed` three
  `Option<Digits>`. It converts, range-checks and stores, and returns `false` to reject the entry,
  which lights OPR ERR. Its writes are saved when it returns. The pinball context is then the
  writer of what it stores, so nothing else may write it (semantics 8.3).
- Octal nouns (`N09`, the alarms) have `octal: true` in the `Noun`, and show the low 15 bits.

**Pinball reads these records, not Luminary's tables.** Luminary's `NNADTAB` and `NNTYPTAB` point at
fixed erasable addresses with Luminary's scale routines. Here the noun's sub does the scaling, so
pinball's display code needs only "call `show`, show five digits and a sign per register". That's
one runtime adaptation (the sixth) replacing `LODNNTAB` and the scale-factor routines, which is less
of pinball to import, not more.

### 7.2 Verbs

```moonshot
const V58: Verb = Verb { number: 58, run: toggle_r2 };

sub toggle_r2() {
    radar_r2_enabled = not radar_r2_enabled;
}
```

An extended verb's `run` is a `sub()` in the pinball context: it runs to completion, its writes
are saved when it returns, and one that needs more does `$job::start`. The standard verbs (V06,
V16, V21-V25, V35, V36, V37) stay pinball's.

### 7.3 The flight computer, and `main`

```moonshot
const FLIGHT: Computer = Computer {
    programs: [$program::P00, P63, P66],
    nouns: [N60, N62, N89],
    verbs: [V58],
    start: $program::P00,
};

state main() {
    goto $program::fly(computer: FLIGHT);
}
```

`fly` is an ordinary state in `<stdlib>/program.moon`, with nothing the compiler knows about it:

```moonshot
state fly(computer: Computer) {
    $dsky::attach(computer: computer);    // repeatable: pinball's table, one word
    goto select(program: computer.start);
}
```

- `$dsky::attach` stores the table's address where pinball finds it, in erasable that's never
  overlaid. A V36 fresh start runs `main` again, so it attaches again.
- The program numbers in `programs` must differ, and so must the nouns' and verbs': the checks
  are on the `Computer` constant, where both entries can be shown.
- **What's left special is the types, not `fly`.** The compiler reads `FLIGHT` for its analyses:
  the programs' jobs and tasks, the nouns' and verbs' subs as pinball roots. `fly` could be written
  by the program; the library provides it so that `main` can be one line.

## 8. Crew dialogue

Semantics 9.4 left open how a state waits for the crew. With exits it's a library state:

```moonshot
// <stdlib>/dsky.moon
state confirm(verb: VerbNumber, noun: Noun) exits {
    proceed,
    terminate,
} {
    match $dsky::flash(verb: verb, noun: noun) {    // repeatable: requests the flash, the key so far
        Some(Key::Proceed) => { exit proceed; },
        Some(Key::Terminate) => { exit terminate; },
        _ => { goto wait(for: 20cs) then goto confirm(..); },
    }
}
```

- A restart re-runs it, which flashes again: the crew sees the request come back, as in Luminary.
- It polls every 200 ms. That's one Waitlist slot and a short segment per poll, which the load
  check counts. A wake on the key itself (`JOBWAKE` from pinball) would save the polls, but needs
  a runtime event-wait; it can come later without changing the state's signature. (Open
  question 8.)
- `$dsky::enter(noun: N) exits { entered, terminated }` asks for a load the same way, and
  `$dsky::show(verb: 16, noun: N60)` selects a monitor display, a repeatable call.

## 9. Options considered

| | Form | For | Against |
|---|---|---|---|
| A | keywords: `job rod { … }`, `task`, `program`, `noun`, `verb`, `start` (semantics 8, 9) | Each is checked where it's declared | Six grammar forms for six uses; nothing general comes of them |
| B | annotations: `@job(priority: 22, on_error: restart) state rod_start()`, `@task(period: 100ms) sub` | No keywords | Programs and the computer are lists, which annotations write badly; a second language for values |
| C | **values** (this proposal) | No keywords; jobs and programs are data a program can name, list and pass; the features are general | Needs const records, tables and references; the analyses must follow constants |
| D | `main` hands tables to a runtime `fly` the compiler knows | Small | The compiler treats a state specially; Ryan didn't adopt it |

C is D with the special case removed: `fly` is library code, and what the compiler knows is in the
types and in general rules about constants. **Recommendation: C.**

Within C, also considered:
- **Job entries with arguments**, `$job::start(job: ROD, args: rod_hold(commanded: c, …))`: it
  needs a state-with-arguments value, which is generics or option A of state-exits, and makes the
  journaled start copy into another job's workspace. Not worth it while the entry can read shared
  data.
- **`$program::change(to: P)` as a saved call** instead of a `goto`: the caller would go on and
  end at its own `goto`, but the caller's job ends anyway when it isn't in the new program, and
  `goto` says so where it happens, as `abort` does.
- **Noun registers as format descriptors** (semantics 9.2: `display(x, fmt: "xxxx.x", unit: ft/s)`):
  it needs references to data and compile-time format checks. A `show` sub does the same with
  features the language has.

## 10. Several jobs, and arms that read in place

Arms read their captures, and the return they hand on, in place, from the caller's workspace
(semantics 6.7, crates/compiler/src/exits.rs). The argument is that nothing writes the caller's
workspace while its return is pending: only the caller's own body, or a save into it, can. The
module doc says it assumes one job. With several:

- **Another job can't write it.** A state belongs to one job, so no other job's body or save
  touches its workspace. That holds only if library states are **copied per job** (5.1): if two
  jobs shared one `wait`, job B's `goto wait(…)` would overwrite the site word job A's pending
  return reads. With a copy each, each job's sites, `$site` dispatch and E0425 cycle check are its
  own.
- **Tasks and verbs can't write it.** They write only shared data, never a state's parameters.
- **Shared data isn't a capture.** An arm that names a shared variable reads it when the arm runs,
  not when the `goto` ran, and another writer may have changed it. That's what reading shared data
  means anywhere; the docs should say it about arms, since captures do the opposite.
- **Overlaying jobs across programs** (semantics 11) is the one new risk. A program change ends a
  job, and the new program's jobs may reuse its memory at once. A pending arm of the ending job
  never runs: the job tests its group on resuming, before it reads any parameter, and ends. So the
  ending-job rule covers it, and the overlay must only ever reuse the memory of jobs the change
  ends, never of a job both programs list.
- **Pre-emption in the middle of an arm** changes nothing: the other job has its own frames, and
  subs have a workspace copy per context.

So the argument survives, given per-job copies and the ending-job rule. Phase 4 should update the
module doc in exits.rs and add a restart program with two jobs that both wait, each with a pending
arm, swept with a GOJAM at every cycle.

## 11. Sample programs

### 11.1 Descent: P63 and P66, a noun, a periodic task, two jobs

```moonshot
type Rate = sp<B9, m/s>;
type Cmd = Rate in -10.0m/s .. 1.0m/s;
type Altitude = dp<B24, m> in 0.0m .. 30_000.0m;

const CLICK: sp<B0, m/s> = ~0.3048m/s;    // 1 ft/s a ROD click
// braking_thrust, rod_thrust, tenths_fps and feet are short program subs, not shown.

var altitude_rate: Option<Rate> = None;   // written by read_radar (interrupt)
var altitude: Altitude = 15_000.0m;       // written by the servicer
var commanded: Cmd = -1.0m/s;             // written by rod_hold; N60 shows it

// ── Jobs ──
const SERVICER: Job = Job { entry: servicer_start, priority: 20, on_error: OnError::Restart };
const BRAKING: Job = Job { entry: braking_start, priority: 21, on_error: OnError::Abort };
const ROD: Job = Job { entry: rod_start, priority: 22, on_error: OnError::Restart };

state braking_start() {
    goto braking(clicks_seen: $lm::rod_clicks(), due: $clock::now() + 2s);
}

state braking(clicks_seen: int, due: time) {
    if $lm::att_hold() and $lm::rod_clicks() != clicks_seen {
        goto $program::select(program: P66);    // Luminary's P64-to-P66, at a guidance pass
    }
    $dps::set_thrust(value: braking_thrust(alt: altitude));
    goto wait_until(time: due) then goto braking(due: due + 2s, ..);
}

state rod_start() {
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

const RADAR: Periodic = Periodic { run: read_radar, period: 100ms, timer: Timer::Waitlist };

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
    jobs: [SERVICER, ROD],                     // the servicer runs on undisturbed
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
        r3: Some(feet(alt: altitude)),         // 0..30 km is 0..98,425 ft: proven to fit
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

What the compiler finds: three jobs and three restart groups (plus `main`'s, free once `fly`
selects P63); `read_radar` at interrupt level, its two-word store double-buffered and read untorn
by `rod_hold` and `n60`; `altitude` written only by the servicer, `commanded` only by `ROD`; the
throttle written by `BRAKING` in P63 and `ROD` in P66, one writer each; `wait` and `wait_until`
copied for each job that uses them; `altitude_rate` set to `None` on leaving P66 for P00.

### 11.2 Go for ignition: crew dialogue

```moonshot
const N62: Noun = Noun { number: 62, show: n62, load: None, octal: false };

state ignition_go(tig: time) {
    goto $dsky::confirm(verb: 99, noun: N62) then {
        proceed => { goto ullage(tig: tig); },
        terminate => { goto $program::select(program: $program::P00); },
    }
}
```

### 11.3 A test: a program, two jobs and a periodic task

```moonshot
// A periodic task counts; one job copies the count, another checks it after 2 s. The restart
// sweep runs it with a GOJAM at every cycle: whatever it hits, no tick may be lost or repeated.

var ticks: int in 0 .. 100 = 0;    // written by tick (interrupt)
var seen: int in 0 .. 100 = 0;     // written by the counter job

sub tick() {
    ticks = saturate(ticks + 1);
}

const TICK: Periodic = Periodic { run: tick, period: 10cs, timer: Timer::Waitlist };
const COUNTER: Job = Job { entry: count_start, priority: 10, on_error: OnError::Abort };
const CHECKER: Job = Job { entry: check, priority: 5, on_error: OnError::Abort };

const TEST: Program = Program {
    number: 1,
    jobs: [COUNTER],
    tasks: [TICK],
    on_error: OnError::Abort,
    safe: None,                         // it commands no outputs
};

state main() {
    goto $program::select(program: TEST);
}

state count_start() {
    $job::start(job: CHECKER);          // saved with the goto below: one of TEST's jobs now
    goto count;
}

state count() {
    seen = ticks;                       // a one-word read: never torn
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

`$tests::pass` and `$tests::fail` end the whole test, all jobs, as `EXIT` does today. Both jobs
use `wait`, so each gets its copy (section 10). `CHECKER` belongs to `TEST` because a `TEST` job
starts it: a job started by `main` before the `select` would end with `main`'s program.

`CHECKER` starts once even with restarts. A restart before `count_start`'s save re-runs
`count_start`, but the first start was unsaved and dropped with it. A restart inside the save
redoes the `PHSCHNGX`, which sets the same phase again. A restart after the save resumes at
`count` and doesn't come back to `count_start`. A second start of a `CHECKER` that's already
running, for example from a test that selects `TEST` again, is dropped inside the save with
`ALM_JOB_RUNNING` (5.2), and the running `CHECKER` goes on.

## 12. What it costs

Estimates, for 11.1; the build report gives the real numbers.

**Fixed memory.**
- Records: `Job` 3 words, `Periodic` 3, `Program` 5, `Noun` 4, `Verb` 2, a table one word a
  length plus its entries. 11.1's are about 60 words.
- Code: a state per job entry (about 10 words each); a copy of each library state per job that
  uses it (`wait` is about 20); each noun's `show` sub (30 to 60 words with its conversions); a
  few words per call through a reference.
- Runtime: the job table and program selection (`PROGSEL`, about 100 words); pinball, imported
  in phase 7, about two banks in Luminary, less without the noun tables and scale routines
  (measured when imported).

**Erasable.**
- Per job: its group's phase pair and save-pending word (in the runtime already), its staging
  area (as now), and one word of start and schedule bits if it starts jobs or schedules tasks.
- Per library-state copy: its frame (`wait` is 3 words).
- Per periodic task: 2 words for its nominal time, never overlaid; a task's shared stores twice,
  plus a selector (semantics 8.2).
- Per reference or table parameter: one word. The attached computer: one word.
- Pinball: Luminary's display and keyboard registers, about 40 words.

**Compiler work.**
1. Constant records and tables (4.1): layout in fixed memory, indexing and `for` over a table,
   the constant-only rule. Medium.
2. References (4.2): the types, calls through them, and the set of possible targets each
   analysis takes the union over. Medium.
3. Jobs (phase 4): `Job` constants to groups and phases, a state copy per job, saved calls
   (`$job::start`, `$task::schedule`), priority checks, the context analysis with tasks as roots.
   Large; most of it phase 4 had in any form.
4. Programs and pinball (phase 7): `Program` and `$program::select`, the ending-job rule, stale
   `Option`s, `safe:`, pinball's import and its adapter for `Noun` and `Verb`, `$dsky::confirm`.
   Large; as before.

The features of 1 and 2 are new; 3 and 4 are the phases' own work in a different shape. Compared
with keywords, the parser and resolver lose six forms and gain two (a table type and a reference
type); the analyses read constants rather than declarations.

## 13. What this trims

- **Keywords:** `job`, `task`, `program`, `noun`, `verb`, `start` go from semantics 1.1, and
  `shared` too if module-level `var` replaces it (open question 2).
- **The types `Task` and `Noun` as declaration names** (semantics 2.1) become library records.
- **Format strings and compile-time unit conversion for nouns** (semantics 9.2) go.
- **`$dsky::flash` with an argument that arrives later** (semantics 9.4) isn't needed.
- **`on_error`, deferred.** A state-level handler (state-exits, option F) would be a header
  clause, `} on_error { … } {`, after `requires` and `exits`, refining the job's
  `on_error` field, which stays the fallback. Nothing here gets in its way.

## 14. Migration

Nothing built uses jobs, tasks, programs, nouns or verbs, so no code changes. The docs do:
semantics 1.1, 2.1, 8, 9, 10.2, 16.4 and 16.5 rewritten on this; implementation-plan.md's phase 4
and 7 lists and checkpoints in these terms; `main` stays as it is. Each part adds an example:
`examples/jobs.moon` (phase 4) and `examples/dsky.moon` (phase 7).

Order of work:
1. Constant records and tables, then references, each with an example and tests (before phase 4,
   or its first part).
2. Phase 4: `Job`, `$job::start`, state copies per job, tasks, `Periodic` (test programs select a
   `Program` without pinball), the abort state whole, and the two-job arm sweep (section 10).
3. Phase 7: pinball and the adapter, `Noun`, `Verb`, `Computer`, `fly`, `$dsky::confirm`.

## 15. Open questions for Ryan

0. **Jobs, tasks, programs, nouns and verbs as constant values of library record types (option
   C), rather than keywords (A), annotations (B), or a `fly` state the compiler treats specially
   (D)?** Recommended: C. It adds no keyword, removes six, and what it needs (constant records and
   tables, references to subs and states) is general. The questions below assume C.
1. **Job entries take no parameters?** Recommended: yes. The entry reads the clock or shared data
   and goes on; the start stays a phase change with nothing copied.
2. **Module-level `var` instead of `shared`?** Recommended: yes. A module-level variable is shared
   by definition, the rules (one writer, untorn reads) apply to every one, and a keyword goes.
3. **A state reachable from two jobs is copied per job, rather than an error?** Recommended: copy,
   and list copies in the report. Library states need it.
4. **One restart group per job, a compile error past six?** Recommended: yes, for now. Jobs that
   never run together (P63's and P66's guidance) could share a group later, as Luminary's did.
5. **Library types the analyses know (`Job`, `Periodic`, `Program`, `Noun`, `Verb`, `Computer`),
   rather than annotations?** Recommended: the types.
6. **Program change as `goto $program::select(program: P)`, ending the caller's job?**
   Recommended: yes, like `abort`.
7. **A noun is a `show` sub returning a `Readout`, converted to display units by the program?**
   Recommended: yes; the format check becomes `as Digits`.
8. **`$dsky::confirm` polls the key every 200 ms at first?** Recommended: yes; a wake from pinball
   later, if the load report says it matters.
9. **Saved calls (`$job::start`, `$task::schedule`) aren't a third effect, just repeatable calls
   the interface marks `at: save`?** Recommended: yes. Settles semantics 17.3.
10. **A record that holds a reference or a table is constant-only, passed as one word, with no
    keyword to mark it?** Recommended: yes.
11. **A flight program's `main` is `goto $program::fly(computer: FLIGHT)`, and V36 runs `main`
    again?** Recommended: yes.
