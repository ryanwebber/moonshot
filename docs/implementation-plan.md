# Moonshot implementation plan

This turns the design in [semantics.md](semantics.md) into a sequence of buildable steps. Each
phase ends in something that runs on yaAGC and a checkpoint that has to hold before the next
phase leans on it. [architecture.md](architecture.md) describes the toolchain this plan builds,
and how each phase grows it.

## Status (1 Jan 2027)

Phases 0 to 9 are built, on the `toolchain` branch. Each checkpoint below is ticked with the
test that shows it, or says what changed or what's left. Two things the plan called for were
done differently:
- **The runtime is Moonshot's own scheduler, not Luminary's Executive and Waitlist.** Phase 2
  extracted them with their restart tables; phase 4 replaced them with `runtime/sched/`
  ([runtime.md](runtime.md) section 7), and the adaptations that served them went with them.
  Pinball, the interpreter, alarms and the interrupt handlers are still Luminary's.
- **Phase 9 is a P66 that flies, not yet a measured comparison.** `examples/p66.moon` runs
  Luminary's rate-of-descent law on the PIPAs and the throttle, with the DAP holding attitude,
  flown in yaAGC against the harness's world, and `restart::p66_rod` sweeps it. The side-by-side
  with Luminary's P66 (memory and cycles per pass) and `tests/bench/` aren't done.

After phase 9 comes flying in NASSP ([nassp.md](nassp.md)). Built: P63 descent guidance
(`examples/descent.moon`), SERVICER on the PIPAs and landing radar (`examples/servicer.moon`), the
rest of the DAP, the DSKY for the crew, the downlist, the FDAI and the rope and scenario tools.
Not yet: P66 from low gate to touchdown with SERVICER beside the DAP, P64's approach, and the
flights in Orbiter.

## Where we started (26 Dec 2026)

The compiler was about 2,800 lines of Rust:
- a LALRPOP grammar (`src/moonshot.lalrpop`) using LALRPOP's built-in lexer;
- `compiler.rs`, which walks the AST and writes assembly text straight away through
  `generator.rs`. There was no IR between them;
- one type, `WORD`, and a call graph used only to reject recursion;
- a 126-line hand-written runtime (`src/embed.agc.in`): a GOJAM entry, a T3RUPT clock and `EXIT`;
- a harness (`tests/programs.rs`, `src/toolchain.rs`) that assembled with yaYUL, ran yaAGC
  under its debugger to a breakpoint at `EXIT`, and read erasable symbols. It ran 22 programs,
  in parallel.

Almost everything in the design sat on three things that didn't exist yet:
1. **An IR.** Range analysis, effects, contexts, the one-writer checks and WCET are all analyses
   over code. They can't be done on a direct AST-to-text compiler.
2. **Luminary's runtime.** States, jobs, tasks, restarts, alarms, the interpreter and pinball all
   lower onto it. It's large, banked, and tied to Luminary's erasable layout.
3. **A harness that can do more than "run to `EXIT` and read a word".** Restart tests, cycle
   measurements and DSKY keystrokes all need it.

So the plan opens with those three, and builds the language on top in an order where every
feature lands on machinery that's already proven.

## The shape of the work

```
            ┌────────────────────────── Phase 0: foundations ─────────────────────────┐
            │  0a front end + diagnostics   0b IR pipeline   0c harness   0d facts     │
            └──────────────┬──────────────────────────────────────────────┬────────────┘
                           │                                              │
        Phase 1: the sequential language                  Phase 2: the runtime from Luminary
        (types, units, checked arithmetic,                (Executive, Waitlist, restart,
         control flow, range analysis)                     alarms, banking; assembly-only tests)
                           │                                              │
                           └──────────────────────┬───────────────────────┘
                                                  │
                             Phase 3: states and restarts (the commit)
                                                  │
                             Phase 4: jobs, tasks, shared data, yield
                                                  │
              ┌───────────────────────────────────┼───────────────────────────────┐
   Phase 5: timing and capacity        Phase 6: the interpreter        Phase 7: programs and DSKY
              └───────────────────────────────────┼───────────────────────────────┘
                                                  │
                       Phase 8: memory overlap, banking at scale, the reports
                                                  │
                          Phase 9: a real P66, measured against Luminary
```

Phases 1 and 2 run in parallel once phase 0 is done. Phases 5, 6 and 7 can overlap. WCET starts
in phase 1, as soon as there's an instruction-level IR to count; phase 5 finishes it.

---

## Phase 0: foundations

No new language features. At the end the existing 22 programs pass through the new pipeline,
with better errors.

### 0a. Front end and diagnostics

- **A hand-written lexer** in front of LALRPOP. Units glued to literals (`15_000.0m/s`, `2s`,
  `0.6667Hz`) are one token, and that's easiest to get right, and to explain in an error, in a
  lexer of our own. The grammar keeps LALRPOP and stays LR(1).
- **Spans on every AST node.** File, start and end. Everything after this carries them.
- **One diagnostic type**: severity, a message, a primary span with a label, secondary spans,
  notes, and a "help" line. Plus a renderer that prints the source line with carets. We write the
  renderer ourselves: crates.io is blocked in the build sandbox here, and it's about 200 lines.
- **Several errors per run.** Collect them and stop at the end of a phase, not at the first one.
- Remove `prog` and `inc`, which parse but do nothing; they come back as `program` and modules.

### 0b. The pipeline

```
source → tokens → AST → HIR → MIR → LIR → yaYUL text
```

| Layer | What it is | What works on it |
|---|---|---|
| **AST** | the parse tree, with spans | nothing but lowering |
| **HIR** | names resolved, types attached, every node typed | type checking, units and scales, constant evaluation |
| **MIR** | a control-flow graph per state body, sub, task and verb. Typed operations on virtual slots, explicit checks (`check_overflow`, `check_div`), explicit checkpoints (goto, done) | range analysis, effects, contexts and writers, the once rule (E0412) |
| **LIR** | AGC instructions with labels, banks and a known cost in MCT per instruction | WCET, interrupts-off stretches, peephole, placement, the listing |

- **MIR is where the language's meaning lives.** Each later phase adds MIR operations. Lowering
  to LIR is the only place that knows AGC instructions.
- Every pass is a function from one layer to the next, or an analysis that reads a layer and
  returns diagnostics or facts. No pass reaches back to an earlier layer.
- A `--dump=hir|mir|lir` flag from day one. It's the main debugging tool for the compiler itself,
  and the source of snapshot tests (below).
- Port today's features through the pipeline, then delete the old path.

### 0c. The harness

- **`expect-error` gains a location**: `// expect-error: 4:12 unknown argument`. Plus
  **diagnostic snapshots**: a test `foo.moon` with a `foo.stderr` beside it must produce exactly
  that rendered output. That's how the wording of errors gets reviewed.
- **Cycle counts.** yaAGC counts every MCT, but its debugger doesn't print the count, so the first step is the yaAGC patch series (architecture.md 11.4): `info cycles`, plus `--fast` so runs aren't paced to real time. Each run records
  MCTs between named points. This is groundwork for phase 5: from then on every test compares
  what it measured with the static bound.
- **A structured result** from each run (exit, symbols, alarms raised, cycle counts) instead of
  parsing ad hoc. Later headers (`restart-at`, `keys`) add to it.

### 0d. The Luminary facts

**Done (26 Dec), from the source.** The answers are in `docs/luminary-notes.md`, each with a
file and line in Luminary099, and the semantics doc is fixed to match. Nothing was run in
yaAGC. Both follow-ups are decided (semantics.md 17.2): keep the throttle journal, and add a
yaAGC patch for landing radar input (by phase 9).

The facts are:
- `PHASCHNG` encoding and interrupt handling;
- the counts of restart groups, core sets, VAC areas and Waitlist slots;
- `DELAYJOB`, `CCS NEWJOB`/`CHANG1`;
- which channels GOJAM resets;
- the THRUST counter;
- RADARUPT;
- the noun table format and `V36`;
- the P64→P66 handover;
- SQRT/SIN scaling and the push-down list size.

### Checkpoint A

- [x] The 22 programs pass through HIR → MIR → LIR, and the old code path is gone.
- [x] Every existing error has a span, and the snapshot tests show it (the `.stderr` beside
      each `tests/programs/err_*.moon`, and `crates/compiler/tests/diagnostics.rs`).
- [x] `docs/ir.md` describes the three IRs, at about a page each, and is reviewed by a fresh
      agent and by Ryan. The IR is the decision that's most expensive to change later.
      (The fresh-agent review is in; Ryan's is his at the merge.)
- [x] `luminary-notes.md` covers every item in 17.2, and the semantics doc is updated.

---

## Phase 1: the sequential language

One state, one job, today's minimal runtime. This is everything in the language that doesn't
involve time or concurrency. Failed checks call a test-runtime stub that records the alarm code
in a symbol and goes to `EXIT`, so tests can expect a failure.

Phase 1 adds these, in this order:
1. **Control flow:** `var`, comparisons, unary `-`, `if`, `for`, `while … bound N` with `else`,
   and the "every path ends" check.
2. **Scalar types:** `int`, `bool`, `sp<Bk>`, `dp<Bk>`, literals, `as`, and the scale rules for
   `+ - * /` (semantics 3.1), with **no units yet**. This is the hardest arithmetic, so it lands
   alone.
3. **Checks:** overflow with `TS`, the division guards, narrowing `as`. Then `saturate`, `wrap`,
   `clamp`, `check` and `alarm`.
4. **Units:** dimensions and the named units, unit algebra, glued literals, and units in types.
5. **Ranged types and range analysis** over the MIR. Checks it can prove unnecessary are removed,
   and a check that always fails is a warning. The first **build report** lists the checks that
   remain.
6. **Records, `Option`, `match`, and `vec<sp>`** element by element.
7. **Subs with types:** typed parameters and returns, and named-argument checks carried over.

**The arithmetic needs a reference.** Write a small Rust model of ones'-complement fixed point:
`sp` and `dp`, every operation at every scale, overflow, −0, and saturation. It's the
specification in executable form, and it's what the tests compare against (below).

**Where to focus**
- **Error messages for scales and units.** These are the errors programmers will meet most. A
  message has to say what the two sides are and what would fix it: "`h` is `sp<B24, m>` and `v`
  is `sp<B9, m/s>`; `h / v` is `s`, but `Accel` is `m/s2`." Write the ten most likely mistakes
  as snapshot tests before writing the checker.
- Range analysis kept simple: intervals, path conditions from `if`, and no relational domains.
  Being precise matters less than being predictable, and the report shows what it couldn't prove.

### Checkpoint B

- [x] Example 16.1 compiles and runs, and its report lists exactly the checks the doc expects
      (`examples/time_to_ground.moon`; `example_16_1` in `crates/compiler/tests/report.rs`).
- [x] A differential test passes. It generates random expressions over random scales, compiles
      and runs them on yaAGC, and compares each result, or the failed check, with the Rust model.
      Thousands of cases, in seconds (`crates/moonshot/tests/differential.rs`).
- [x] Straight-line LIR has a static cycle count, and it matches the measured count exactly
      (`straight_line_cost_matches_yaagc` and its record and vec forms). Branchy code is bounded
      by it (Checkpoint F's timing check).

---

## Phase 2: the runtime from Luminary

This runs in parallel with phase 1. It's assembly work, with no language features, and it's
the biggest unknown in the plan.

- **Extract** the Executive, the Waitlist, the restart path (`GOPROG`, `PHASCHNG`, restart tables),
  `ALARM`/`POODOO`/`BAILOUT`, and the T3, T4 and T5 interrupt handling, from Luminary into
  `runtime/`, as yaYUL source assembled together with the program. Keep Luminary's labels and
  comments, so a diff against the original shows what changed. Luminary's source is public domain.
- **Its erasable map**, cut down to what the extracted pieces use. The compiler allocates
  everything else.
- **Banking basics.** The runtime lives in its own fixed banks. Program code goes in other banks,
  and calls cross with `BANKCALL`. Use the simplest placement that works: one bank at a time,
  filled in order. Phase 8 replaces it.
- **The adaptations the design calls for**, each a small, separately reviewed diff:
  - a `PHASCHNG` that leaves interrupts alone;
  - the commit-pending check at the start of the restart path;
  - restart-loop escalation;
  - T5RUPT dispatch to a program task;
  - latching of output discretes.
- **The runtime's interface.** The design says every runtime function declares its type, effect,
  cost, interpreter use and allowed contexts, but it doesn't say where. Decide it here: an
  interface file in Moonshot syntax under `runtime/`, readable only by the compiler, e.g.
  `extern fn $clock::now() -> time { label: "CLOCKNOW", effect: repeatable, cost: 7mct, contexts: any, … }`. It's
  not user syntax.
- **Tests in assembly**, run by the same harness: a job that sleeps and wakes, a Waitlist task,
  two jobs at different priorities, a GOJAM in the middle of each, and the restart path resuming
  every group.

### Checkpoint C

- [x] A hand-written assembly program with two jobs and a task survives a GOJAM at every
      instruction in a chosen range (the restart sweep, below), with Luminary's restart tables.
      Now on the scheduler that replaced them:
      `two_jobs_and_a_task_survive_a_gojam_at_every_instruction`
      (`crates/harness/tests/scheduler.rs`, on `tests/runtime/jobs-sweep.agc`).
- [x] Every adaptation has its own commit, with a test that fails on unmodified Luminary. The
      scheduler removed the ones for `PHASCHNG`, the commit-pending check and escalation, whose
      jobs it now does (escalation is tested in `scheduler.rs`); T5RUPT dispatch and the latched
      discretes keep theirs in `crates/harness/tests/runtime.rs`.
- [x] The interface format is written down and reviewed (`runtime/interface.moon`,
      [runtime.md](runtime.md) section 5; `the_interface_matches_the_runtime` checks it).

---

## Phase 3: states and restarts

This needs phases 1 and 2. It's where the language becomes about restarts, and it's the phase
to get exactly right.

- States with parameters, read-only in their bodies, so a state has one restart point, its entry
  (docs/proposals/restart-model.md).
- The journaled save (rule 4), `goto`, `done` with phase 0 inside the save, and each state's
  restart phases and restart table entries.
- **Effects:** inference over the call graph, and the `once` rule.
- Waits as states: `goto wait(for: d) then goto S(…)` and `goto wait_until(time: t) then goto
  S(…)` (docs/proposals/state-exits.md, 8).
- The `restart-at:` header (semantics 16.6), driven through the yaAGC debugger.

**Where to focus**
- **The restart sweep.** For a small program, force a GOJAM at *every* instruction address the
  program executes, one run per address, and check the final result every time. That turns
  "a restart sees the old state or the new one" from a claim into a test. The runs are short and
  parallel; a few thousand take under a minute. Run small sweeps in every CI run and big ones
  nightly.
- MIR shows commits and checkpoints explicitly, so the once rule and liveness are simple graph
  checks rather than guesswork in codegen.

### Checkpoint D

- [x] Examples 16.2, 16.6 and 16.7 pass, and the assembly 16.7 shows matches what's generated,
      modulo labels. 16.2 and 16.6 in their phase-3 form; full forms in phases 4 and 7.
      (`tests/programs/restart/ex16_2.moon` and `ex16_6.moon`, whose headers list what was
      dropped or substituted; 16.7 is checked by `semantics_16_7_is_what_the_goto_becomes`,
      leaving out by name the two lines that copy 16.2's shared data.)
- [x] The restart sweep is green for every program in `tests/programs/restart/`, every
      instruction with `MOONSHOT_SWEEP=full`.
- [x] A deliberately broken save, with the save-pending check removed, fails the sweep. This
      shows the test can catch the bug (`the_sweep_fails_a_runtime_that_forgets_pending_saves`).

---

## Phase 4: jobs, tasks, shared data, yield

docs/proposals/jobs-and-scheduler.md (accepted, 28 Dec 2026) settles the design: `job`, `task`
and `program` are declarations, on a scheduler of our own (runtime/sched/) in place of
Luminary's Executive and Waitlist, and starting, stopping, arming and selecting are `<stdlib>`
calls (`$core::start`, `$core::arm`, `$program::select`). Its section 10 is this phase's order
of work, step by step, with what each step built.

- `job`: a job table row, a slot and a resume table; starts and stops in the save, journaled
  through a request word; structural yield points, with W0008 for a loop with none; test programs
  with no `program`.
- Waits (`wait` and `wait_until`, states since phase 3) for several jobs at once, on the timer
  list.
- `task`: periodic on its grid from nominal time, or one-shot with `schedule_at`, armed in a save
  and re-armed after a restart. With `timer: Timer::T5`, one task a build runs from T5RUPT, every
  10 cs at most, beside the timer list (examples/dap.moon).
- Module-level `var`: one writer in each program (E0905), the writers' one working copy, published by
  each save; a task's stores staged and published by its end save; first values that can be
  records, `vec`s and `Option`s. A `var` a task writes is at most two words (E0919), read untorn
  with one `DCA`. Not yet: a select setting a writerless
  `Option` to `None`, and `bool`s packed into flagwords.
- **The context analysis:** each root's context (a job's, or the interrupt context for every
  task), one workspace copy per context, and where a task's code can't go (E0906, E0909).
- Outputs: `$dps::engine_on` and `engine_off`, with one writer per program (E0905) and only from
  a root some program lists (E0917). `$lm`, `$lr` and the other bindings come with their hardware
  models.
- `program`: the program table, `$program::select` (`SELECTP`), P00, and abort: a failing root
  ends through the abort path, which selects its program's `abort` program, whose jobs make the
  outputs safe (E0915, E0916 for what such a job can't do). `POODOO` ends everything and
  selects P00.

**Where to focus**
- **Concurrency errors explain both sides.** "`altitude_rate` is written by task `read_radar` and
  by job `rod_guidance`", with both spans, and the context of each.
- **Interleaving tests.** Concurrency bugs depend on timing, so tests vary it. The harness can
  start a program at different TIME values and inject delays, running the same program under many timings, plus the
  restart sweep over tasks.

### Checkpoint E

- [x] Examples 16.4 and 16.5 run, in their phase-4 form: `tests/programs/restart/ex16_4.moon`
      and `ex16_5.moon`, restart-swept, whose headers list what was left out (16.4's `vec<dp>`
      and interpretive gravity, for phase 6; 16.5's noun, for phase 7; timing annotations, for
      phase 5; hardware bindings, as test subs) and why. 16.4 in full is Checkpoint G's.
- [x] Each compile-time rule in sections 8.1 to 8.4 has a test that it rejects what it should:
  - two writers: `err_two_writers`, `err_two_writers_task`, and of an output
    `err_two_output_writers` (E0905);
  - a task that yields or waits: a task's code is subs, which can't `goto` or be `done`
    (`err_task_waits`), and has no yield point (`a_task_never_yields`); a `run` with parameters,
    a result, a caller, a committed action or `once` (`err_task_run`, E0906); `RELINT` in a
    task's code (`err_relint_in_task`, E0909); a task's `OnError::Restart`
    (`err_task_restart`, E0907); a `var` a task writes that one `DCA` can't read
    (`err_task_var_too_long`, E0919);
  - a `commit` in a task: `err_task_run` (E0906);
  - interpretive math in a task: there's no interpretive code until phase 6, so this moves to
    Checkpoint G;
  - the declarations: `err_job_header`, `err_job_priority`, `err_job_block`, `err_task_block`
    (E0901), `err_job_start` (E0902), `err_job_handle`, `err_task_handle` (E0903),
    `err_job_scope`, `err_start_and_stop` (E0904), `err_arm_and_disarm` (E0910),
    `err_schedule_at_periodic` (E0908), `err_var_value` (E0125), `err_requires_var` (E0810),
    `err_erasable_jobs` (E0818), and `warn_loop_without_yield` (W0008).
- [x] A task's staged stores (its working copies, published by its end save) survive a sweep
      that GOJAMs inside the task
      (`tests/programs/restart/task_staged.moon`), and a runtime that doesn't redo a task's
      end save fails it (`the_sweep_fails_a_task_whose_end_save_is_not_redone`).

---

## Phase 5: timing, load and capacity

The cycle counting from phases 0 and 1 grows into the analysis in section 12.

- WCET per task, verb and job segment, with loop bounds, and the cost of the runtime routines
  taken from the interface file.
- `@budget`, and the header fields `period`, `deadline`, `load_limit` and `background`.
- The load check and response-time analysis, with interrupts-off stretches counted as blocking.
- The capacity checks: restart groups, core sets and VAC areas (including jobs a program change
  is ending), and Waitlist slots.
- The **timing report**: per program, per task and per segment, with its margin.

### Checkpoint F

- [x] Every test that runs on yaAGC also checks measured ≤ static for every segment it reached.
      This now runs automatically, not as a separate test (`moonshot::timing::check`, on every
      run in `crates/moonshot/tests/common`).
- [x] The report for 16.5 shows numbers that a hand count of the generated listing agrees with
      ([hand-count.md](hand-count.md): the dispatch, rod_hold's pass, the wake, READ_RADAR's run,
      the P66 load and both responses, to the MCT; the count found SLEEPJOB and T3RUPT short of
      SETT3's wrap, now measured by costs.rs).
- [x] A program built to overload, with an undeclared background load, fails to compile, and the
      message says by how much (`tests/programs/err_overload.moon`, E1006).

---

## Phase 6: the interpreter

- Lower `vec<dp>`, `mat`, `D*D`, `D/D` and the math functions onto Luminary's interpreter, with
  `INTPRET`, packed opcodes, `STORE`/`STODL` and `EXIT`.
- VAC areas: `FINDVAC` for jobs that need one, and the push-down depth check.
- A cost table for interpretive operations, measured once on yaAGC, which feeds phase 5.
- Extend the Rust model to the interpreter's operations, and extend the differential test to
  cover them.

### Checkpoint G

- [x] The servicer example (16.4) runs with real `vec<dp>` arithmetic, and the Rust model agrees
      with it. `examples/servicer.moon` navigates in `dp` vectors on the interpreter, checked
      against the harness's world; the differential test's vector cases check the operations
      against the model. `restart::ex16_4` is still its phase-4 form, in `sp`.
- [x] Interpretive math in a task is a compile error, with a test that it rejects it (3.4):
      `err_dp_times_dp_in_task` (E0921).
- [x] The push-down check rejects an expression that would overflow, with a message that says
      where to split it: `a_region_past_the_limit_is_refused` (E0923,
      `crates/compiler/tests/pushdown.rs`).

---

## Phase 7: programs and the DSKY

> **Design open (27 Dec 2026).** How a flight program declares its programs, nouns and verbs,
> and how it hands the machine to pinball, has no settled design. Semantics section 9 is a
> starting point, not a decision. Ryan would rather it be value-driven and declarative than
> four new keywords (`program`, `noun`, `verb`, `job`), and a design where `main` hands
> constant tables to a runtime state was sketched but not adopted, because it makes that state
> special to the compiler. Any design will probably need some language or runtime support
> beyond today's features (at least compile-time tables in fixed memory, and naming subs and
> states as constants). Settle it in a proposal, reviewed by Ryan, before this phase starts,
> in the same proposal as phase 4's jobs and tasks.
>
> **Accepted (30 Dec 2026):** [proposals/dsky.md](proposals/dsky.md); phase 7 builds from it.

- Import pinball, with the design's two changes: untorn reads, and blank registers for `None`.
- `noun` tables generated in Luminary's format, with unit conversion and the check that the
  format fits the range.
- `verb`: extended verbs in the pinball context, with transactional writes.
- Crew dialogue: flashing a verb and noun and waiting for the response (semantics 9.4, open).
- `program`: `V37` and `$program::change`, with:
  - the ending-job rule, where an ending job tests its group on resume and ends;
  - stale `Option`s set to `None`;
  - `safe:` on abort;
  - all three `on_error` policies.
- The `keys:` header: a script of DSKY keystrokes injected through the patched debugger (architecture.md 11.4), and the DSKY's display decoded from the channel log
  back, so a test can check "V16 N60 shows −00010".

### Checkpoint H

- [x] Example 16.5 runs in full, with crew input from the `keys:` script: `program::ex16_5`
      (V16 N60 and ROD clicks), swept by `restart::ex16_5`; `ex16_5_is_semantics_16_5` checks
      both are semantics 16.5's code.
- [x] A program change GOJAMed at each instruction of its commit lands in one program or the
      other, never in between: `restart::select_once` and `restart::select_save`.
- [x] An abort leaves the outputs in the `safe:` state, checked by reading the output channels:
      `restart::abort_safe`, with `expect-channel:` on channel 11 and the THRUST counter.

---

## Phase 8: memory, banking and the reports

- Overlap job values across states and across programs, and sub workspaces by call graph and
  context.
- Code placement over all the banks, and `EBANK=` handled by the compiler.
- **The memory report**, and the build report as one document: checks remaining, memory, timing
  and capacity, and the trusted list (semantics 12.5). It comes in two forms, readable text and
  JSON, and tests read the JSON. Built: tests read it with `compiler::report::json`, and
  `lists_what_the_compiler_trusts` (crates/compiler/tests/report.rs) checks the trusted list.

### Checkpoint I

- [x] A program that's too big fails and lists its largest contributors: E0819's note the largest
      parts (`the_program_must_fit_in_fixed_memory`), E0818's the largest workspaces
      (`err_erasable_full`, `err_erasable_jobs`).
- [x] Overlap is checked by a test that fills every overlapped region with a pattern on entry and
      checks that no live value was hit: every restart program runs poisoned (`sweep::poisoned`),
      and `the_overlay_s_rules_each_fail_a_program_broken` shows each rule's breakage caught. The
      restart sweep runs over a program with heavy overlap (`restart::overlay_heavy`, which
      `a_restart_program_overlaps_heavily` checks keeps under a third of its words).

---

## Phase 9: a real P66

- Port Luminary's P66 rate-of-descent loop, with its real law, as faithfully as the language
  allows.
- Compare it with the original on the same inputs: results, fixed memory, erasable memory,
  cycles per pass.
- Write up where Moonshot costs more and why. That's the input for the next round of
  optimisation and design.

After that comes flying in NASSP (`docs/nassp.md` says what it needs), in the same effort: the
status at the top says where it stands.

---

## Testing guidelines

**Every feature lands with these tests:**
- **a run test:** a program that uses it and checks the result on yaAGC;
- **an error test** for each rule it adds, with a snapshot of the rendered message;
- **a restart test** if it touches states, jobs, tasks, shared data or outputs: `restart-at` for
  the interesting points, and a sweep for anything with a commit in it;
- **a cycle check**, automatic once phase 5 lands.

Each phase also adds or updates the programs in `examples/` for the features it ships: readable,
commented, one topic a file and listed in `examples/README.md`, each run by `cargo test`.

**The kinds of test, and when to use each:**

| Kind | What it catches | Where |
|---|---|---|
| Unit tests in `src/` | lexer, renderer, IR passes on small inputs | `cargo test` |
| Run tests (`expect:`) | wrong code | `tests/programs/` |
| Error snapshots (`.stderr`) | wrong or unclear messages | beside the test |
| IR snapshots (`--dump=mir`) | unintended changes to lowering | few, for the trickiest lowerings only: they're brittle |
| Differential tests against the Rust model | arithmetic, scaling, checks, −0 | generated, seeded, reproducible |
| Restart sweeps | non-atomic commits, double effects, lost wakeups | small ones in every CI run, big ones nightly |
| Timing offsets | races between jobs and tasks | phase 4 on |
| Measured vs static cycles | wrong WCET | every run, phase 5 on |
| Determinism | output that depends on hash order | every test compiles twice already |
| Luminary comparison | the cost of the abstractions | phase 9, then a benchmark kept in CI |

**Rules of thumb**
- A test should fail for exactly one reason. Prefer many small programs to one big one.
- Every bug fixed gets a test that failed before the fix.
- Seeds for generated tests are printed on failure, and a failing seed becomes a fixed test.
- Keep CI under about 5 minutes. Run long sweeps and big differential runs on a nightly or
  manual workflow.
- When a test needs a Luminary fact, cite `luminary-notes.md`.

## Points of focus that span the phases

- **Error messages are a feature.** Each error says what's wrong, where, why the rule exists, in
  one clause, and what to do. Snapshot tests keep the wording under review. In each phase, write
  the messages for the new rules before or with the checker, not after.
- **The build report is the user interface of the analyses.** Checks remaining, memory, timing,
  capacity and the trusted list are what a programmer reads to trust a build. Start it in phase 1
  with one section, and add a section per phase.
- **The trusted base stays small and listed:** the runtime, the interface file, and `@asm`. Every
  addition to the runtime goes through the same review as the design.
- **The semantics doc stays true.** When building shows the design is wrong, fix the doc in the
  same change, and keep the status at the top of this plan current.
- **No speculative generality.** Each phase builds what its checkpoint needs. The plan says what
  comes later, so no phase has to prepare for it.

## Checkpoints as reviews

Each checkpoint is a merge point for Ryan, and a review:
1. the checkpoint's list, demonstrated by tests in CI;
2. a fresh-agent review of the phase's code against the semantics doc, as was done for the doc
   itself;
3. a short note in the task: what changed in the design, and what the next phase should know.

Checkpoint A (the IR) and checkpoint D (the commit) matter most. Mistakes there are the most
expensive to undo later.

## Running it as mini2 work

One effort, "Moonshot toolchain", with a task for each step of a phase, each mergeable in an hour
or two; a big feature lands as several. Each task branches from `toolchain` and merges back into
it when its tests are green; Ryan merges `toolchain` into `main`. Tasks that run at the same time
own disjoint files.
