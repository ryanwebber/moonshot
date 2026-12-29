# Proposal: memory — code over all the banks, and erasable reuse with proof

Status: **proposal, for review.** Nothing here is built. It settles how semantics 11 and
architecture 5.8 get built: fixed memory over all the banks (step 4b), then erasable overlay
(a new step, 4m), then switched erasable (8a). It builds on the jobs proposal
([jobs-and-scheduler.md](jobs-and-scheduler.md)): roots, contexts, saves and programs.

Ryan, 29 Dec: *"limited memory is going to be a really tricky problem … We should be looking into
ways to save or re-use memory, overlap memory between tasks/jobs/subs that won't run at the same
time … Anything to minimize the amount of memory we need to allocate with proven correctness."*

## 1. Where memory goes today

Measured on toolchain d5d2c34 over the 130 programs that compile (tests/programs, its restart/,
examples/), with a probe on the LIR and yaYUL's bank usage table.

**Fixed.** All program code and constants go in bank 05; the job, task, program and resume tables
go in fixed-fixed bank 03, after the runtime.

| Bank | Runtime uses | Left for the program | What fills it |
|---|---|---|---|
| 01 | 444 words | 580 | restart path, `REDOSAVS` |
| 02 (fixed-fixed) | 464 | 560 | scheduler, interrupts, constants |
| 03 (fixed-fixed) | ~790 | ~230 | scheduler, `SELECTP`, abort path, then the program's tables |
| 04 | 13 | 1011 | T4RUPT, DAP idler |
| 05 | 0 (template routines 36) | ~990 | **all** the program's code and constants |
| 00, 06-43 | 0 | 33 banks | nothing |

- A state costs about 13 words of code plus a CADR word and a constant or two:
  `many_restart_points.moon` (65 states) takes 963 of bank 05's 1024 words. So **~64 states**.
- A restart point costs 2 words (a `2CADR`) in bank 03: **~110 points** in all jobs together.
- Constants are 6% of program fixed words (1438 of 24953), already deduplicated in one pool.
  **70% of them** (880 of 1251 single words) are values the runtime's fixed-fixed pool already
  has under a name (`ONE`, `ZERO`, `BIT1`-`BIT15`, masks).
- Per-root copies of a body (`LirBody` per context) duplicate 374 words in all (1.5%): small
  here, because tests rarely call one sub from several jobs. It grows as jobs × shared subs.
- 31% of instructions name a workspace word, 14% a constant; 253 calls, 497 state jumps.

**Erasable.** 626 words of unswitched erasable are the program's (E0818). Nothing is overlaid.
Over the 130 programs, leaving out the 19 test words each:

| Class | Words | Share |
|---|---|---|
| job slots (16 a job, 178 jobs) | 2848 | **47%** |
| other scheduler words (resume, save-pending, count, staging, timer entries) | 796 | 13% |
| workspaces (states, subs, arms, waits) | 2304 | 38% |
| `var`s and working copies | 66 | 1% |

The largest program uses 149 of 626 (`select_save.moon`, 5 jobs, of which 108 are scheduler
words). Today's programs are small, so read these as per-unit costs and shares. A P66 with a
servicer, guidance, throttle and display jobs and vector maths will be dominated by workspaces;
the probe's naive overlay (one union per job's states, subs stacked along the call graph) takes
workspaces from 2304 to 1681 words (−27%) on these programs.

## 2. What the compiler owns, and where the AGC bends it

Placement, cross-bank transfers, `EBANK=` and overlay are layout, which the compiler alone can do:
it alone knows the sizes, the call graph, the yields and the saves. The developer writes none of
it. The runtime keeps its own banks and words and states its contract in docs/runtime.md; the
compiler places everything else.

Where the AGC bends the rule that the compiler provides facilities, not policies:
- **Overlap across programs relies on the runtime's select.** The compiler may overlay two jobs no
  program lists together only because `SELECTP` stops a row before any row it starts can run
  (4.3). That makes the program table's semantics part of the compiler's proof. The runtime's
  contract has to say so, and a test has to hold it there.
- **The slot is the runtime's, but its size is the compiler's.** What a job must keep across a
  yield depends on what compiled code holds there (4.5), so `JOBTAB` should say each job's slot
  size, rather than the runtime fixing 16.
- **There is no base register.** Code can't be shared between instances that differ only in their
  workspace without an `INDEX` before every workspace access (3.6). So sharing code means sharing
  the workspace too, which is an overlay question, not a code one.
- **Fixed-fixed is scarce and the runtime needs it.** The runtime's interrupt and scheduler code
  must be in banks 02 and 03; the program gets what's left there only for its tables.

## 3. Fixed memory

### 3.1 The banks

The runtime keeps 01 to 04, as now. The program gets:
- banks 05 to 37: 27 banks, 27,648 words;
- the rest of bank 04 (1011 words) and of bank 01 (580), after the runtime's code;
- bank 00, if a hand-written test shows yaAGC and yaYUL treat it as an ordinary switched bank;
- not banks 40 to 43 for now: they need the superbank bit (channel 7), which `DTCF` (3.2) can't
  set, and 27 banks is twelve times a full bank 05 today.

The runtime's free words in banks 01 and 04 become constants in `agc::runtime`, kept equal to the
assembled runtime by a harness test, as `PROGRAM_ERASABLE` is.

**Fixed-fixed is over budget once the interpreter comes.** Banks 02 and 03 hold 2048 words. The
runtime takes about 1254 of them today (464 in 02, ~790 in 03). The maths proposal's interpreter
needs about 937 more, because it dispatches from fixed-fixed and switches `FBANK` itself. Add
this proposal's own items: the template routines (36), `RESUMEAT` (~12) and ~10 table words a
job. That comes to about 2250 words, roughly 200 more than fixed-fixed holds. Moving the resume
tables out of bank 03 (3.4) frees their space, but it isn't enough. So the runtime has to move
code that compiled code doesn't call on a hot path, and that need not run with `FBANK` arbitrary,
out of fixed-fixed. That means the select (`SELECTP`), the abort path and the restart-only parts
of the scheduler, moved into bank 01 or 04 behind small fixed-fixed entry stubs that switch
`FBANK` with `DTCF`. 4b measures each routine's size and moves enough to leave the interpreter's
937 words free, and a harness test keeps fixed-fixed's free words at or above that figure.

### 3.2 Cross-bank transfers

A switched bank is reached by setting `FBANK`. The cheapest way is **`DTCF`** (`DXCH FBANK`):
with a target's FBANK and address in A and L, one instruction switches the bank and jumps, and
leaves the old FBANK and the return address in A and L. Nothing in the runtime is involved, it
nests, and `EBANK` is untouched.

| | Near (same bank) | Far (`DTCF`) | Luminary's `BANKCALL` |
|---|---|---|---|
| goto, at the site | `TCF` 1 word, 1 MCT | `EXTEND`/`DCA K`/`DXCH FBANK`: 3 words, 7 MCT | `TC POSTJUMP`/`CADR`: 2 words, ~10 MCT |
| call, at the site | `TC` 1 word, 1 MCT | 3 words, 7 MCT | `TC BANKCALL`/`CADR`: 2 words, ~16 MCT |
| callee prologue | `EXTEND`/`QXCH W`: 2 words, 3 MCT | `DXCH W`: 1 word, 3 MCT | as near, plus saving `BUF2` |
| callee epilogue | `EXTEND`/`QXCH W`/`RETURN`: 3 words, 4 MCT | `EXTEND`/`DCA W`/`DXCH FBANK`: 3 words, 7 MCT | `TC SWRETURN`, ~5 MCT |
| per target, in the caller's bank | — | `K`: the target's FBANK and address, 2 words | — |
| return address in the workspace | 1 word | 2 words | 1 word |

`BANKCALL` keeps one return in `BUF2`, so a far call inside a far call must save it: it costs
more words, more cycles and a shared word. **Use `DTCF`.** A sub any of whose callers is in
another bank is *far*: all its callers use the far form (a same-bank caller just loads its own
bank), so each sub has one entry. A far call costs 2 more words at the site and 10 more MCT a
round trip; a far goto 2 words and 6 MCT after a save that costs hundreds.

Calls into the runtime stay `TC`: everything compiled code calls is in fixed-fixed. The template's
`AGREE`, `LIMIT`, `EXIT` and `PROGINIT` (36 words) move from bank 05 to bank 02.

### 3.3 Placement

Each instance's code is one unit, which must fit in a bank (a body over 1024 words is an error
naming it). Units are placed **by context, then along the call graph**: a job's states first, in
MIR order (gotos stay near), then the subs only it calls, depth first; then subs several contexts
share; then the interrupt context's. First fit, a bank at a time, counting each bank's own
constants and CADRs (3.5) and the `K` pairs of its far transfers as units join it. A body that
doesn't fit the open bank starts the next one. It is deterministic, simple, and the report shows
every cross-bank edge (6), so a bad placement is visible. A smarter one (cutting the fewest call
edges) can come later without changing anything else; nothing in the language depends on which
bank code is in.

### 3.4 Resume tables

Each job's resume table moves out of fixed-fixed into a switched bank: the bank of the job's first
state, after its code. `JOBTAB` gains a word, the table's FBANK; its address word stays. The
scheduler reads a point's `2CADR` through a new fixed-fixed routine, `RESUMEAT` (A = row, L =
point; returns the `2CADR` in A, L, with FBANK as it was), about 12 words. `CHANJOB` (bank 03) and
the restart walk (bank 01, which can't switch itself out) both call it.

That takes the ~110-point limit away: a table costs 2 words a point in a switched bank, so the
limit is E0817's 8191 a job, and ~500 points fill a bank. The tables left in bank 03 are the
fixed-size ones (`JOBTAB` 5 words a job, policies, membership masks, `TASKTAB`), ~10 words a job.

A one-word `CADR` a point would halve the table, and so would writing the entry's address into
the resume word instead of a point number. Neither is worth it: the 2CADR carries the job's
`EBANK` (4.6), and numbered points keep the restart's range check (`RSTBAD`) and E0817.

### 3.5 Constants and CADRs

`CAF`, `AD`, `MASK` and the rest address only the current bank and fixed-fixed. So:
- a constant the runtime's fixed-fixed pool has is named there (`ONE`, `BIT14`, …): no copy;
- every other constant goes in a pool per bank, deduplicated within the bank;
- `CADRS`, the save routines' CADRs for `CAF` before `TC SAVE`, likewise go per bank.

On today's programs the first rule alone takes 880 of 1251 constant words away, and keeps common
constants from being copied into every bank.

### 3.6 Sharing code between instances

Today each context gets its own copy of every body it reaches, because each copy has its own
workspace, and AGC instructions name addresses directly. Sharing code while keeping separate
workspaces would need an `INDEX` before every workspace access: +31% words and 2 MCT an access.
**No.** Instead, instances share code *by sharing the workspace too*, when 4.4 proves that's safe:
then there is one instance, one copy of the code and one workspace. That's the cheap kind of
sharing, and it saves fixed and erasable together. It is an erasable rule, so it comes with
overlay (4m), not banking.

### 3.7 yaYUL, and the fixed-memory error

The compiler emits each bank as `BANK nn` (`SETLOC` for a bank the runtime shares), its code, its
constant pool, its CADRs and its far-transfer pairs, then `COUNT*`. It counts every word itself
(`Lir::fixed_words` is exact already), so it never relies on yaYUL: past a bank's end yaYUL only
says "Next code may overflow storage", then fails later with an address out of range, far from the
cause. A harness test checks, for every program it assembles, that the compiler's count per bank
equals yaYUL's usage table.

A program that doesn't fit is a new **E0819**: fixed memory is full, with the total, the banks
available, and the largest contributors (the ten largest bodies, with their contexts, and the
constants), as E0818 does for erasable. A program needs fewer than 27 banks before it fails.

## 4. Erasable memory: reuse with proof

### 4.1 Lifetimes, and the restart rule

Every word the compiler allocates is in one of three classes, by what it must survive:

- **Restart-live**: read after a GOJAM. A job's resume, save-pending and count words. A state's
  saved parameters, from the save that enters the state until the next save commits. The staging
  words, from their first write to the end of the save that reads them (`REDOSAVS` reruns it). A
  wake entry while armed (the restart relinks it). Each `var`.
- **Yield-live**: read after another job may have run (across a yield, a sleep), but not after a
  GOJAM. A working copy (reloaded at each state entry), a state's or sub's temporary live across
  a loop head that yields, the caller slots an arm reads in place while the job waits.
- **Transient**: live only within a stretch with no yield, no sleep and no save.

**The restart rule.** A GOJAM resumes a job at its last save, and that state's body runs again
from its entry. So a restart-live word's lifetime is not its last read: it is everything up to
the save that ends it. A state's parameter is live through the whole of its state's body and the
save that leaves it, even after its last read. Plain liveness would let a temporary written after
the last read of a parameter take the parameter's word. Then a GOJAM between that write and the
save resumes the state with its parameter overwritten. The rule:

> A restart-live word interferes with every word written anywhere a GOJAM could come before the
> word is next committed or dead: its own state's body and save, every other root that can run
> meanwhile, and the restart path itself.

The restart sweep already GOJAMs at every instruction; it tests the rule if a program writes over
a parameter's word after the parameter's last read. 5 says how.

### 4.2 Interference

Two words may share an address unless they interfere. They interfere when:

1. **Same context:** both are live at one point, with restart-live words' ranges extended by the
   restart rule. This makes the **union of a job's states**: a state's parameters and temporaries
   can share with another state's, because a save writes the new state's parameters from staging,
   never from the old state's words. Except arms: an arm's in-place captures are the caller's slots,
   live while the wait and the arm run, so the caller's captured slots interfere with the wait's
   and the arm's frames. The jobs proposal's "one union across a job's states" is this, with that
   exception.
2. **Sub workspaces along the call graph**, within a context: a sub interferes with every body on
   a call chain through it, and with nothing else. Recursion is already an error, so the graph is a
   DAG and the workspaces stack: a sub goes above the highest of its callers.
3. **Two job contexts that can run in one program:** anything yield-live or restart-live in one
   interferes with everything in the other. Two transient words don't interfere: jobs never
   pre-empt each other, so two yield-free stretches never overlap, and a GOJAM in one drops it.
4. **The interrupt context against any job:** everything interferes: a task can pre-empt a job at
   any instruction with interrupts on. Within the interrupt context, tasks run one at a time to
   their end, so every task's words are transient (a task reloads what it needs at each run) and
   all of them overlay along the call graph, as one context.
5. **Two job contexts no program lists together** (each in some program, their programs disjoint):
   nothing they own interferes, slots, staging and workspaces included. Only the per-row words the
   runtime walks for every row stay their own: the resume, save-pending and count words.
   `MAIN`, and any job in no program, runs beside every program, so this never applies to it.

Allocation stays as architecture 5.8 says: greedy, largest first, onto the interference graph,
deterministic. Rules 1, 2 and 4 give most of the saving; 3 and 5 decide how much several jobs cost.

### 4.3 What the compiler proves, and what it assumes

It proves, from analyses it already has:
- **yields** (analysis/yields.rs): exactly where each root's code may let another job run;
- **saves and restart points** (points.rs): where each restart-live range starts and ends;
- **roots and contexts** (analysis/roots.rs): which code runs in which job, which in interrupts;
- **the call graph**, acyclic;
- **program membership**: which programs list each job.

It assumes, and says so in the report's trusted list (semantics 12.5):
- **the runtime's contract** (docs/runtime.md, to add): `SELECTP` and the abort path stop a row
  before any row they start can run, starts only write the started row's resume word, and the
  restart walk reads a row's slot only when its resume word is nonzero. Today all three hold, but
  only by the way the code is written; the contract makes them rules, with tests (5);
- **an `@asm` block** reads and writes only the operands it declares;
- **the Luminary code** in runtime/ touches only the runtime's words.

It doesn't try to prove that two jobs in one program are never running together by following
`$core::start` and `$core::stop`: that's dynamic, and the select is the only static guarantee the
program has. A developer who wants two jobs overlaid puts them in different programs.

### 4.4 Per-instance workspaces, and shared ones

A sub is **yield-free** in a context when neither it nor anything it calls has a yielding loop
head. Every word of a yield-free sub's workspace is then transient: caller writes the arguments,
calls, and reads the result into its own slot with no yield between. By rule 3, all job contexts'
copies of a yield-free sub interfere with nothing in each other. So they can be **one instance**,
one copy of the code and one workspace for every job that calls it, provided the copies' code is
identical (the range analysis may have removed a check in one root's copy and not another's: then
they stay separate, or share the copy that keeps the check). The interrupt context keeps its own
copy (rule 4). Subs with yielding loops stay one copy per job.

States are never shared: their parameters are restart-live per job.

### 4.5 The slot

A job's 16-word slot is 47% of today's program erasable. Its core set (12 words: `MPAC` to
`MPAC+7`, `LOC`, `BANKSET` and the `PUSHLOC` pair) is Luminary's, which pre-empted jobs inside
interpretive code. Here a job yields only at state entries and loop heads, where compiled code
holds nothing in A, L, Q or `MPAC` (`CHANG1` already loses A, L and Q). So a compiled job needs
`LOC` and `BANKSET` (2 words) and its wake entry (4): **6 words**, saving 10 a job (1780 words over
today's programs, 30% of all program erasable). `JOBTAB` gives each row's slot size, and
`JOBIN`/`JOBOUT` copy the core set only for a job that needs it. Step 4.5 (interpreter work areas)
decides whether a job running interpretive code needs `MPAC` across a yield; the compiler knows
where its yields are, so it can keep that to the jobs that do.

Slots also overlay across programs (rule 5): a slot is dead once its row has ended.

The interpreter area (44 words, the maths proposal) is a separate region that only jobs reaching
interpretive code get. Nothing in it is live across a save, and if interpretive regions never
contain a yield, nothing in it is live across a yield either. All of it is then transient, so by
rule 3 the jobs of one program can share **one** area (each job sets `FIXLOC` to it on entering
interpretive code), not one area each. The overlay verifier counts the words it addresses
relative to `FIXLOC` as the area's words. A job whose interpretive code can yield (yields.rs
finds a yield inside a region) keeps an area of its own, yield-live, which still overlays across
programs by rule 5.

### 4.6 Switched erasable

E3 to E7 give 1279 more words (E3 after `LST1`), through `EBANK`. Nothing uses them yet. When
unswitched runs out:
- unswitched keeps what more than one context reads (the scheduler's words, `var`s, staging) and
  the interrupt context;
- a job's own words (its states' union, its subs, its working copies) may go in an E-bank, one
  E-bank a job, so its code never switches `EBANK`;
- its state entries carry the E-bank in their `2CADR`'s `BBCON`, its yields keep it in `BANKSET`,
  and the interrupt lead-ins save and restore `BBANK` already;
- every save routine sets its own `EBANK` first (2 words), because `REDOSAVS` runs it after a
  GOJAM with whatever `EBANK` the restart left. The LIR verifier checks it, and the sweep's GOJAMs
  inside saves test it.

Far calls (`DTCF`) don't touch `EBANK`, so a sub with a workspace in an E-bank is called only from
its own job; shared subs (4.4) stay in unswitched. This is step 8a, when a program needs it.

## 5. Proof, not hope

The allocator and the checker are separate code. **The overlay verifier** (verify/, beside the
LIR verifier) takes the final LIR and the layout, recomputes the three classes and liveness itself
(restart rule included), and fails the build, as a compiler bug, if two words that interfere have
one address. Every program test and every example runs through it. Then, for each rule, a broken
overlay must fail a test at run time too:

| Rule | Checked at compile time by | Fails at run time, if wrong, in |
|---|---|---|
| restart rule (4.1): a parameter is live to the save | overlay verifier | a restart program whose state reads a parameter, then writes temporaries, then saves; the sweep GOJAMs between the write and the save |
| 1: a job's states share a union | verifier; MIR verifier's "no argument reads another parameter" | arm_swaps, ex16_6 (gotos whose arguments read parameters), swept |
| 1: arms' captures | verifier | arms_nested_in_place, exits_hand_on, swept |
| 2: subs along the call graph | verifier; call graph acyclic | call_chain and a chain whose callee's workspace would clobber a caller's live temporary |
| 3: transients shared across jobs | verifier; yields.rs | two jobs calling one yield-free sub, interleaved by waits, swept |
| 4: interrupt context | verifier | task_interleave: a task pre-empting a job inside a sub |
| 5: across programs | verifier; runtime contract | select_stops, select_once, abort_once: a select and an abort between overlaid jobs, swept |
| slot size (4.5) | LIR verifier: nothing live in A, L, Q, `MPAC` at a yield | every multi-job program |
| save routines set `EBANK` (4.6) | LIR verifier | the sweep's GOJAMs in saves |

**Mutation tests**, like `the_sweep_fails_a_runtime_that_forgets_pending_saves`: a test-only
compiler option breaks one rule on purpose (a parameter's word given to its state's first
temporary; a job's yield-live copy overlaid with another job's; a task's workspace overlaid with
a job's), and the test asserts the swept program **fails**. One for each rule the verifier
checks, so a sweep that stopped catching it would fail.

**Poisoning.** A broken overlay only shows if the other owner writes something different. In
test builds (`--poison-overlays`, on in every yaAGC test), each owner's entry writes a poison
value (`37777`) over the words of the region it shares that it doesn't read first. A word another
owner still needed then reads as poison, at once and deterministically, rather than by luck.

**The runtime contract** gets its own runtime tests (hand-written `tests/runtime/*.agc`): a
`SELECTP` that starts a row before stopping its overlay partner, and a restart walk that reads an
ended row's slot, must both be caught.

## 6. The memory report

`moonshot report` (and `--json`) grows a memory section:

```
Fixed: 3 of 30 banks, 2711 words
  bank 05: 1018 of 1024: GUIDANCE (14 states, 702), $vec::unit (shared, 88), constants 21, CADRs 14, far pairs 8
  bank 06:  …
  far transfers: 6 calls, 2 gotos (GUIDANCE.descend -> $vec::unit, …)
Erasable: 412 of 626 words, 1031 before overlay (−60%)
  scheduler 96, vars 12, tests 19
  MAIN: …  GUIDANCE: union 31 of 74 (states), subs 18 of 40, slot 6
  shared: transient pool 44 (7 subs), interrupt context 22
  saved by: state unions 43, call graph 22, shared subs 51, programs 140, slots 60
```

A build that doesn't fit (E0818, E0819) lists the largest contributors in its note: the ten
largest bodies (fixed), or the largest regions after overlay, each with its context (erasable).

## 7. Order

| Step | What | Gives |
|---|---|---|
| **4b** (this task) | Banks 00?, 01, 04-37 (3.1); placement (3.3); `DTCF` gotos and calls (3.2); resume tables in switched banks with `RESUMEAT` (3.4); per-bank constants, runtime constants by name, per-bank CADRs (3.5); template routines to bank 02; E0819 and the per-bank report (3.7, 6); the yaYUL count test | no 64-state or 110-point limit |
| **4m** (new, before 4.5) | The three classes and the overlay verifier first (5), then the slot (4.5), state unions and sub stacking (rules 1, 2, 4), shared yield-free subs (4.4), across programs (rule 5) with the runtime contract, poisoning and mutation tests, the erasable report | erasable that scales with jobs |
| **8a** | Switched erasable (4.6), superbanks if ever needed | 1279 more words |

4m comes before 4.5 because the interpreter's work areas are workspaces: they should be laid out
by these rules from the start, not retrofitted.

## 8. Open questions

1. **Move erasable overlay from phase 8a to a step 4m, right after 4b?** Recommend **yes**:
   memory is the hard constraint, the slot alone is 47% of today's erasable, and 4.5 and phase 6
   add workspaces that should be laid out by these rules from the start.
2. **Shrink the job slot from 16 words to 6** (4.5), with a size per job? Recommend **yes**, in
   4m: the largest single saving, and the runtime change is small.
3. **Overlay jobs across programs** (rule 5)? Recommend **yes**, after rules 1 to 4, since it makes
   the select's stop-before-start behaviour a contract the compiler depends on. The alternative,
   never overlaying across jobs, is simpler and costs a program's every job in full.
4. **Share yield-free subs between jobs** (4.4)? Recommend **yes**: it saves code and workspace
   together, and its proof is short (jobs don't pre-empt each other).
5. **Placement hints** (`@bank`, `@near`) for the developer? Recommend **no**: placement is the
   compiler's, the report shows far edges, and nothing measured asks for hints yet.
6. **Poison overlays in every yaAGC test**? Recommend **yes**: a few words and cycles a state
   entry, in test builds only, for overlap bugs that fail at once instead of by chance.
7. **Banks 40-43 and bank 00**? Recommend leaving 40-43 out until a program needs more than 27
   banks; use bank 00 if a hand-written test shows it works.
8. **Make room in fixed-fixed for the interpreter** (3.1) by moving the select, the abort path and
   the restart-only scheduler code into switched banks behind stubs? Recommend **yes, in 4b**:
   the interpreter must be in fixed-fixed, and these routines cost a few cycles more each time
   they run, which is rarely.
