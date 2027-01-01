# Proposal: memory â code over all the banks, and erasable reuse with proof

Status: **version 2, decisions taken (29 Dec, by the toolchain effort's coordinator for Ryan,
under his "minimize memory with proven correctness"); fixed memory (4b) built, and 3.8 says where
it differs from this.** Section 8 records the decisions. It settles how semantics 11 and
architecture 5.8 get built: fixed memory over all the banks (step 4b on the effort board), then
erasable overlay (a new step, 4m), then switched erasable (8a). It builds on the jobs proposal
([jobs-and-scheduler.md](jobs-and-scheduler.md)): roots, contexts, saves and programs. A
multi-agent review checked it against the code at toolchain d5d2c34; its fixes are folded in.

Ryan, 29 Dec: *"limited memory is going to be a really tricky problem â¦ We should be looking into
ways to save or re-use memory, overlap memory between tasks/jobs/subs that won't run at the same
time â¦ Anything to minimize the amount of memory we need to allocate with proven correctness."*

## 1. Where memory goes today

Measured on toolchain d5d2c34 over the 130 programs that compile (tests/programs, its restart/,
examples/), with a probe on the LIR and yaYUL's bank usage table.

**Fixed.** All program code and constants go in bank 05; the job, task, program and resume tables
go in fixed-fixed bank 03, after the runtime.

| Bank | Runtime uses | Left for the program | What fills it |
|---|---|---|---|
| 00 | 0 | (reserved, 3.1) | nothing yet; the interpreter's home |
| 01 | 444 words | 580 | restart path, `REDOSAVS` |
| 02 (fixed-fixed) | 464 | 560 | interrupt lead-ins, constants, alarm and abort path |
| 03 (fixed-fixed) | 795 | 229 | scheduler, timers, `SELECTP`, then the program's tables (13 words for one job) |
| 04 | 13 | 1011 | T4RUPT, DAP idler |
| 05 | template routines 39 | ~985 | **all** the program's code and constants |
| 06-43 | 0 | 30 banks | nothing |

- A state costs about 13 words of code plus a CADR word and a constant or two:
  `many_restart_points.moon` (65 states) takes 963 of bank 05's 1024 words. So **~64 states**.
- A restart point costs 2 words (a `2CADR`) in bank 03: **~110 points** in all jobs together.
- Constants are 6% of program fixed words (1438 of 24953), already deduplicated in one pool.
  About **70%** of the single-word constants are values the runtime's fixed-fixed pool already
  has under a name (`ONE`, `ZERO`, `BIT1`-`BIT15`, masks).
- Per-root copies of a body (`LirBody` per context) duplicate 374 words in all (1.5%): small
  here, because tests rarely call one sub from several jobs. It grows as jobs Ã shared subs.
- 31% of instructions (5758 of 18485) name a workspace word, 14% a constant; 253 calls, 497
  state jumps.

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
workspaces from 2304 to 1681 words (â27%) on these programs. That figure is an upper bound: it
ignores the save-input and capture rules of 4.2.

## 2. What the compiler owns, and where the AGC bends it

Placement, cross-bank transfers, `EBANK=` and overlay are layout, which the compiler alone can do:
it alone knows the sizes, the call graph, the yields and the saves. The developer writes none of
it. The runtime keeps its own banks and words and states its contract in docs/runtime.md; the
compiler places everything else.

Where the AGC bends the rule that the compiler provides facilities, not policies:
- **Overlap across programs relies on the runtime.** The compiler may overlay two jobs no program
  lists together only because the runtime refuses to run a job outside the selected program and
  stops a row before any row it starts can run (4.3). The jobs proposal already makes the program
  table the compiler's business (jobs-and-scheduler.md 597, 608-609); this makes the runtime's
  behaviour part of the compiler's proof, so the contract has to say so and tests hold it there.
- **The slot is the runtime's, but its size is the compiler's.** What a job must keep across a
  switch depends on what its code holds there (4.5), so `JOBTAB` says each job's slot size.
- **Basic code has no base register.** Basic code can't be shared between instances that differ
  only in their workspace without an `INDEX` before every workspace access (3.6). So sharing basic
  code means sharing the workspace too. (Interpretive code has one, `FIXLOC`: the maths proposal's
  question 6.)
- **Fixed-fixed is scarce, and both the runtime and the interpreter need it** (3.1).

## 3. Fixed memory

### 3.1 The banks

The runtime keeps 01 to 04, and bank 00 is reserved for the interpreter. The program gets:
- banks 05 to 37: 27 banks, 27,648 words, less the last word of bank 37 (37,3777 would make a
  `CADR` of â0);
- the rest of bank 04 (1011 words) and of bank 01 (580, less 157 for the interpreter);
- not banks 40 to 43 for now: they need the superbank bit (channel 7), which `DTCF` (3.2) can't
  set, and the T4, T5 and stub interrupt lead-ins don't save it.

The interpreter sets `FBANK` to constants for banks 00 and 01 (INTERPRETER.agc 280-281, 289,
1379-1392): Luminary has 989 words of it in bank 00 and 157 in bank 01. Reserving them keeps the
port as it is. It also keeps 00,2000 out of placement (a save there would have `CADR` +0, which
reads as "nothing pending").

The runtime's free words in banks 01 and 04 become constants in `agc::runtime`, kept equal to the
assembled runtime by a harness test, as `PROGRAM_ERASABLE` is.

**Fixed-fixed is short once the interpreter comes.** Banks 02 and 03 hold 2048 words. The runtime
takes 1259 (464 in 02, 795 in 03), leaving 789. The interpreter needs 937 of fixed-fixed (measured
from Luminary's bank 03), because it dispatches from there and switches `FBANK` itself. On top of
that, 4b adds `AGREE` and `LIMIT` (most of the template's 39 words), `RESUMEAT` (~12) and about 10
table words a job. A five-job program is 244-276 words short.

Moving `SELECTP` (54 words) and the abort path (50) behind stubs frees about 104; ALARM (101),
LATCH and T5 are further candidates. Every bank-03 routine the restart path calls is also used by
dispatch, timers or saves, so moving "restart-only" code frees nothing. The rest can only come
from moving hot-path code (the dispatch and T3 interrupt bodies) to bank 01 behind stubs, as
Luminary did (280 words of EXEC and 189 of WAITLIST in its bank 01). A stub must keep A and L
(`SELECTP` takes its row set in A). Decided (8.2): in 6a, hot-path code moves to bank 01. 4b doesn't need
the room: it adds a harness test that reports fixed-fixed's free words, which phase 6 turns into
a check for the interpreter's 937.

### 3.2 Cross-bank transfers

A switched bank is reached by setting `FBANK`. The cheapest way is **`DTCF`** (`DXCH FBANK`):
with a target's FBANK and address in A and L, one instruction switches the bank and jumps, and
leaves the old FBANK and the return address in A and L. Nothing in the runtime is involved, it
nests, and `EBANK` is untouched.

| | Near (same bank) | Far (`DTCF`) | Luminary's `BANKCALL` |
|---|---|---|---|
| goto, at the site | `TCF` 1 word, 1 MCT | `EXTEND`/`DCA K`/`DXCH FBANK`: 3 words, 7 MCT | `TC POSTJUMP`/`CADR`: 2 words, ~16 MCT |
| call, at the site | `TC` 1 word, 1 MCT | 3 words, 7 MCT | `TC BANKCALL`/`CADR`: 2 words, ~24 MCT with the return |
| callee prologue | `EXTEND`/`QXCH W`: 2 words, 3 MCT | `DXCH W`: 1 word, 3 MCT | as near, plus saving `BUF2` |
| callee epilogue | `EXTEND`/`QXCH W`/`RETURN`: 3 words, 4 MCT | `EXTEND`/`DCA W`/`DXCH FBANK`: 3 words, 7 MCT | `TC SWRETURN` |
| per target, in the caller's bank | â | `K`: the target's FBANK and address, 2 words | â |
| return address in the workspace | 1 word | 2 words | 1 word |

`BANKCALL` keeps one return in `BUF2`, so a far call inside a far call must save it: it costs
more words, more cycles and a shared word. **Use `DTCF`.** A basic-code sub any of whose callers
is in another bank is *far*: all its callers use the far form (a same-bank caller just loads its
own bank), so each sub has one entry. A far call costs 2 more words at the site and 9 more MCT a
round trip; a far goto 2 words and 6 MCT after a save that costs hundreds. Interpretive code
switches `FBANK` itself; how its calls cross banks is phase 6's.

Calls into the runtime stay `TC`: everything compiled code calls is in fixed-fixed. `AGREE` and
`LIMIT` move from bank 05 to bank 02. `EXIT` (2 words) is copied into every bank that uses it.
`PROGINIT` is reached through `BANKCALL` from the restart path, so it goes in a switched bank like
any body; it grows with the program's vars.

### 3.3 Placement

Each instance's code is one unit, which must fit in a bank (a body over a bank is E0819 naming
it). Units are placed **by context, then along the call graph**: a job's states first, in MIR
order (gotos stay near), then the subs only it calls, depth first; then subs several contexts
share; then the interrupt context's. First fit, a bank at a time, counting each bank's own
constants and CADRs (3.5) and the `K` pairs of its far transfers as units join it. A body that
doesn't fit the open bank starts the next one. It is deterministic, simple, and the report shows
every cross-bank edge (6), so a bad placement is visible. A smarter one (cutting the fewest call
edges) can come later without changing anything else; nothing in the language depends on which
bank code is in.

### 3.4 Resume tables

Each job's resume table moves out of fixed-fixed into a switched bank: the bank of the job's first
state, after its code. `JOBTAB` gains a word, the table's FBANK; its address word stays. Rows of 5
or 6 words change `SLOTOF`'s Ã4 stride and the â1/â2/â4 row offsets the scheduler uses. The
scheduler reads a point's `2CADR` through a new fixed-fixed routine, `RESUMEAT` (A = row, L =
point; returns the `2CADR` in A, L, with FBANK as it was), about 12 words. `CHANJOB` (bank 03) and
the restart walk (bank 01, which can't switch itself out) both call it.

That takes the ~110-point limit away. One FBANK word a job puts a job's whole table in one bank,
so a job has at most 511 points; E0817's limit becomes that, and a table that doesn't fit beside
its job's code moves to a bank of its own. The tables left in bank 03 are the fixed-size ones
(`JOBTAB`, policies, membership masks, `PROGNUM`/`PROGBIT`/`PROGABT`, `TASKTAB`, `TASKPER`), about
10 words a job, and a new capacity check (E0819) covers them: the compiler checks none today.

The entries stay `2CADR`s: dispatch's `SUPDXCHZ` takes a `2CADR` whose `BBCON` carries `EBANK`
(4.6) and the superbank bit, and numbered points keep the restart's range check (`RSTBAD`).

### 3.5 Constants and CADRs

`CAF`, `AD`, `MASK` and the rest address only the current bank and fixed-fixed. So:
- a constant the runtime's fixed-fixed pool has is named there (`ONE`, `BIT14`, â¦): no copy;
- every other constant goes in a pool per bank, deduplicated within the bank;
- `CADRS`, the save routines' CADRs for `CAF` before `TC SAVE`, likewise go per bank.

The first rule alone takes about 70% of today's constant words away, and keeps common constants
from being copied into every bank.

### 3.6 Sharing code between instances

Today each context gets its own copy of every body it reaches, because each copy has its own
workspace, and basic instructions name addresses directly. Sharing code while keeping separate
workspaces would need an `INDEX` before 31% of instructions, a word and 2 MCT each. **No.**
Instead, instances share code *by sharing the workspace too*, when 4.4 proves that's safe: then
there is one instance, one copy of the code and one workspace. That saves fixed and erasable
together. It is an erasable rule, so it comes with overlay (4m), not banking.

### 3.7 yaYUL, and the fixed-memory error

The compiler emits each bank as `BANK nn` and `COUNT*` (`SETLOC` for a bank the runtime shares),
then its code, its constant pool, its CADRs and its far-transfer pairs. It counts every word
itself (`Lir::fixed_words` is exact already), so it never relies on yaYUL: past a bank's end
yaYUL warns "Next code may overflow storage", reports "Fatal errors: 0" and writes the binary
anyway. A harness test checks, for every program it assembles, that the compiler's count per bank
equals yaYUL's usage table.

A program that doesn't fit is a new **E0819**: fixed memory is full, with the total, the banks
available, and the largest contributors (the ten largest bodies, with their contexts, and the
constants), as E0818 does for erasable. It covers the switched banks and the program's tables in
fixed-fixed.

**Testing banking.** Every program today fits in bank 05, so far transfers, per-bank pools and
`RESUMEAT` would run in no test. A test-only option shrinks the bank capacity the placer uses (to,
say, 128 words), and the program and restart tests run with it too, so today's programs go far
and their resumes land in other banks.

### 3.8 As built (4b)

Step 4b built 3.1 to 3.4 and 3.7 in one step (4b-1 and 4b-2 together), with these differences:
- **A bank holds 1023 words, not 1024.** yaYUL writes a checksum word (its "bugger word") after a
  bank's last, and its usage table doesn't count it. `agc::runtime::RUNTIME_FIXED` is the
  runtime's words in banks 00 to 04 (0, 438, 464, 807, 13), and every program test checks the
  placement's count of every bank, 02 and 03 included, against the usage table: that is the
  yaYUL count test and the fixed-fixed free-words test in one.
- **`EXIT` is in bank 02, not copied into each bank.** yaYUL refuses a `CADR` of a fixed-fixed
  address ("Fatal error"), so the idle loop can't `POSTJUMP` to it; it ends with `TCF EXIT`, and
  compiled code and stdlib `@asm` reach it with `TC EXIT` from any bank. `AGREE`, `LIMIT` and
  `EXIT` are the template's 38 words of bank 02. Resume tables can't go in fixed-fixed either, for
  the same reason.
- **`JOBTAB` keeps 4-word rows.** Its last word was the table's `GENADR`; it is now its `CADR`,
  bank and address in one word, since a table is all in one bank. `RESUMEAT` (A = point â 1,
  `SCHIDX` = 4 Ã row, 19 words in bank 03) switches to the table's bank, reads the `2CADR` and
  switches back. `SLOTOF`'s stride and the row offsets don't change.
- **A resume table is a unit of its own**, placed after its job's states and before its subs, not
  necessarily in the first state's bank.
- **Placement is next-fit** (the open bank or the next), not first-fit: simpler, and the order
  already keeps a context together. Banks are 05 to 37, then 04 and 01 (less 157 words of bank 01
  for the interpreter). Units are sized with their jumps near, except those a far set names: a
  placement that makes a jump far the set lacks adds it and places again, until none does. (As
  first built, every jump out was sized far, which refused programs that fit: 400 calls to a sub
  in the same bank took 1208 words, not 431.)
- **Spread mode instead of a small bank.** `--spread-banks` (`Options::spread_banks`) puts each
  unit in the next bank in turn, so nearly every goto and call is far and every resume table is in
  a bank of its own; the program tests run every program that way too, with the usage check, and
  the restart programs' `restart-at:` runs and GOJAM sweep. A
  small capacity would have tested less: a unit bigger than it couldn't be placed at all.
- **E0817 is 511 points a job**; E0819 names a part bigger than a bank, or the first part left over
  with the ten largest, or the fresh start's var values over a bank (at the first var past it),
  or tables over bank 03's room (192 words, 7 a job, 6 a task, 3 a program; at the first job,
  program or task past it).
- **The report's Fixed line** gives the words of each bank and the tables', and a line a bank what
  each job's code and each pool take of it (section 6, 8a).
- **Constants and CADRs** are per bank, deduplicated within it. A one-word constant the runtime's
  fixed-fixed pools hold (`BIT1`..`BIT15`, `ZERO`, `NEGONE`, `POSMAX`, ...) is named there (8a): the
  compiler reads the labels from the pools' sources, and a harness test checks each against the
  runtime's listing. Two-word constants still go in the bank's pool.

Measured with it: `tests/programs/restart/many_states.moon`, 72 states with an arm each and 153
points, takes 5582 words in six banks. A state with exits returns by comparing its return word
with each call site's, about 22 words a site, so a state called from about 45 places no longer
fits in a bank; the stdlib waits will reach that first. That dispatch should become a table.

It did (4x): an exit with more than one site indexes a table of the sites' save routines, one
`CADR` a site, and the runtime's `RESUMEGO` goes on at the point the save committed. A site costs
about 5 words, so `wait` with 71 callers takes 297 words where it took 1486 (and didn't fit),
and with 200 it still fits a bank. many_states.moon takes 4297 words in five banks.

## 4. Erasable memory: reuse with proof

### 4.1 Lifetimes, and the restart rule

Every word the compiler allocates is in one of five classes, by what it must survive:

- **Permanent**: never overlaid. A job's resume, save-pending and count words, and its wake entry
  (4 words: its due time, armed word and link, which the runtime writes in ended rows and through
  its neighbours' links, 4.3). Task timer entries. `JSAVE`. Each `var`. The test
  words.
- **Restart-live**: read after a GOJAM. A state's saved parameters, from the save that enters the
  state until the next save commits. The staging words, from their first write to the end of the
  save that reads them. An arm's in-place captures, from their write, since the `goto â¦ then`
  counts as a read of every capture of its site, until the save that leaves the last arm reading
  them (the last arm of a hand-on chain): a GOJAM inside an arm reruns it from its entry, and it
  reads them again.
- **Save input**: a word a save routine reads, such as a goto argument's source in the old state
  (lower.rs copies each argument straight from it). `REDOSAVS` reruns the save from the top after
  a GOJAM, so the word is live from its last write through the end of the save.
- **Yield-live**: read after another job may have run (across a yield, a sleep, an interpretive
  op), but not after a GOJAM. A working copy (reloaded at each state entry), a temporary live
  across a loop head that yields.
- **Transient**: live only within a stretch with no yield, no sleep, no interpretive op and no
  save.

**The restart rule.** A GOJAM resumes a job at its last save, and that state's body runs again
from its entry. So a restart-live word's lifetime is not its last read: it is everything up to
the save that ends it. A state's parameter is live through the whole of its state's body and the
save that leaves it, even after its last read. Plain liveness would let a temporary written after
the last read of a parameter take the parameter's word. Then a GOJAM between that write and the
save resumes the state with its parameter overwritten. The rule:

> A restart-live word interferes with every word written anywhere a GOJAM could come before the
> word is next committed or dead: its own state's body and save, every other root that can run
> meanwhile, and the restart path itself. A save input interferes with every word its save
> writes.

The restart sweep GOJAMs at every address the program reaches (once each by default, at every
visit under `MOONSHOT_SWEEP=full`); it tests the rule where a program writes over a parameter's
word after the parameter's last read. Section 5 says how.

### 4.2 Interference

Two words may share an address unless they interfere. They interfere when:

1. **Same context:** both are live at one point, with ranges extended by the restart rule. This
   makes the **union of a job's states**: one state's parameters and temporaries can share with
   another's, except where a save reads one and writes the other (save inputs against the
   target's parameters, so `goto t(a: 7, b: y)` never gives `t.a` the word of the old state's
   `y`), and except captures: an arm's captures interfere with every body of the job that can run
   while they are live (4.1): the wait or target state, the states it reaches through its own
   nested `then`s, the arm itself, and every sub any of them calls. The jobs proposal's "one union across a job's states" is this, with those exceptions.
2. **Sub workspaces along the call graph**, within a context: a sub interferes with every body on
   a call chain through it, and with every capture live while it runs (rule 1). Recursion is
   already an error, so the graph is a DAG and the workspaces stack: a sub goes above the highest
   of its callers.
3. **Two job contexts that can run in one program:** anything yield-live, save input or
   restart-live in one interferes with everything in the other. Two transient words don't
   interfere: jobs switch only at yields (including every interpretive op), so two transient
   stretches never overlap, and a GOJAM in one drops it.
4. **The interrupt context against any job:** everything interferes: a task can pre-empt a job at
   any instruction with interrupts on. Within the interrupt context, tasks run one at a time to
   their end, so a task's workspace words are transient (a task reloads what it needs at each
   run) and overlay along the call graph, as one context, except its working copies: the task's
   end save reads them, so they are save inputs. Task timer entries are permanent.
5. **Two job contexts no program lists together** (each in some program, their programs
   disjoint): their slots' core words, staging and workspaces don't interfere. Their permanent
   words stay their own, the wake entry included. `MAIN`, and any job in no program, runs beside
   every program, so this never applies to it.

Allocation stays as architecture 5.8 says: greedy, largest first, onto the interference graph,
deterministic. Rules 1, 2 and 4 give most of the saving; 3 and 5 decide how much several jobs cost.

*As built (4m-2):* rules 1, 2 and 4, at body granularity (architecture 5.8): two parts of one body
always interfere, so a body's own parameters and temporaries never share with each other, and two
bodies' parts interfere when a chain joins them or one names the other's part, which is how a save
keeps its inputs from the target's parameters. A capture, a slot in any body's `in_place` list
(arm captures, the handed-on `$site`), interferes with everything in its context rather than only
with what can run while it's live.

*As built (4m-3):* rules 3 and 5, still at body granularity, and in one greedy pass over every
context rather than a region each. Rule 3's transient words are the parts of yield-free subs
(4.4): a sub in a job whose body and everything it calls have no `CHANG1`, `SLEEPJOB`, save,
restart point or capture. Two such parts of jobs that run together don't interfere; a state's
parts, and a yielding sub's, interfere with everything in the other job, though liveness would let
some of their temporaries share. Rule 5 overlays only workspaces: the slot's core words and the
staging words keep words of their own (see below). A job whose workspace words another context's
code names, as a task's `$core::*` naming a job's word does, is treated as running with every job.
The verifier models a job switch: two jobs' shared words are refused if either is live across a
yield (after a `CHANG1` or `SLEEPJOB`) or where a restart resumes, and, for jobs no program lists
together, if either is live at its job's start, the only place a row a select stopped begins
again. It still computes no classes, only liveness.

Rule 5 rests on the runtime's contract as well as on membership: a job that selects a program not
listing it has its word zeroed by `SELECTP` but goes on running, to its next `TC OWNWORD`, which
ends it. It doesn't yield before then; `CHANJOB` never picks a row whose word is 0, and an
interrupt's exit sends it to `OWNEND` instead of back. So no job of the new program runs while it
still holds words they share.

Only workspaces, the parts in `FRAMES`, are overlaid, and only they are verified. Everything else
the compiler allocates has words of its own that nothing shares: module-level `var`s and their
working copies (a task's copies are save inputs), the staging words (`Request`, `ArmDue`), `JWORD`
and the rest of a job's row, the test words, and the scheduler's and runtime's words. There is no
interpretive or `FIXLOC` area yet. Moving any of these into `FRAMES` means the verifier covering it
first. An arm's parameters read in place are the caller's `FRAMES` words, through the caller's
`SlotRef`: they are captures, so the allocator pins them and the verifier sees their reads.

The overlay is laid out after placement, since a far call's return address takes two words, so
poisoning's extra code can lay a program out another way. The verifier checks every build, so the
shipped layout is always proved; where poisoning moved the overlay (ex16_4, ex16_5 and
fixed_compare today), the programs test also runs, and for a restart program sweeps, the
unpoisoned build, so the layout that ships is run too.

One fix the verifier forced: a tagged `None` now writes its payload's words as zero, since a
whole-`Option` copy reads them.

### 4.3 What the allocator uses, what the verifier checks, what is assumed

The **allocator** uses the analyses the compiler already has: yields (analysis/yields.rs), saves
and restart points (points.rs), roots and contexts (analysis/roots.rs), the call graph, and
program membership. The **overlay verifier** (5) uses none of them: it recomputes liveness, the
classes and the yield points from the final LIR and the layout alone, so a bug in an analysis
can't hide in both.

yields.rs must count as job switches what isn't a yield today:
- every interpretive op (the interpreter's `DANZIG` tests `NEWJOB` between ops), from the
  interpreter step on;
- an `@asm` block that names a job-switching runtime symbol (`CHANG1`, `SLEEPJOB`, `JOBSTOP`, â¦),
  as aborts.rs already does for `SLEEPJOB`.

The compiler **assumes**, and says so in the report's trusted list (semantics 12.5):
- **the runtime's contract** (docs/runtime.md, to add), each item with a runtime test (5):
  - `JOBSTART` and `TASKARM` refuse a job or task outside the selected program;
  - a row whose resume word is 0 is never dispatched;
  - `SELECTP` and the abort path stop a row before any row they start can run, and starts write
    only the started row's resume word and `NEWJOB`;
  - when a GOJAM drops a pending save (`ABTFIN`, the abort path after a restart limit), every row
    outside the selected program has been stopped before any job runs. Today it isn't: `SELECTP`
    starts the new program's rows before it stops the old one's, a GOJAM mid-walk with `MAIN` at
    its restart limit drops the save, and if `SELPROG` is now an abort program `ABTFIN` calls no
    `SELECTP`, so an old row and a new one both run on overlaid words. 4m-3 makes `ABTFIN`
    re-apply `SELPROG` (call `SELECTP`) whenever it drops a save, with a runtime test of exactly
    that GOJAM. *As built (4m-3):* `ABTFIN` re-applies it only when a select was under way,
    which `SELRET` (`SELECTP`'s return) says: set before `SELPROG` is written, cleared when the
    walk ends. Re-applying with no select under way would start the selected program's ended
    rows, the aborting root among them if it's listed; for the same reason it finishes the select
    before it ends the root. tests/runtime/jobs-selabort.agc is that GOJAM, its root listed in
    both programs, with a sweep from the escalation on;
  - the runtime writes a slot only here: `JOBIN`/`JOBOUT` the running job's core set; `ENDROW`
    (from `SELECTP`, `JOBSTOP` and the abort path) an ended row's `JWORD`, `JCOUNT`, `SLARMED`,
    and its wake entry's link through `TMRUNLK`; `JOBSLEEP`/`SLEEPJOB` the sleeping row's wake
    entry; `TMRLINK` and `TMRUNLK` the links of the wake entries either side; `JOBWAKE` and timer
    expiry the woken row's `SLARMED` and link; `RSTEMPTY`, on every restart, `SLARMED` and
    `SLLINK` in every row; the restart walk the resumed jobs' `LOC` and `BANKSET`, and
    (`FRSJLOOP`) a fresh start's whole slot, by its row's size (4.5).
- **an `@asm` block** reads and writes only the operands it declares;
- **the Luminary code** in runtime/ touches only the runtime's words.

*As built (4m-2):* the verifier fails closed on code it can't follow (a transfer to a label not in
the body, a skip that doesn't land on an instruction, a commit no point of its job's resumes at, a
double-word op on a workspace's last word). It assumes three things about values it doesn't
track, each stated beside its code: a request word and `NEWJOB` are never negative, so `CCS` on
one skips at most one word (a request mask is asserted below the sign; `NEWJOB` is the runtime's
contract); a `TS` right after a load can't overflow; and a `TS` whose overflow skip wouldn't land
on code is one whose guard range analysis removed, so it trusts that analysis there, which
`--verify-analyses` tests.

*As built (4m-3):* the verifier fails closed on more: an operand naming no word of a workspace
(past its part, or a part the frame hasn't), a `TC SAVE` not right after the `CAF` of a routine's
CADR, a `DXCH FBANK` not right after its far pair or its return address (a label between counts),
a `TC OWNWORD` not followed by a job's row or whose job's start has no code, a job whose start
has no code, and a program listing a row that's no job's. The `TS` guess is gone: lowering marks
a `TS` that can't overflow with `Item::Fits` (no words), where range analysis removed the guard or
the code before it leaves at most 15 bits. Without the mark, the verifier gives the `TS` its skip
edge whenever an `AD`, `SU` or `ADS`, a call's return, a label or the body's start can come
before it with nothing in between that leaves 15 bits (a load, `MP`, `DV`, `DAS`, `CCS`, `XCH`,
`TS`), and refuses the skip if it lands on anything but an instruction. The marks are trusted.
Only the mark on a one-word sum range analysis proved (`add_fitting`) rests on an analysis, and
`--verify-analyses` tests it: that build keeps the guard, so its `TS` has no mark and the sum is
checked at run time. The other marks rest on what lowering knows of the values, stated beside
each in lower.rs, and no build checks them: a select's word is a program's row plus one, a request
word with one more bit set stays below the sign, a `CCS` leaves 15 bits, and the two products of a
shift of a double word by 1 to 13 bits have no bit in common. An `@asm` `TS` is never marked: one
that can overflow and whose skip wouldn't land on an instruction is the user's error, E0305, not
the verifier's.

Those slot writes are why the wake entry is permanent, not overlaid across programs: `ENDROW` on
an ended row whose wake entry overlays a running row's would unlink the running row's wake, and it
would sleep forever. Guarding `ENDROW` and `RSTEMPTY` on `JWORD` = 0 instead is unsound: `ENDROW`
zeroes `JWORD` before `SLARMED` (sched.agc 320, 328), so a GOJAM between the two leaves the row's
wake armed with nothing to clear it.

The compiler doesn't follow `$core::start` and `$core::stop` to prove two jobs of one program
never run together: those are dynamic, while membership is static and the runtime enforces it. A
developer who wants two jobs overlaid puts them in different programs.

### 4.4 Per-instance workspaces, and shared ones

A sub is **yield-free** in a context when neither it nor anything it calls has a yielding loop
head, interpretive code, or a job-switching `@asm`. Every word of a yield-free sub's workspace is
then transient: the caller writes the arguments, calls, and reads the result into its own slot
with no switch between. By rule 3, all job contexts' copies of a yield-free sub interfere with
nothing in each other. So they can be **one instance**, one copy of the code and one workspace
for every job that calls it, provided the copies' code is identical (the range analysis may have
removed a check in one root's copy and not another's: then they stay separate, or share the copy
that keeps the check). The interrupt context keeps its own copy (rule 4). Other subs stay one
copy per job (decision 8.7).

States are never shared: their parameters are restart-live per job.

*As built (4m-3):* the copies' words are shared (rule 3), the copies aren't: each job still has its
own copy of a yield-free sub's code, so merging them would save only fixed memory, and it waits
until fixed memory is short.

### 4.5 The slot

A job's 16-word slot is 47% of today's program erasable. Its core set (12 words: `MPAC` to
`MPAC+7`, `LOC`, `BANKSET` and the `PUSHLOC` pair) is Luminary's, which switched jobs inside
interpretive code. Basic code switches only at state entries and loop heads, where it holds
nothing in A, L, Q or `MPAC` (`CHANG1` already loses A, L and Q). So a job that never reaches
interpretive code needs `LOC` and `BANKSET` (2 words) and its wake entry (4): **6 words**, saving
10 a job (1780 words over today's programs, 30% of all program erasable). A job that reaches
interpretive code keeps the full 16: the interpreter can switch jobs between any two ops, with a
value in `MPAC` and `MODE`. `JOBTAB` gives each row's slot size, and `JOBIN`/`JOBOUT` copy the
core set only for the jobs that have it (about 13 places in runtime/sched change).

The core words overlay across programs (rule 5); the wake entry is permanent (4.3).

*As built (4m-3):* a slot is `LOC`, `BANKSET`, then the wake entry (`SLDUE` at 2, `SLARMED` 4,
`SLLINK` 5), and in a 16-word slot `MPAC` to `MPAC+7` and the `PUSHLOC` pair after it. A
`JOBTAB` row is 5 words, its last the slot's size, so `SLOTOF`'s stride is 5. `JOBIN` and `JOBOUT`
always copy `LOC` and `BANKSET` and the rest only for a 16-word slot; the restart walk zeroes a
fresh start's slot by its row's size. The compiler gives every job 6 words, since it emits no
interpretive code; the 16-word path stays for step 6a, and tests/runtime/jobs-core.agc keeps it
honest: a 16-word job keeps `MPAC` and `PUSHLOC` across a switch to a 6-word one. Fixed-fixed
grew 16 words for it, and each job's table row a word. The overlay verifier checks that code reads
A, L or Q only where every path since the last yield, dispatch or restart has written it (8a);
`MPAC` joins them there once code names it: no moon code or runtime routine a job calls does yet.

The interpreter area (43 words; with the 16-word slot it needs where a basic-code job has 6, 53 a job: the maths proposal) is a separate region that only jobs reaching
interpretive code get. Nothing in it is live across a save, but all of it is yield-live: another
job can run between any two interpretive ops, and enter interpretive code of its own. So each job
that reaches interpretive code has an area of its own, overlaid only across programs (rule 5). The
overlay verifier counts the words a job addresses relative to `FIXLOC` as its area's words. That
needs the job switch to set `FIXLOC` and `OVFIND` per job, as Luminary's does (EXECUTIVE.agc
258-260); today `JOBIN`/`JOBOUT` don't. Step 6a adds it with the area (vectors-and-maths.md).

### 4.6 Switched erasable

E3 to E7 give 1279 more words (E3 after `LST1`), through `EBANK`. Nothing uses them yet. When
unswitched runs out:
- unswitched keeps what more than one context reads (the scheduler's words, `var`s, staging) and
  the interrupt context;
- a job's own words (its states' union, its subs, its working copies) may go in an E-bank, one
  E-bank a job, so its code never switches `EBANK`;
- its state entries carry the E-bank in their `2CADR`'s `BBCON`, its switches keep it in
  `BANKSET`, and the interrupt lead-ins save and restore `BBANK` already;
- every save routine sets its own `EBANK` first (2 words), because `REDOSAVS` runs it in E3 after
  a GOJAM (`RSTHW` sets E3). The LIR verifier checks it, and the sweep catches a missing one for a
  job outside E3.

Far calls (`DTCF`) don't touch `EBANK`, so a sub with a workspace in an E-bank is called only from
its own job; shared subs (4.4) stay in unswitched. This is step 8a, when a program needs it.

**As built (8a).** As above, but simpler in two places:
- `REDOSAVS` sets `EBANK` from `SAVEB` before it redoes a save, instead of each save routine
  setting its own: `SAVE` stores the caller's `EBANK` there before it makes the save pending, so a
  redo runs in the bank the save first ran in. Save routines are unchanged, so placement doesn't
  depend on where erasable goes. `the_sweep_fails_a_runtime_that_redoes_saves_in_the_wrong_ebank`
  sweeps a job in E4 on a runtime without it.
- A job's working copies stay unswitched with the `var`s; only its states' and subs' workspaces
  move, into its bank's pool, `FRAMESn`. A job whose words another context names, or that names
  another context's, stays unswitched (`overlay::switchable`).

`Frames::laid_out` moves jobs while the unswitched words don't fit: the one with the most
unswitched workspace words first, into the first bank it fits in whole. The overlay runs once
per try, with parts in different banks never interfering. The overlay verifier checks that every
workspace is in its context's bank and that no other context's code names a switched word.
`--spread-ebanks` moves every job that can go, a bank each in turn, and every program test's
spread run and every restart program's spread sweep use it. The report gives a line for the
switched banks' words and the bank each job's workspaces are in; examples/erasable_banks.moon is
a program that needs it.

## 5. Proof, not hope

The allocator and the checker are separate code. **The overlay verifier** (verify/, beside the
LIR verifier) takes the final LIR and the layout, recomputes the classes, the yields and liveness
itself (4.3, restart rule included), and fails the build, as a compiler bug, if two words that
interfere have one address. Every program test and every example runs through it, and it has
unit tests of its own, one negative case per rule, like verify/tests.rs. Then, for each rule, a
broken overlay must fail a test at run time too. Every test named "swept" is in
tests/programs/restart/; those not there today move or get a swept twin.

| Rule | Checked at compile time by | Fails at run time, if wrong, in |
|---|---|---|
| restart rule (4.1) | overlay verifier | a restart program whose state reads a parameter, then writes temporaries, then saves; `restart-at:` between the write and the save |
| save inputs (rule 1) | verifier | `goto t(a: 7, b: y)` with `y` a temporary; `restart-at:` after the save's second copy |
| a job's states share a union (rule 1) | verifier | arm_swaps, ex16_6, goto_swaps, swept |
| captures (rule 1, 2) | verifier | exits_hand_on with a target that calls a sub with temporaries, swept |
| subs along the call graph (rule 2) | verifier; call graph acyclic | call_chain, and a chain whose callee could take a caller's live temporary, swept |
| transients across jobs (rule 3) | verifier | two jobs calling one yield-free sub, each holding a yield-live temporary across a loop-head yield (overlay_transients), swept |
| interrupt context (rule 4) | verifier | a task pre-empting a job inside a sub with temporaries, swept; a task writing a var, its working copy a save input, swept; task_check_abort moved to restart/, an abort from the interrupt context, swept |
| across programs (rule 5) | verifier; runtime contract | select_once, abort_once, and select_stops moved to restart/: a select and an abort between overlaid jobs, one asleep; overlay_programs, swept |
| slot size (4.5) | overlay verifier: no read of A, L or Q that a yield, dispatch or restart may have lost (`MPAC` once code names it) | every program; err_asm_register_at_entry, err_asm_register_across_yield; for `MPAC`, a multi-job program whose jobs use `MPAC`-based intrinsics either side of a yield |
| a redone save runs in its job's `EBANK` (4.6) | runtime (`REDOSAVS` from `SAVEB`); overlay verifier: switched words only in their job's code | every restart program's spread sweep, jobs in E3-E7; a runtime without it fails a job in E4, swept |

**Mutation tests**, like `the_sweep_fails_a_runtime_that_forgets_pending_saves`: a test-only
compiler option breaks one rule on purpose (a parameter's word given to its state's first
temporary; a save input given to the target's parameter; a capture given to a sub's temporary; a
job's yield-live copy overlaid with another job's; a task's workspace overlaid with a job's). Each
test asserts three things: the unbroken program passes, the verifier rejects the broken layout,
and with the verifier off the broken program **fails** at run time. At least one of them fails
only under the sweep, so a sweep that stopped catching it would show.

**Poisoning.** A broken overlay only shows if the other owner writes something different.
Verification mode (`--verify-analyses`, architecture 12, which every test runs already) also
poisons overlays: each owner's entry writes a poison value over the words of the region it shares
that it doesn't read first, so a word another owner still needed reads as poison at once. The
value is outside every ranged type where one exists (not `37777`, which is `int`'s maximum).
Words the runtime writes aren't poisoned; that is why the runtime's slot writes are a contract
with tests of their own.

*As built (4m-1):* poisoning is an option of its own, `--poison` (`Options::poison`), not part of
`--verify-analyses`, so that the swept code has no traps in it; the programs test turns it on for
every run and sweep. It poisons every word of a workspace not live at the body's entry, shared or
not, which costs two instructions a word: the differential test sizes its programs poisoned.

*As built (10c17):* the allocator doesn't count the poison's writes as uses (`LirBody::poisoned`),
so a poisoned build shares the words a flight build shares; before, a sub's locals could no longer
share with each other, and servicer.moon needed 576 words poisoned against 544. A sub's poison
covers every word but its parameters, live at its entry or not: a local read before it is written
reads poison, not what the call before it left in the words it shares
(`lower::Mutation::ReadBeforeWrite`, tests/programs/overlay_sibling_frames.moon).

*As built (4m-2, 4m-3):* `Options::mutation` (`layout::overlay::Mutation`) has nine mutations:
`ParamToTemporary`, `SaveInputToTarget`, `CaptureToSub`, `TaskOverJob`, `JobOverJob` (two jobs in
programs share words as if no program listed both, rule 5), `YieldLiveOverJob` (every job part
counts as a yield-free sub's, rule 3), `SharedOverJob` (a shared sub's parts interfere with a
job's only on a call chain; 8d), `CalleeOverCaller` (no call chain makes two bodies
interfere, rule 2) and `TemporaryOverTemporary` (one body's parts don't interfere, rule 1). The
option exists only in the compiler's own tests and under its `mutation` feature, which only the
moonshot crate's tests turn on, so no shipped build can lay an overlay out wrong. With a mutation set the verifier still runs, and its errors go to
`Compilation::overlay_errors` instead of failing the build. The table's programs are
`restart/overlay_restart_rule`, `overlay_save_inputs`, `overlay_captures`, `overlay_call_chain`,
`overlay_temporaries`, `overlay_task_in_sub`, `overlay_programs` (P63's two jobs, one asleep, as P64's job takes their
words) and `overlay_transients` (two jobs calling one yield-free sub, each holding a tag across its
waits), all swept, and `the_overlay_s_rules_each_fail_a_program_broken`
(crates/moonshot/tests/programs.rs) checks each mutation against its program and the way its run
fails; layout/overlay/tests.rs checks the error the verifier gives each. Poisoned, every
mutation fails without a GOJAM, the restart rule's too: its temporary's poison goes into the
parameter's word. So that one is also swept unpoisoned, where its undisturbed run passes and the
sweep fails it. The allocator's own unit tests are layout/overlay/tests.rs.

**The runtime contract** gets runtime tests (hand-written `tests/runtime/*.agc`), each with a
mutation that must fail: a `JOBSTART` that ignores membership; a `SELECTP` that starts a row
before stopping its overlay partner; an ended row sharing core words with an armed row, then
`JOBSTOP` and `SELECTP` on the ended row, after which the armed row must still wake; a row whose
resume word is 0, with `NEWJOB` set for it, which must not run; and the GOJAM inside `SELECTP`
of 4.3, with `MAIN` at its restart limit and an abort program selected, after which no row of the
old program may run.

## 6. The memory report

`moonshot report` (and `--json`) grows a memory section:

```
Fixed: 3 of 27 banks, 2711 words
  bank 05: 1018 of 1024: GUIDANCE (14 states, 702), $nav::filter (shared, 88), constants 21, CADRs 14, far pairs 8
  bank 06:  â¦
  fixed-fixed tables: 52 of 229
  far transfers: 6 calls, 2 gotos (GUIDANCE.descend -> $nav::filter, â¦)
Erasable: 412 of 626 words, 1031 before overlay (â60%)
  permanent 96, vars 12, tests 19
  MAIN: â¦  GUIDANCE: union 31 of 74 (states), subs 18 of 40, slot 6
  shared: transient pool 44 (7 subs), interrupt context 22
  saved by: state unions 43, call graph 22, shared subs 51, programs 140, slots 60
```

A build that doesn't fit (E0818, E0819) lists the largest contributors in its note: the ten
largest bodies (fixed), or the largest regions after overlay, each with its context (erasable).

*As built (4m-2):* the erasable line gives the total before overlay and the saving, and each root
its states' and subs' workspace words, after and before overlay (a task's are "runs"):

```
Erasable: 49 of 626 words, 88 before overlay (â44%): 10 in workspaces, 20 for the scheduler, â¦
  MAIN: 29 words: 10 in workspaces (states 3 of 42, subs 7 of 7), 19 for the scheduler, â¦
```

The JSON has `before_overlay`, and `states` and `subs` for each root. There's no "saved by" line
yet; E0818's note gives the workspaces' words before overlay.

*As built (8b):* E0818 also lists the three largest workspaces in unswitched erasable, each with
its words before overlay: "the largest workspaces: `s` 600 words, `$tests::exit_with` 2 words".

*As built (4m-3):* a line for each program with jobs gives its jobs' workspace words and how many
of them it shares with jobs other programs list, the words the overlay across programs saves
(what it shares with `MAIN` or a job in no program is rule 3's, and isn't counted):

```
  program P63 (BRAKING): 10 words in workspaces, 8 of them shared with other programs' jobs
```

The JSON has the same as `by_program`, each with `program`, `jobs`, `workspaces` and `shared`.

*As built (8a1):* each program's line also gives its jobs' workspace words before overlay
and the saving, and the JSON has `before_overlay` for each:

```
  program P63 (BRAKING): 10 words in workspaces, 12 before overlay (−17%), 8 of them shared with other programs' jobs
```

*As built (8a):* under the Fixed line, a line for each bank gives its words and room, each job's
code in it (the tasks' and the fresh start's too) with its states and subs, and its pools; a last
line counts the far transfers' sites:

```
Fixed: 1612 of 29046 words of code, in 2 banks (05 902, 06 710); 31 in bank 03 for the tables, 38 in bank 02
  bank 05: 902 of 1023: the fresh start 1, MAIN 86 (2 states), TRACKER 500 (4 states), RECORDER 299 (3 states), constants 7, CADRs 7, far pairs 2
  bank 06: 710 of 1023: RECORDER 205 (1 state), SURVEYOR 496 (4 states), constants 3, CADRs 4, far pairs 2
  far transfers: 0 calls, 2 gotos
```

The JSON gives each bank's `room`, `parts`, `constants`, `cadrs` and `far_pairs`, and `far_calls` and
`far_gotos`. Not built: naming the far edges, a shared sub's own entry (no sub is shared across
jobs yet, 3.6), and the "saved by" line, which would need the layout redone without each rule.

## 7. Order, and what else changes

Step labels are the effort board's; implementation-plan.md's phase 8 items move to these steps.

| Step | What | Gives |
|---|---|---|
| **4b-1** (this task) | Banks 01, 04-37 (3.1); placement (3.3); near and far (`DTCF`) gotos and calls (3.2); `AGREE`/`LIMIT` to bank 02; E0819 and the per-bank report (3.7, 6); the yaYUL count test; the small-bank test option; the fixed-fixed free-words test | no 64-state limit |
| **4b-2** | Per-bank constants, runtime constants by name, per-bank CADRs (3.5); resume tables in switched banks with `RESUMEAT` and the `JOBTAB` FBANK word (3.4); the fixed-fixed table check | no 110-point limit |
| **4m-1** | The classes and the overlay verifier on today's layout, which overlays nothing yet; its negative unit tests; poisoning in verification mode (5) | the proof, before any saving rests on it |
| **4m-2** | Rules 1 and 2 (state unions with save inputs and captures, subs along the call graph) and rule 4, with their swept tests and mutation tests; the erasable report | most of the workspace saving |
| **4m-3** | The runtime contract and its tests (4.3); rule 3 and shared yield-free subs (4.4); rule 5 across programs; the slot shrink (4.5) | erasable that scales with jobs |
| **6a** | The interpreter: interpretive ops as yields, its per-job area, `FIXLOC`/`OVFIND` at each switch, its fixed-fixed room (3.1, with hot-path code moving to bank 01) | |
| **8a** | Switched erasable (4.6), superbanks if ever needed | 1279 more words |

4m comes before 6a because the interpreter's work areas are workspaces: they
should be laid out by these rules from the start, not retrofitted.

**Docs that change with it**, as each step lands:
- semantics.md (5.1, 8.4, the sub row of 11 and its staging bullet already match): 1472 (36 banks); 1479,
  1487 and 1646 (`BANKCALL`/`POSTJUMP`, now `DTCF`); 1549-1550 (306 words).
- architecture.md: 390, 419 and 514 (layout, placement, bank 05).
- runtime.md: `JOBTAB`'s row, the slot layout, the contract of 4.3.
- implementation-plan.md: phase 8's items move to 4b, 4m and 8a.
- examples/jobs.moon 39, examples/ranged_types.moon 17 and examples/README.md 47 quote the
  report's "Erasable: N of 626" line; they change with the report.

## 8. Decisions

Decided 29 Dec, as recommended:

1. **Erasable overlay is step 4m, right after 4b**, not phase 8a.
2. **Hot-path scheduler code may leave fixed-fixed for bank 01 behind stubs**, as Luminary's did,
   to make room for the interpreter's 937 words. In 6a, not 4b; 4b only reports the free words.
3. **Jobs overlay across programs** (rule 5), with each row's 4-word wake entry permanent and the
   runtime's slot writes in its contract (4.3).
4. **The overlay verifier runs in release builds too**, unlike the other verifiers (verify.rs
   62-72): the saving rests on it, and it costs compile time only.
5. **yaAGC programs run poisoned by default**, and also unpoisoned under `MOONSHOT_SWEEP=full`.
6. **No shadow-memory harness for now**; revisit if the verifier or the sweep lets an overlap bug
   through.
7. **Yield-free subs are shared between jobs** (4.4): semantics 5.1, 8.4 and 11 say so now.
8. **The interpreter area and `FIXLOC` at each switch go in 6a**, with vectors-and-maths.md, and
   4b and 4m are split into the steps of section 7.

9. **Jobs without interpretive code get a 6-word slot** instead of 16 (4.5), with a size per
   job in `JOBTAB`, in 4m-3: the largest single saving, for about 13 changes in the scheduler.
10. **No placement hints** (`@bank`, `@near`): placement is the compiler's, the report shows far
    edges, and nothing measured asks for hints.
11. **No banks 40-43** until a program needs more than 27 banks; using them needs the superbank
    bit saved in every interrupt lead-in.
