# Proposal: the DSKY — nouns, verbs and crew dialogue

Status: **draft, revision 2, for Ryan's review (30 Dec 2026)**, design step 7p of the toolchain
effort; one review round folded in. Phase 7 builds on it. It settles semantics 9.2 to 9.4, which
are unsettled; 9.1 (programs) is built. Semantics isn't edited until Ryan approves (section 9
lists the edits).

**Headline: pinball stays Luminary's, in the runtime; a program's DSKY is three ordinary subs.**
- Pinball (keys, digits, flashing, the standard verbs, monitor, the please verbs) is imported
  from Luminary as runtime code. It stops reading Luminary's noun tables and fanning to extended
  verbs.
- At those seams it hands over to a stdlib job, `DSKY`, which calls the program's `noun`, `load`
  and `verb` subs, and its `change_program` state for V37. A program writes them as it writes
  any sub or state.
- Crew dialogue is a stdlib state with exits: `goto $dsky::flash(verb: 99, noun: 62) then {
  proceeded => …, terminated => …, entered(r1, r2, r3) => … }`. It sleeps until the crew answers,
  and a restart flashes it again because the state runs again.
- The compiler gains three small facilities and no DSKY diagnostic (section 6). What it checks
  (the format fits, one writer for a loaded value, untorn reads, a verb can't wait, its cost)
  comes from rules it already has.

Sources: Luminary099 in Virtual AGC 0cfe36b (kb: virtual-agc-is-the-primary-resource);
`PINBALL` is PINBALL_GAME__BUTTONS_AND_LIGHTS.agc, `DIR` DISPLAY_INTERFACE_ROUTINES.agc, `FSR`
FRESH_START_AND_RESTART.agc. Every sample compiles and runs (section 8).

## 1. What Luminary does

- **Keys.** `KEYRUPT1` starts a `CHARIN` job per key (`NOVAC`, priority `CHRPRIO`, 24). `CHARIN`
  assembles VERB, NOUN, digits and ENTER into `VERBREG`, `NOUNREG` and the registers, then
  `VERBFAN` jumps through `VERBTAB` (PINBALL:998): V01-V07 display, V11-V17 monitor, V21-V25
  load, V27 fixed memory, V30/V31 request executive/waitlist, V32 recycle, V33 proceed, V34
  terminate, V35 lights test, V36 fresh start, V37 change program. V40 to V99 go to `LST2FAN` in
  EXTENDED_VERBS.agc.
- **Nouns** are table rows: `NNADTAB` gives an address, `NNTYPTAB` a component count and scale
  code, `SFINTAB`/`SFOUTAB` the scale factors, and for nouns 40 and up (mixed nouns) `IDADDTAB`
  and `RUTMXTAB` one of each per register (PINBALL_NOUN_TABLES.agc). Pinball reads them in many
  places (`TESTNN`, `UPDATNN`, the monitor, `DECDSP`, loads through `NOUNADD`). The DSKY has no
  decimal point: "XXXX.X" is a scale, the display is five digits and a sign.
- **Monitor** (V16): a waitlist task `MONREQ` every 1 s (`MONDEL OCT 144`) starts a `MONDO` job
  that redisplays the noun (PINBALL:2347-2433).
- **Crew dialogue.** `GOFLASH` flashes a verb and noun, and the calling job sleeps in `ENDIDLE`
  with its return in `CADRSTOR` until the crew answers: V34 returns to the call +1 (terminate),
  V33 to +2 (proceed), ENTER after a load or V32 to +3 (DIR:90). A second `ENDIDLE` is alarm 1206
  (PINBALL:3154-3182) and a second `GOFLASH` an abort, 01502 (DIR:370-375, 776-781): there is no
  queue. `DSPLIST` holds one job waiting to display (`NVSUBUSY`), not a list. The please verbs
  (V50-V54, V97, V99) route ENTER through `LST2FAN` to `LOADLV`, and `RECALTST` wakes the job by
  adding to its `LOC`.
- **Restarts.** `STARTSB2`, run on every restart, kills the monitor and clears `CADRSTOR`,
  `MONSAVE`, `DSPLIST`, `VERBREG` and `NOUNREG` (FSR:553-561). The restart groups then run again,
  and a routine that had flashed flashes again.
- **Size**, counted in yaYUL's listing of Luminary099: PINBALL 2119 words, DIR 651, KEYRUPT 68,
  the noun tables 583, extended verbs 979.

## 2. Who owns what

| Owner | What |
|---|---|
| **Runtime** (runtime/pinball/, imported) | `KEYRUPT1`, `CHARIN`'s digit and register entry, the display buffer and `DSPOUT` through `T4RUPT`, flashing, KEY REL (the redraw through `PINBRNCH`) and OPR ERR, decimal and octal conversion (`DSPDECVN`, `REQDAT`, `ALLDC`/`OC`), V01-V06, V11-V16, V21-V25, V32-V35, the please verbs, the monitor timer, waking the job that flashed |
| **Stdlib** (`<stdlib>/dsky.moon`) | the types (`Digits`, `Register`, `NounNumber`, `VerbNumber`, `ProgramNumber`, `Key`), the `DSKY` job, `$dsky::set`, `set_octal`, `keyed`, `standard`, `oper_err`, `display`, `flash` |
| **Program** | `noun`, `load`, `verb` and `change_program`: what each noun shows and accepts, what each extended verb does, which program each V37 number selects |
| **Compiler** | section 6: three facilities, and the checks it already has |

- **Rewritten, not imported:** V01-V06, V16 and V21-V25 work over a three-register buffer that
  `noun` fills and `load` reads, not over `NOUNADD`. Digit I/O, `DSPDECVN`, `REQDAT`, `ALLDC/OC`
  and `DSPOUT` are kept as they are.
- **Words pinball keeps between keys:** `VERBREG`, `NOUNREG`, `REQRET`, `DSPCOUNT`, `LOADSTAT`,
  `CADRSTOR`, `MONSAVE`, the register buffer. The runtime owns them in its erasable, and every
  restart clears them, as `STARTSB2` does.
- **Dropped from Luminary:** V07 and V17 (DP display: every register is already five digits),
  V27 and N01-N03 (machine addresses), V30 and V31 (they start arbitrary code), V36 (a key that
  fresh starts), priority displays (`PRIODSP`), and the mark routines. Each can come back if a
  program needs it.

## 3. Nouns and loads: what a program writes

```moonshot
type Rate = sp<B9, m/s>;
type Height = sp<B14, m>;
type Step = int in 1 .. 5;
const TENTHS_FT_S: sp<B6, s/m> = ~32.8084s/m;   // m/s to tenths of a ft/s: N60 R2, XXXX.X
const FT_PER_M: sp<B2> = ~3.28084;              // N60 R3, XXXXX ft
var altitude_rate: Option<Rate> = None;         // written by a radar task
var altitude: Height = 1_000.0m;
var rod_step: Step = 1;                         // V21 N89 loads it, so the DSKY job writes it

// What noun `number` shows. false: there's no such noun, and pinball lights OPR ERR.
sub noun(number: NounNumber) -> bool {
    if number == 60 {
        $dsky::set(register: 1, value: None);                 // blank
        match altitude_rate {
            Some(v) => { $dsky::set(register: 2, value: Some((v * TENTHS_FT_S) as Digits)); }
            None => { $dsky::set(register: 2, value: None); }
        }
        $dsky::set(register: 3, value: Some(((altitude as sp<B14>) * FT_PER_M) as Digits));
        return true;
    }
    if number == 89 {
        $dsky::set(register: 1, value: Some(rod_step as Digits));
        $dsky::set(register: 2, value: None);
        $dsky::set(register: 3, value: None);
        return true;
    }
    return $dsky::standard(number: number);   // N09 alarms, N36 clock, N65 sample time
}

// Store what the crew keyed into noun `number`. false: refused, OPR ERR, and nothing changes.
sub load(number: NounNumber) -> bool {
    if number == 89 {
        match $dsky::keyed(register: 1) {
            Some(v) => {
                if v >= 1 and v <= 5 {
                    rod_step = v as int as Step;
                    return true;
                }
            }
            None => {}
        }
    }
    return false;
}
```

- **`Digits`** is `dp<B28> in -99999 .. 99999`: what a register shows. The noun converts units
  and scale itself, with ordinary arithmetic; `as Digits` is where the format meets the range.
  Range analysis proves it fits or the build report lists the check that remains. Both above are
  proven (a `Rate` is at most 512 m/s, 16 796 tenths of a ft/s). An unproven one that fails
  saturates and alarms 03004, and the `DSKY` job carries on (section 5).
- **Octal.** `$dsky::set_octal(register:, value: int)` shows the low 15 bits in octal. V01-V05
  show the registers the noun set, in octal, not raw memory words.
- **Loads** (V21-V25): pinball shows the noun, flashes the load verb, takes the keyed registers,
  then calls `load`. `$dsky::keyed(register:)` is `None` for a register the verb didn't ask for.
  The program range-checks with `if`, so a bad value is refused, not an alarm.
- **A loaded value has one writer, the `DSKY` job**, by the rule every `var` already has
  (E0905): guidance that also writes `rod_step` is an error. A value a program job must also
  write is asked for with a flashed load instead (section 5), which that job stores.

## 4. Extended verbs and V37

```moonshot
// Extended verbs, V40 to V99 but the please verbs. false: OPR ERR.
sub verb(number: VerbNumber) -> bool {
    if number == 58 {
        rod_step = 1;
        return true;
    }
    return false;
}

// V37 NN. The DSKY job runs it as `goto change_program(number: NN)`.
state change_program (number: ProgramNumber) {
    if number == 66 { goto $program::select(next: P66); }
    if number == 0 { goto $program::select(next: P00); }
    $dsky::oper_err();
    done;
}
```

- A verb is a sub, so it runs to completion: it can't wait, `goto` or commit, its loops are
  bounded, and its writes are saved at the `DSKY` job's save, so a restart leaves none half done.
  It can make `$core::` requests (start, stop, select). A verb that needs more starts a job,
  which then asks the crew if it must.
- The please verbs (V50-V54, V97, V99) stay in the runtime, ahead of the seam: they are how the
  crew answers a flash.
- **V37** is a program state, so the program chooses which numbers select what; abort programs
  are simply not listed. The alternative, the runtime selecting by the header's `number:` from
  the program rows, needs a new `$core::` request that selects by number (question 3).

## 5. The `DSKY` job and crew dialogue

The stdlib declares the job pinball hands over to. It is in no program, at Luminary's `CHRPRIO`
(24), and `KEYRUPT1` and the monitor timer start it by its fixed row, as `$core::start` does:

```moonshot
job DSKY(priority: 24, on_error: OnError::Continue) {
    state start () {
        match $pinball::key() {             // runs CHARIN on the queued keys
            Key::Idle => {}
            Key::Display => { if not noun(number: $pinball::noun()) { $dsky::oper_err(); } }
            Key::Load => { if not load(number: $pinball::noun()) { $dsky::oper_err(); } }
            Key::Extended => { if not verb(number: $pinball::verb()) { $dsky::oper_err(); } }
            Key::Program => { goto change_program(number: $pinball::program()); }
        }
        if $pinball::pending() { goto start; }   // keys came while this ran
        done;
    }
}
```

- `noun`, `load`, `verb` and `change_program` are named in the program's entry module, as `MAIN`
  names `main`. A program that defines `noun` gets `<stdlib>/dsky.moon` and must define all four;
  one without them has no `DSKY` job, and pinball lights OPR ERR on every key that needs one.
- `CHARIN`'s exits return to `$pinball::key()` instead of `ENDOFJOB`, so one job takes a burst
  of keys. `on_error: Continue` is fixed: a failed check in a noun alarms and the job carries
  on, rather than taking the program down (a change to semantics 10.2).
- **Cost** is the program's: the subs' workspaces overlay one another. The job declares
  `@period(1s)` (semantics 12.2, not parsed yet), so the load check counts it once a second (a
  monitor) with its WCET (the longest noun, load or verb plus pinball's
  display); key bursts are background. Every abort-program job must outrank it (E0915), so
  above 24.

**Crew dialogue** is a state with exits:

```moonshot
// V99 N62: please enable the engine (Luminary's P63 ignition decision).
state ask_ignition (tries: Tries) {
    goto $dsky::flash(verb: 99, noun: 62) then {
        proceeded => { goto ask_gain(tries: 0); },             // V33
        terminated => { goto $program::select(next: P00); },   // V34
        entered(r1, r2, r3) => {                               // ENTER, or V32 recycle
            if tries < 3 { goto ask_ignition(tries: (tries + 1) as Tries); }
            goto $program::select(next: P00);
        },
    }
}

// V21 N89 flashing: the crew keys R1, and this job stores it.
state ask_gain (tries: Tries) {
    goto $dsky::flash(verb: 21, noun: 89) then {
        proceeded => { goto braking(); },  // keep the old gain
        terminated => { goto braking(); },
        entered(r1, r2, r3) => {
            match r1 {
                Some(v) => {
                    if v >= 1 and v <= 5 {
                        gain = v as int as Gain;
                        goto braking();
                    }
                }
                None => {}
            }
            if tries < 3 { goto ask_gain(tries: (tries + 1) as Tries); }  // refused: ask again
            goto braking();
        },
    }
}
```

- `$dsky::flash(verb:, noun:) exits { proceeded, terminated, entered(r1, r2, r3: Option<Digits>)
  }` asks pinball to flash and sleeps on a deadline-free `JOBSLEEP`. `CADRSTOR` holds the job's
  row, not an address; the answer waits in `LOADSTAT`, and a rewritten `RECAL2` wakes the job
  by row. A flashed load hands the keyed registers to `entered`, and the asking job stores them:
  its own var, written at its own save.
- **A restart flashes again.** The state is its parameters, so after a restart it runs from the
  top and asks again, as Luminary's restart groups do. An answer the crew gave after the last
  save is lost and they answer again; the restart sweep checks that nothing else is.
- **One question at a time.** A `flash` while another job's is up sleeps until that one is
  answered, then flashes. Luminary has no such queue (a second `GOFLASH` is 01502): it is new
  runtime code, one entry per job that can flash (question 4).
- `$dsky::display(verb: 16, noun: 63)` shows a verb and noun without flashing, so a program can
  start a monitor (Luminary's `NVSUB`). It writes at once and can be repeated; semantics 6.4
  already lists a display selection as a repeatable write.
- **Restarts** drop a monitor, a half-keyed verb or noun and a load in progress, as `STARTSB2`
  does; the crew keys them again.

## 6. What the compiler does

Three facilities, none DSKY-specific in kind:

1. **Merge `<stdlib>/dsky.moon` into the entry module** when it defines `noun`, as the prelude's
   job.moon is merged (resolve.rs) so `MAIN` can name `main`. `$`-modules stay separate.
2. **Check the four hooks' signatures**, as `check_main` checks `main`.
3. **A fixed row for the `DSKY` job**, as `MAIN` has one (emit.rs), so `KEYRUPT1` can start it.

The checks are ones it already has:

| Check | Rule it already has |
|---|---|
| a register's value fits five digits | the narrowing `as Digits`, range analysis, the report |
| a loaded value has one writer | E0905, the `DSKY` job being a root |
| a noun's read of interrupt data is untorn | section 8.3's reads (one `DCA`, working copies) |
| a verb, noun or load can't wait or commit | it's a sub |
| a verb doesn't command an output | E0917: the `DSKY` job is in no program |
| what a dialogue costs in erasable | the returns in the build report (state-exits) |
| how long a key or monitor takes | WCET of the `DSKY` job (phase 5) |

## 7. Phase 7, in pieces

Each is one merge, green, with a test that drives the keys.

1. **`keys:` header and the display decoded**: restore `DSPOUT` in moonshot's `T4RUPT`
   (runtime/luminary/T4RUPT_PROGRAM.agc cuts it out), test it by writing `DSPTAB`; the harness
   injects keys on channel 015 and decodes channel 010 into verb, noun and registers, so a test
   says `// keys: V35E` and checks the DSKY. Pinball not yet in.
2. **Pinball imported**, with the standard verbs over the register buffer and the runtime's
   nouns (N09, N36).
3. **The `DSKY` job**, the three compiler facilities, and `noun`/`load`/`verb`/`change_program`:
   V06 and V16 of a program's noun, V21 loads, extended verbs, V37, OPR ERR. examples/dsky.moon.
4. **`$dsky::flash`** and `$dsky::display`: dialogue, the one-question queue, the restart sweep
   over a flash and a load. Risk: a `$`-module state with exits is untested so far.
5. **Example 16.5 in full** with its `keys:` script (Checkpoint H).

## 8. The samples, and how they were checked

Compiled with `moonshot report` and run with `moonshot run` at 6a5f623 (origin/toolchain), with
`$dsky::` and `$pinball::` entries as stand-in subs and states in the file (`dsky_set` for
`$dsky::set`). They are in the task's notes, not the repo.

| Sample | Result |
|---|---|
| sections 3-5's nouns, load, verb, `change_program` and `DSKY` job (`nouns.moon`) | 0 checks remain (2 removed), runs to EXIT; the `DSKY` job takes 65 words of erasable, 54 in workspaces |
| the same with a job in P66 also writing `rod_step` | E0905, both writers named |
| section 5's dialogue with a stand-in `flash` (`dialogue.moon`) | 0 checks (6 removed); runs with each stand-in answer: V34 exits 34, V33 then a keyed R1 = 2 exits 2, V33 twice keeps gain 1, ENTER on V99 recycles three times then selects P00 |
| N60 alone, as `$dsky::set` calls and as a returned `Readout` record of three `Option<Digits>` | both 0 checks; the `DSKY` job's workspaces are 31 and 79 words (question 2) |

Working them found: a record `const` is still E0125, and `match` has no integer patterns, so
nouns use `if` chains. Neither blocks the design.

## 9. For Ryan

**Questions**

1. **How a program hands over its DSKY.** Recommended: subs and a state named in the entry
   module, as `MAIN` names `main`; no new syntax. The other way is a table `const` of records
   whose fields name subs, which needs sub references and record constants (new language
   surface).
2. **A noun's shape.** Recommended: a sub that calls `$dsky::set` for each register and returns
   whether the noun exists: 31 words of workspace for N60 alone. The other way returns a
   `Readout` value (three `Option<Digits>`), more value-like and easier to test: 79 words.
3. **V37.** Recommended: the program's `change_program` state maps numbers to
   `goto $program::select`. The other way: the runtime selects by the header's `number:`, which
   needs a new `$core::` request.
4. **Two questions at once.** Recommended: the second `flash` waits its turn (new runtime code).
   The other way is Luminary's: abort 01502.
5. **One set of nouns per build or per program.** Recommended: one build-wide set; a noun that
   means nothing in this program shows blanks. The other way follows jobs-and-scheduler
   5.2's sketch, each program its own noun sub, which makes the hooks per program.

**Semantics edits once approved:** 1.1 (its noun and verb keywords go), 8.4 (pinball as a
context), 9.2-9.4 (from this proposal), 10.2 (`DSKY`'s fixed `on_error`).
