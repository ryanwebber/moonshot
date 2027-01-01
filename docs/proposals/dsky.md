# Proposal: the DSKY — nouns, verbs and crew dialogue

Status: **accepted (30 Dec 2026)**, design step 7p of the toolchain effort; one review round,
then Ryan's decisions (section 9). Phase 7 builds on it. It settles semantics 9.2 to 9.4, which
are unsettled; 9.1 (programs) is built. Semantics is edited with phase 7 (section 9 lists
the edits).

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
  the program rows, needs a new `$core::` request that selects by number (decision 3).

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
- **One question at a time.** A `flash` while another job's is up is alarm 01502 and an abort,
  as a second `GOFLASH` is in Luminary: there is no queue. A program keeps its questions apart
  (one asking job, or questions in sequence); the restart sweep and a test show the alarm.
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
4. **`$dsky::flash`** and `$dsky::display`: dialogue, 01502 on a second flash, the restart sweep
   over a flash and a load. Risk: a `$`-module state with exits is untested so far.
5. **Example 16.5 in full** with its `keys:` script (Checkpoint H).

## 8. The samples, and how they were checked

Compiled with `moonshot report` and run with `moonshot run` at 2781d67 (origin/toolchain), with
`$dsky::` and `$pinball::` entries as stand-in subs and states in the file (`dsky_set` for
`$dsky::set`). They are in the task's notes, not the repo.

| Sample | Result |
|---|---|
| sections 3-5's nouns, load, verb, `change_program` and `DSKY` job (`nouns.moon`) | 0 checks remain (2 removed), runs to EXIT; the `DSKY` job takes 65 words of erasable, 54 in workspaces |
| the same with a job in P66 also writing `rod_step` | E0905, both writers named |
| section 5's dialogue with a stand-in `flash` (`dialogue.moon`) | 0 checks (6 removed); runs with each stand-in answer: V34 exits 34, V33 then a keyed R1 = 2 exits 2, V33 twice keeps gain 1, ENTER on V99 recycles three times then selects P00 |
| N60 alone, as `$dsky::set` calls and as a returned `Readout` record of three `Option<Digits>` | both 0 checks; the `DSKY` job's workspaces are 31 and 79 words (decision 2) |

Working them found: a record `const` is still E0125, and `match` has no integer patterns, so
nouns use `if` chains. Neither blocks the design.

## 9. Decisions

Ryan decided all five on 30 Dec 2026: 1, 2, 3 and 5 as recommended, 4 as Luminary does.

1. **How a program hands over its DSKY:** subs and a state named in the entry
   module, as `MAIN` names `main`; no new syntax. Not a table `const` of records
   naming subs, which would need sub references and record constants.
2. **A noun's shape:** a sub that calls `$dsky::set` for each register and returns
   whether the noun exists: 31 words of workspace for N60 alone. Not a returned `Readout`
   value (three `Option<Digits>`): 79 words.
3. **V37:** the program's `change_program` state maps numbers to
   `goto $program::select`. Not the runtime selecting by the header's `number:`,
   which would need a new `$core::` request.
4. **Two questions at once:** Luminary's alarm 01502 and an abort. Not a queue in which the
   second `flash` waits its turn (new runtime code).
5. **Nouns per build or per program:** one build-wide set; a noun that
   means nothing in this program shows blanks. Not jobs-and-scheduler 5.2's
   sketch of a noun sub per program.

**Semantics edits, made with phase 7:** 1.1 (its noun and verb keywords go), 8.4 (pinball as a
context), 9.2-9.4 (from this proposal), 10.2 (`DSKY`'s fixed `on_error`).

## 10. As built (piece 3, 31 Dec 2026)

Where piece 3 differs from sections 3 to 6:
- **Every program has the `DSKY` job.** One without hooks gets `<stdlib>/dsky_hooks.moon` (the
  runtime's nouns; OPR ERR for a load, a verb or V37), not no job. It costs about 176 words of
  fixed memory and 11 of erasable a program.
- **Every noun goes through the `noun` hook**, the runtime's too: `$dsky::standard(number:)`
  shows N09 and N36. The numbers are `$dsky::NounNumber`, `VerbNumber` and `ProgramNumber`
  (`int in 0 .. 99`), not a `Noun` type.
- **Loads are decimal**, a sign and five digits; octal loads are only the runtime's (N09).
- **`change_program`'s `done` ends the `DSKY` job**; the next key starts it again.
- **The hooks are found by E0137** (one defined means all four, with these signatures), a
  diagnostic section 6 said the DSKY wouldn't need.
- **Pinball spans banks 40 and 41**, and its calls are entered with +0 in A, through a chain of
  `AD ONE` words in bank 03 (docs/runtime.md, section 6).
- **PROG is shown by T4RUPT polling** `MODREG` against what it last showed; after a start or
  restart P00 stays blank.
- **The job can end inside pinball** with the superbank set, so `CHJSTART` resets it: +3 MCT a
  dispatch (137 to 140).

## 11. As built (piece 4, 31 Dec 2026)

Where piece 4 differs from section 5:
- **`flash` and `display` are in `<stdlib>/dsky.moon`**, over four runtime calls: `PINFLASH`,
  `PINDISP`, `PINANSR` and `JOBSLEEP`. Pinball doesn't show the verb and noun itself: it leaves
  them in `NVDUE` and starts the `DSKY` job, which shows them before the keys queued, so the
  asking job never runs pinball's code.
- **The `DSKY` job can't flash**: `PINFLASH` refuses its own flash (01502), since it would sleep
  on a question only it could take the answer to.
- **A display while a flash is up is dropped**, so that the flash stays what the crew sees.
- **A load during a flash answers it**: ENTER on the flashed load's data exits `entered`, and the
  `load` hook isn't called. V32 and the please verbs (V50-V54, V97, V99) exit `entered` too, with
  what was keyed (`None` for a please verb).
- **An abort leaves a job in no program asleep on its question**: the abort stops only the jobs
  some program lists, and the crew can still answer it (tests/programs/dsky_flash_busy.moon).
- **`$dsky::flash` sleeps on `JOBSLEEP`, whose wakes are at least 20 cs apart**: each answer is a
  key, and the crew can't key faster. The load check charges the `DSKY` job what it can do: a key's
  pass each 100 cs (the key bucket's rate, with a burst of 8 at 20 cs), the lights test's end each
  5 s, a round that asks the hooks (the monitor's display or a key's answer) once each 96 cs
  display slot, and a V37 that selects once each 30 s, plus one item for each select's PROG and
  one round for each `flash` or `display` a job can make (load.md section 15). In a program with
  only `MAIN` that's 1272 mct a key and 4356 a round, about 9% of the CPU (8.9% in
  crates/compiler/tests/report.rs).
- **ENTER waits for the display slot**: a key's answer that asks the hooks runs at once if no round
  ran in the last 0.96 s, and otherwise in the next slot, 0.96-1.20 s after the last round. A burst
  of ENTERs gets one round a slot (runtime.rs `a_burst_of_enters_gets_one_display_round_each_slot`).
  A monitor verb's ENTER is such a round, as it asks the noun hook, so the monitor's first display
  comes a slot later, about a second after the ENTER (tests/programs/ex16_5.moon waits for it).
- **The build report lists a state with exits only where something enters it**, so the stdlib's
  `flash` isn't in every report's Returns.
