# Proposal: pad load — words the ground loads

Status: **implemented (1 Jan 2027)**: all three pieces are on toolchain (piece 3 is `moonshot scenario`, 10d2). Approved by the toolchain coordinator's review (m_dtb66owy08), step 10c1,
with its five points folded in. It closes gap 4 of docs/nassp.md: REFSMMAT, the LM state vector,
the landing site and TLAND come from the scenario, not from the rope, and survive every restart
and fresh start.

**Headline: `pad var`, a module-level `var` whose first value comes from outside the rope.**

```moonshot
pad var REFSMMAT: Rotation;      // proposed syntax: no `= value`
pad var nav: NavState;           // the LM state vector, written by SERVICER
pad var site: Position;          // the landing site
pad var TLAND: time;
```

Everything else about it is a `var`'s (semantics 8.3): one writer a program, writes committed at
the writer's saves, reads never torn. Three things differ: PROGINIT doesn't give it a value, the
report lists its addresses, and a test must load it.

## 1. The samples

The types are the program's. This sample compiles and runs as it is (examples/pad_load.moon is a
tested version, with its test header), and the report counts 40 words for the four.

```moonshot
type Rotation = mat<dp<B1>>;                 // REFSMMAT, scaled as Luminary's
type Position = vec<dp<B24, m>>;             // ±16,777 km, to 1/16 m
type NavState = {
    position: Position,
    velocity: vec<dp<B13, m/s>>,             // ±8192 m/s
    at:       time,
};

pad var REFSMMAT: Rotation;                  // read only: no writer
pad var nav: NavState;                       // SERVICER's
pad var site: Position;
pad var TLAND: time;

job SERVICER(priority: 20, deadline: 1500ms, on_error: OnError::Restart) {
    state start () {
        goto integrate;
    }
}

state integrate () {
    let was = nav;
    let dv: vec<dp<B13, m/s>> = [0.0m/s, 0.0m/s, -0.5m/s];   // the pass's PIPA and gravity, elided
    nav = NavState { position: was.position, velocity: was.velocity + dv, at: was.at + 200cs };
    done;
}

state main () {
    $core::start(SERVICER);
    let to_go = wrap(TLAND - $clock::now());
    let s: Position = saturate(REFSMMAT * site);             // the site in stable-member axes
    $tests::set_raw(slot: 0, value: saturate((to_go / 100) as int));
    done;
}
```

A test loads every pad var with one header line each. The value follows a `var` first value's
rules (E0125: literals, `const`s, records, `vec`s and `mat`s of them) in the declared type and units,
exact unless it opts into rounding with `~`:

```moonshot
// pad: REFSMMAT = [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]
// pad: nav = NavState { position: [0.0m, 0.0m, 1_737_550.0m], velocity: [0.0m/s, 0.0m/s, -1.0m/s], at: 0cs }
// pad: site = [0.0m, 0.0m, 1_737_400.0m]
// pad: TLAND = 60_000cs
```

## 2. The rules

- **Lifetime.** A pad var's words are loaded into erasable before the AGC starts: by the harness
  in a test, by the scenario's `EMEM` lines in NASSP. Nothing in the rope initialises them.
  PROGINIT skips them, FRESHGO zeroes only the scheduler's words (runtime/sched/restart.agc), and a
  GOJAM never touches a `var`. So a fresh start (power-up, or a restart storm past RSTLIMIT)
  keeps what the ground loaded, or what the writer last committed. That is Luminary's behaviour: a fresh start
  doesn't lose the state vector. A program that wants a fresh value at a fresh start uses a plain
  `var`.
- **Writers.** As a `var`'s: none (read only, like REFSMMAT, the site and TLAND), or one in each
  program (E0905), all jobs or all tasks, with a working copy only where a store can't wait for the
  save. A pad var a task writes is at most 2 words (E0919). The writer's stores are transactional,
  as any `var`'s: a restart drops what the body stored since its last save, and the pad value is
  the first committed value.
- **The ground loads the committed words only** (`GVnnnn`), never a working copy (`GWnnnn`). A
  working copy needs no first value of its own, pad var or not: PROGINIT never writes one, and
  the writer loads it from the committed words at the entry of each state that uses the var (a
  task, at each run), before its body reads it. A restart reruns that entry, so it reloads the
  copy. Piece 2's restart program has a pad var with a working copy and checks its first read
  sees the pad, at the start and after a GOJAM.
- **Range analysis takes nothing from the writer.** A read of a pad var is its type's full range,
  as any `var` read is today (`Rvalue::Global` in analysis/ranges.rs). A test pins this for pad
  vars, so a later tightening of `var` ranges from their writers' stores can't include them: the
  ground's value is no store the compiler saw.
- **Types (E0141, new).** A pad var's type is made of numbers: `sp`, `dp`, `int`, `time`, and
  records, `vec`s and `mat`s of them. No ranged type, `bool`, enum or `Option`: the ground can load
  any bits, so the compiler may assume nothing a type's range or tag says. A program narrows what
  it reads with a checked `as` (`TLAND as Window`). Two loads can still be out of the program's
  expectations (−0, a `dp` whose words have opposite signs); piece 2 adds a test that loads and reads both.
- **Where it lives.** Unswitched erasable, as every `var` (E0818 counts its words, twice with a
  working copy). It is never overlaid. The pad vars come first, at `END-UE` (0260), in
  declaration order, so their addresses change only when the pad vars do, not with the jobs or
  the test words (piece 1 settled this).
- **Throttle and guidance constants stay `const`.** Luminary pad-loads some (the throttle limits,
  the guidance targets) so the ground can change them without a new rope. Each of ours is built
  for its scenario, so a `const` costs no erasable and keeps its exact value for range analysis.
  A constant becomes a pad var when a scenario needs to change it without a rebuild.
- **Stdlib modules can declare them.** `$pipa`'s bias and scale compensation (Luminary's PBIASX,
  PIPASCFX, from the mission cfg's `LMPIPABIASX=`…) are the first candidates, in gap 2.

## 3. The report and the listing

The scenario generator (gap 9) needs each word's address, E-bank and scale. It reads them from
the build that made the rope, because the addresses move with the layout. `moonshot report` gets a
section with one line for each number in each pad var:

```
Pad load: 40 words, unswitched; PROGINIT, fresh starts and restarts leave them
  REFSMMAT[0][0]   E0,1660 (EMEM 0260)  2 words  dp<B1>        read only
  …
  nav.position[0]  E0,1702 (EMEM 0302)  2 words  dp<B24, m>    SERVICER, no working copy
  …
  TLAND            E0,1726 (EMEM 0326)  2 words  dp<B28, cs>   read only
```

`moonshot report --json` has the same as a `pad` array: `name`, `address` (the flat `EMEM`
address, bank × 0400 + offset), `ebank`, `offset`, `words`, `type`, `scale`, `unit`, `writers`
and `copy`. One entry a
number, so the generator never has to know how records are laid out. In the emitted `.agc` a pad
var is a `GVnnnn` as any `var`, its `ERASE` commented `# PAD nav` where a var's says `# VAR x`, so
the listing agrees with the report.

## 4. Tests

- **`// pad: NAME = VALUE`**, one a pad var, as in section 1. The compiler turns the value into
  words at the pad var's addresses: it compiles the program again with each `pad var X: T;` read as `var X: T = VALUE;`, so a value's rules and errors are a first value's (`Compilation::pad_load`). A test that doesn't load one of
  its program's pad vars is a harness error naming the var, before it runs: an unloaded pad is what
  would fly as zeros.
- **Loading.** yaAGC's debugger can't write erasable today (`set var` is ignored: checked on the
  patched 0cfe36b). Patch 0024 adds `poke ADDR VALUE`, octal, a flat address: for tests only (NASSP loads the pad through a scenario's `EMEM` lines). The harness
  pokes every pad word after yaAGC starts and after every `reset` (patch 0015 restores power-on
  erasable), before `run`. Then every restart-sweep variant starts with the pad loaded, and the
  rope runs as it would in NASSP: erasable preloaded, REDOCTR zero, a fresh start.
- **What to test:** a program reads back each pad var; a restart program shows a writer's
  committed pad value survives a GOJAM and a fresh start; an error test for E0141 and one
  for a missing `pad:` line.

## 5. Cost

- **Erasable:** the words of its type, plus a working copy's where one is needed. For the P66
  milestone: REFSMMAT 18, the state vector 14 (two dp vecs and a time), the site 6, TLAND 2: 40 of
  592 words. SERVICER's whole-record store, as 16.4's, needs no working copy. p66 uses 381 today.
- **Fixed and time:** less than a `var`'s, since PROGINIT stores nothing for it.
- **`poke` is test-only.** Patch 0024 is in the harness's yaAGC alone, as every patch in
  scripts/yaagc-patches. NASSP loads the pad through the scenario's `EMEM` lines (nassp.md
  section 4), with no poke and nothing in the rope.

## 6. Options considered

1. **`pad var`, a `var` with its first value from outside (recommended).** One new word; every
   `var` rule carries over; a written pad var is the state vector that navigation keeps.
2. **A read-only `pad` declaration.** SERVICER would copy the pad into a plain `var` at its start:
   twice the words, and a fresh start would put back the ground's stale state vector.
3. **`var x: T = pad;`** The same meaning, but `pad` would look like an expression in a place
   that takes one.
4. **Fixed addresses (`pad var TLAND: time at 0o1700;`),** so the generator needs no report. It
   gives the layout a second owner for no gain: the generator reads the build that made the rope.
5. **A stdlib `$pad` module with the names fixed.** That is policy in the toolchain: which words a
   mission pad-loads is the program's choice.

**Later, not in this proposal:** loading a pad var from the DSKY (V21-V25) or an uplink (V71). Each
would be a writer in the program, a DSKY load or an uplink job, under the one-writer rule.

## 7. Pieces

1. **Compiler** (1-2 h): `pad var` in the grammar (`pad` a keyword, also in `ArgName` as the
   other keywords are), HIR/MIR/LIR carry it, PROGINIT skips it, E0141, the `# PAD` comment, the
   report's Pad load section and `--json`, the full-range test. Error tests; `pad var` in
   semantics 8.3 and 11, `pad` in 1.1's keywords. Its program tests can't load a pad yet, so they
   read zeros: allowed until piece 2.
2. **Harness** (1-2 h): patch 0024 `poke`, the `pad:` header, loading after start and `reset`,
   the missing-line error, examples/pad_load.moon (in examples/README.md) and a restart program.
3. **Generator** (gap 9, `moonshot scenario`, docs/nassp.md 4): reads the report's `pad` and writes the `EMEM` lines, converting
   from Luminary's words in the same scenario.
