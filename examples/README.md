# Examples

Small programs that show the moonshot language as it is built today, one topic each. They are
meant to be read in about this order. Each is tested: `cargo test` compiles every example (with no
warnings allowed), runs it on yaAGC and checks the result its `// expect:` header gives, or that
it ended in `goto $tests::pass`. To run one yourself:

```bash
cargo run -- run examples/units.moon             # prints ASSRTVAL, the result
cargo run -- report examples/ranged_types.moon   # the checks that remain, and why
cargo run -- report examples/control_flow.moon   # each state's and sub's worst-case time, too
cargo run -- report --json examples/p66.moon     # the same report as JSON, which tests read
```

[docs/semantics.md](../docs/semantics.md) is the language's design; section 15 says what's built.

- [fixed_point.moon](fixed_point.moon): `sp` and `dp`, scales in the type ("SCALED AT B9"), and
  what products and quotients become (a quotient by an `sp` into a `dp` is two `DV`s), with
  `dp * dp` and `dp / dp` on the interpreter and its push-down depth in the build report.
- [units.moon](units.moon): units on types and literals, how they combine, and `as` to drop,
  attach or convert one (cs to s).
- [literals.moon](literals.moon): exact literals, `~` to accept rounding, octal alarm codes.
- [control_flow.moon](control_flow.moon): `if`, `for`, and `while` with its `bound` and `else`,
  and the build report's timing: each loop charged its bound.
- [subs_and_consts.moon](subs_and_consts.moon): subs with named arguments, and `const`s.
- [records.moon](records.moon): records, nested, copied and written a field at a time.
- [pad_load.moon](pad_load.moon): `pad var`, the words the ground loads (REFSMMAT, the state
  vector, the landing site and TLAND), which no fresh start or restart touches; where the build
  report puts them; and the `// pad:` test header that loads them. `moonshot scenario` loads it
  from a NASSP scenario flown with Luminary099 (docs/nassp.md, 4).
- [enums_and_option.moon](enums_and_option.moon): `enum`, `Option` and `match`.
- [vectors.moon](vectors.moon): `vec` arithmetic, components, literals, `dot`, `cross`, `abs` and `unit`, on `vec<sp>` and `vec<dp>`.
- [matrices.moon](matrices.moon): `mat`, its rows and elements, literals, `transpose`, and turning a vector with `m * v` and `transpose(m) * v`.
- [trig.moon](trig.moon): `sin` and `cos` of an `sp<B-1, rev>` angle, Luminary's single-precision `SPSIN` and `SPCOS` in basic code.
- [attitude.moon](attitude.moon): `$att`, the attitude maths on the CDUs: the DAP's gimbal-to-body elements in a task, a CDU error in body axes, and the stable-member-to-navigation-base matrix.
- [checks_and_alarms.moon](checks_and_alarms.moon): checked arithmetic, `saturate`, `wrap`,
  `check`, `alarm`, and a job with `on_error: OnError::Continue`.
- [ranged_types.moon](ranged_types.moon): ranged types, `clamp`, and the checks range analysis
  removes, with the build report.
- [states.moon](states.moon): states and their parameters, `goto` and `done`, waiting with
  `wait(for: d)` and `wait_until(time: t)`, `goto S(a: x, ..)`, and `$clock::now()`.
- [restart_safety.moon](restart_safety.moon): what a restart runs again, `once` in a signature,
  `commit`, and what the compiler proves: nothing after a committed action, before the `goto`,
  can fail and make it happen twice. Its build report lists what the compiler trusts: the
  Luminary code, the runtime calls and each `@asm` block, with their effects.
- [phases.moon](phases.moon): a procedure in phases, as one state with an `enum` parameter that
  `match` takes apart, the shape of Luminary's restart tables.
- [requires.moon](requires.moon): a state's `requires`, `goto … else` for when the arguments don't
  meet it, and the three ways a plain `goto` is proven: by types, by range analysis, and by an
  `if` that tests the same thing.
- [abort.moon](abort.moon): `goto abort` and `goto restart`, the runtime's states: ending the
  program with an alarm, from a `goto … else`, and restarting on purpose.
- [exits.moon](exits.moon): a state's `exits`, `exit`, and `goto … then` with arms: a radar-lock
  wait with a timeout, called from two places, that waits and comes back to itself with its exits
  pending or exits from the wait's arm, and the build report's table of what each `goto … then`
  saves.
- [jobs.moon](jobs.moon): several jobs at different priorities, started from `main` with
  `$core::start`, each ending with `done`; yields and waits between them, a module-level `var`
  with one writer, a record with a first value, `on_error: OnError::Continue`, and the build
  report's erasable by job.
- [tasks.moon](tasks.moon): tasks, which the timer runs when they're due: a periodic one armed
  with `$core::arm` that counts into a module-level `var` and disarms itself, a one-shot one
  scheduled with `$task::schedule_at` that stores an `Option`, the order they run in, the two
  words a task's `var` can be, a `@budget` on a run, and the tasks' part of erasable.
- [dap.moon](dap.moon): T5 tasks, which T5RUPT runs every 10 cs beside the T3 timer list, as
  Luminary's DAP runs: a round of two, PAXIS and QRAXIS, run one a T5RUPT in the order they're
  declared, each armed with `$core::arm`, counting its runs and disarming itself, and what the
  load check counts for them.
- [programs.moon](programs.moon): programs, which jobs run together: P63 and P64 with a select
  between them, the engine as an output with one writer in each, and an abort into a `SAFE`
  program whose job shuts the engine down and selects `P00`; jobs of programs that never run
  together sharing erasable, and the build report's words by program.
- [load.moon](load.moon): is there time? A task's `@budget`, a job's `period:` and `deadline:`, a
  program's `load_limit` and `background`, the Rupt Lock, Night Watchman and select-storm
  checks, and the build report's load, response times and alarm margins, with why a response
  bound is far longer than the job's own work.
- [banks.moon](banks.moon): fixed memory: how the compiler places code in banks, far gotos and
  calls between them, the build report's words by bank, and erasable: states' workspaces
  overlaid, and what that saves.
- [erasable_banks.moon](erasable_banks.moon): switched erasable: jobs' workspaces moved to the
  banks E3 to E7 when unswitched erasable is full, and the build report's words by bank.
- [dsky.moon](dsky.moon): the DSKY's keys and display, through the runtime's pinball and the
  program's hooks: an alarm read with V05 N09 and cleared with a V21 load and RSET, `noun` and
  `load` for a program noun, `verb` for an extended verb, `change_program` selecting P63 on V37,
  P63's job asking the crew with `$dsky::flash` and showing the answer with
  `$dsky::display` once the crew presses PRO, and the `keys:`, `expect-dsky:`, `expect-lamps:`
  and `expect-lights:` test headers.
- [landing_radar.moon](landing_radar.moon): the landing radar through `$lr`: the antenna moved
  to position 2 and read back, a request, the 12 cs wait for RADARUPT's reading, the range turned
  into altitude and the sink rate from velocity beam X, and asking again when a reading is None;
  flown against the harness's flat Moon (`// world:`).
- [testing.moon](testing.moon): how a program test ends: `goto $tests::pass` and
  `goto $tests::fail(code: n)`, which the run reports, and what `// expect:` lines add.
- [time_to_ground.moon](time_to_ground.moon): example 16.1 of the design, all of the above
  together: time to the ground, the descent phase, and a bounded loop.
- [jets.moon](jets.moon): the RCS jets through `$rcs`: `fire` with a `Torque` an axis, Luminary's jet
  selection, `off`, the jets as an output with one writer, and what a restart does to them.
- [trim.moon](trim.moon): the DPS's trim gimbal through `$dps::trim` (a `Drive` an axis, channel 12
  bits 9-12): the DAP counts its pitch and roll firings over a 2 s window and drives the gimbal
  toward the side they fired on, for a time that falls with the thrust, until the thrust passes
  through an offset CoG; `trim-pitch` and `trim-roll` in `expect-world:` check where the gimbal
  ends, and `jet-time` that the jets fire less than without it. What the trim costs the DAP.
- [fdai.moon](fdai.moon): the FDAI's attitude error needles through `$fdai::show`, as
  Luminary's NEEDLER drives them: an error in body axes each DAP cycle, limited to ±42 deg, the
  needles as an output with one writer, and `needles` in `expect-world:`, which checks what they
  show against the world's attitude.
- [p66.moon](p66.moon): a first P66 after Luminary's RODCOMP beside servicer.moon's navigation:
  both programs list SERVICER, which navigates every 2 s from the pad state vector, the PIPAs and
  the landing radar, and LRREAD, which reads the radar, so a select goes on navigating through
  the handover. P64 hands over on a ROD click in ATT HOLD, and every second ROD moves the
  commanded rate by the clicks, brings SERVICER's vertical rate up to date from the PIPA, and
  commands the throttle, all through the stdlib's `$lm`, `$pipa` and `$dps::set_thrust`.
  SERVICER, P64's GUILD and ROD run above the DSKY job, so the load check bounds each within its
  period while keys wait behind them; the crew sees noun 60 with V06 N60 or N63 through the
  `noun` hook; V37 selects P64 or P66, at most once each 30 s after any select (one keyed
  sooner waits). Flown in the harness's world, outside the rope, from low gate (500 ft,
  pad-loaded) to touchdown, with the crew's switches as `// input:` lines, the keys as
  `// keys:`, and `// expect-world:` checking when and how hard the LM touched down
  (`touchdown`, `touchdown-rate`, `touchdown-horizontal`), that it is at rest on the ground
  at the end, and the rope's position and velocity against the world's. It quotes its memory
  and load reports. Both
  programs list the DAP, a T5 task that reads the CDUs (`$imu::task_cdus`), works out the
  attitude error and rate in body axes, and fires whole 100 ms cycles of yaw, U and V jets by a
  phase-plane law, holding the attitude guidance commands: `holds` and
  `jet-time` in `expect-world:` check the attitude and the RCS it used. With the RHC out of
  detent (`$lm::rhc_out`, `$lm::rhc`) it holds the stick's rate instead, which `turns` checks,
  and it fires only the jets the isolation valves leave (`$rcs::open`, `$rcs::fire_axes`), which
  `isolated-requests` checks with a valve closed. It trims the descent engine's gimbal (the GTS)
  from how the jets fire: the DAP counts its U and V firings, and LRREAD drives the gimbal toward
  the side they net to once a second, which `trim-pitch` and `trim-roll` check. A `downlist` block
  sends the DAP's words, each a word of a slot: the attitude it holds (CDUXD, CDUYD, CDUZD)
  and the body rates (OMEGAP, OMEGAQ, OMEGAR), two of them through a stub the compiler writes.
  LRREAD reads each radar beam through a state with exits, `read_beam`, whose arms of `goto …
  then` handle a range and a velocity apart, the range's passing a parameter on with `..`;
  ROD's rodcomp `requires` the mass above the dry mass, and the `else` of each pass's goto
  aborts to P71 (`goto abort`) once the propellant is gone; the DAP's tasks share an enum,
  `Mode`. The header lists the features P66 has no use for, and why.
  It is the flight program alone, with no test code in its rope; its test is
  [p66.test.moon](p66.test.moon), the test side that `--test` builds in (docs/testing.md).
- [servicer.moon](servicer.moon): SERVICER's navigation on vectors, after Luminary's: the pad
  load's state vector turned into stable-member axes with REFSMMAT, the PIPAs read every 2 s
  and compensated for their bias and scale factor (1/PIPA), average-G integration with the
  Moon's gravity, in `dp` vectors, and the landing radar's altitude and velocity readings
  (`$lr`, turned to stable-member axes with `$att::smnb`) weighted in and tested for
  reasonableness as POSUPDAT and VELUPDAT do; a second job, LRREAD, reads the radar. The pad
  state vector is 1200 ft high and 3 m/s off; flown for a minute in a world with a round Moon
  and PIPA errors, with `// expect-world: position … velocity … at …` checking that the radar
  brought the rope's estimate to the world's truth, and `// max-time:` for the longer run.
- [descent.moon](descent.moon): a lunar descent from PDI to P66, with a law simpler than
  Luminary's quartic: an explicit one aimed at high gate, then at low gate, under P63, and at a
  point 30 m over the site under P64, in a GUIDE job of its own every 4 s beside SERVICER's
  navigation and the DAP, whose pass is five T5 tasks of one round, a slice every 2 cs, so that no
  T5RUPT run holds interrupts off for more than about 11 ms. Ignition at 11 %, the throttle-up to
  FTP 26 s later, the throttle-down once guidance asks for less than 62 %; each pass an attitude
  command to the DAP (the gimbal angles that put body X along the thrust) and a thrust to
  `$dps::set_thrust`, and noun 63, then noun 64, on the DSKY. Three programs share the jobs: P63
  and P64 both list GUIDE, so the select at low gate leaves it running, and P66 lists ROD
  (p66.moon's rate of descent) instead, so the select at the handover ends GUIDE and starts ROD. A
  `downlist` block puts the state vector, the site, the mass, the time to go and the attitude the
  DAP holds, a CDU a word, in the LM descent list's slots. Its test,
  [descent.test.moon](descent.test.moon), flies 771 s from 15 km in the world's central gravity
  and checks with `// expect-world:` the handover: the LM's altitude, its rate near -1 m/s and
  its horizontal speed under 1 m/s, and that the rope's velocity is the world's, at a time the
  rope reports (`at TESTW6 cs from 760 s`), and its position within 6 m of the world's, in
  metres from the site (`from`). SERVICER times each PIPA read to a 32nd of a cs with
  `$pipa::read`'s `past`.
