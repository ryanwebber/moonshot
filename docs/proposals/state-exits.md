# Proposal: states that exit, and arms that say where to go next

Status: **approved by Ryan on 27 Dec 2026, 21:28; being built.** Agreed in discussion on
27 Dec 2026 (t:investigate-moonshot-repo-language-desig):

- named exits (option C below), kept separate from `requires … else`;
- full code in arms, with no `commit`, and every path ending in `goto`, `done`, `abort` or
  `restart`;
- `requires` and `exits` in either order;
- waits become states: `after` and `at` go;
- tests end in `$tests::pass` or `$tests::fail`;
- `on_error` handlers (F) are to be discussed once this is built;
- exits are declared only as a list, with no `exits SomeEnum` form (section 3.1);
- headers stay easy to write across many lines (section 3.2).

It builds on docs/proposals/restart-model.md (a state is its parameters; `once` and `commit`)
and on restart model part 3 (`requires` on states, `goto … else`).

- **Part 1, built** (t:state-exits-1-abort-restart): section 7, `goto abort` and `goto restart`
  (section 14, step 1). Semantics 6.6 describes them, E0815 is new, and examples/abort.moon shows
  them. Until phase 4, an abort ends at the test runtime's `EXIT`, with no `safe:` sub or P00
  yet (docs/implementation-plan.md, phase 4).
- **Part 2, built** (t:state-exits-2-exits-then): sections 3–6 and 13, `exits`, `exit`,
  `goto … then` and arms (section 14, step 2). Semantics 6.7 describes them, E0420–E0426 are
  new, examples/exits.moon shows the radar-lock wait, and `moonshot report` lists each state's
  return area and what each `goto … then` saves. `after` and `at` stayed until part 3.
- **Part 3, built** (t:state-exits-3-waits-as): section 8, waits as states (section 14, step 3).
  `wait` and `wait_until` are states in the compiler's `<stdlib>/waits.moon`, added to a program
  when a `goto` names one; every `after` and `at` in examples/, tests/ and semantics.md moved
  over, the wake time left the target's save, and `after`/`at` are E0816, which points at the
  new form. E0815 (a runtime state can't wait) went with them. Semantics 7 describes it,
  examples/states.moon shows both, and `moonshot report` gives the erasable total. Also in part
  3: an `exit` in an arm is its home's exit (the state it's written in), so an arm can exit
  without going back first; E0422 stays for an exit that state doesn't declare.
- **Part 4, built** (t:state-exits-4-test-pass): section 9, `goto $tests::pass` and
  `goto $tests::fail(code: n)`. No new codes: a bad code is E0208 or E0504, and a `then` after
  any state without exits (these, `abort`, `restart`) is now E0420 where it was dropped. A
  program test with no header must end in `$tests::pass`; `moonshot run` reports the ending and
  fails on `$tests::fail`. `goto S;` is `goto S()` for any state (semantics 6.2).
  Semantics 6.6 and docs/testing.md describe it, examples/testing.moon shows it, and the tests
  that set a test word only to flag a failure (goto_waits, wait_rearmed, wake_kept) use it.

## 1. Why

`goto S(…) after d` covers waiting for a time. But a procedure needs more than that. It waits for
something and then goes one of several ways:
- the radar locks, or it doesn't within 5 s;
- the crew answers PRO or V34 (Luminary's V50 / V06 dialogue, semantics 9.4, still open);
- a burn finishes, or a check fails along the way.

Today each of these is written out by hand in every program, as a self-`goto … after` with a
deadline parameter and an `if`. None of it can go in a library, because a state can only go to
states it names, and a library state can't know the caller's.

This proposal lets a state declare its **exits**, the ways it can end. Each `goto` to it says
what happens on each one. Library states become possible, and waiting stops being syntax: it's
a library state too.

## 2. The model in one paragraph

A state may declare named exits, each with typed values. It ends by taking one of them:
`exit locked(alt: h)`. A `goto` to such a state must say, in a `then { … }` block, what happens
on each exit. The compiler checks that every exit is handled. An arm is code that runs **after**
the target exits, as a state of its own: it sees the exit's values and the caller values it
mentions, which are taken when the `goto` ran and saved with the target. It can't `commit`, and
every path through it ends in `goto`, `done`, `abort` or `restart`. A restart in an arm runs the
arm again.

## 3. Declaring exits (built)

```moonshot
state await_lock(until: time) exits {
    locked(alt: Altitude),
    timed_out,
} {
    if $radar::locked() {
        exit locked(alt: $radar::altitude());
    }
    if $clock::now() >= until {
        exit timed_out;
    }
    goto wait(for: 10cs) then goto await_lock(..);
}
```

- `exits { … }` and `requires { … }` (part 3) both go between the parameters and the body, in either
  order.
- Each exit has a name and, optionally, typed values: `locked(alt: Altitude)`, `timed_out`.
- **`exit name(values)` ends the state**, like `goto` and `done`. It's allowed only in a state
  that declares that exit, and its values are type-checked like a `goto`'s arguments.
- An exit is a save like any `goto`. Nothing can fail between a `commit` and an `exit`
  (E0412 applies to it as to `goto`).
- A state with exits can still `goto` itself or other states. The exits stay pending, and
  whoever finally takes one hands control back (section 6).

### 3.1 Exits are the sum type: no `exits SomeEnum`

A list of exits already is an enum: one case per exit, each carrying its own values, matched
exhaustively by the arms. Two other forms were considered.

- **One exit carrying an enum** works under the rules above, but the caller writes an arm and
  then a `match` on its value, two levels for one choice:

  ```moonshot
  state confirm(verb: Verb, noun: Noun) exits { answered(a: Answer) } { … }   // don't
  goto confirm(…) then { answered(a) => { match a { Answer::Proceed => …, … } } }
  ```

- **`exits Answer`**, which takes the exits from an enum's variants, would let several states
  share one set of exits and let a caller hold an answer as a value. But it's a second way to
  write the same thing, and no state planned so far needs it. A caller that wants the answer as
  a value says so: `proceed => { goto log(answer: Answer::Proceed); }`.

**Recommendation:** exits are declared only as a list, and the docs and examples use the
list. One exit carrying an enum isn't an error, because an exit carrying a mode it hands on is
legitimate, but the examples don't do it. Revisit `exits Answer` if real library states end up
repeating the same lists.

### 3.2 Long headers stay easy to write

A state's header now has parameters, `requires` and `exits`, and may gain more later (F). It
must read well across many lines. The house style puts each closing bracket on the line of
whatever follows it, as with `} else {`:

```moonshot
state descent(
    alt: Altitude,
    rate: Rate,
    phase: Phase,
) requires {
    rate_is_negative(rate: rate),
    alt > 0m,
} exits {
    landed,
    aborted(code: AlarmCode),
} {
    …
}
```

- Every header clause is a keyword and a braced, comma-separated list: `requires { … }`,
  `exits { … }`. Braces are always required, even for one item (`requires { x > 0 }`), so
  there is one way to write it and the parser never has to guess where a condition ends and the
  body begins. A state has at most one of each clause (approved by Ryan, 27 Dec, 21:42).
- Every list (parameters, requires, exits, exit values, goto arguments, arms) takes a trailing
  comma.
- All the conditions in `requires { … }` must hold (part 3). Each is proven or checked on its
  own.
- Newlines carry no meaning anywhere in the header, so other layouts parse too; the examples and
  docs use this one once a header doesn't fit one line. The same goes for `} else {` and
  `} then {` after a `goto`.
- A program test parses this layout, so the grammar can't quietly lose it.
- If headers still get unwieldy, a better syntax is future work, not part of this proposal.

## 4. Entering a state that has exits (built)

```moonshot
goto await_lock(until: $clock::now() + 5s) then {
    locked(alt) => {
        goto descent(alt: alt, rate: r, phase: Phase::Brake);
    }
    timed_out => {
        alarm(ALM_NO_LOCK);
        goto hold(alt: a);
    }
}
```

- `then { … }` is required when the target declares exits, and an error when it doesn't.
- Arms are exhaustive, like a `match`: each exit is handled exactly once. `_` binds a value you
  don't need, and `name(..)` ignores all of them.
- **Short form.** When the target has a single exit that carries no values, `then goto X(…);`
  stands for the one arm: `goto wait(for: 10cs) then goto tick(..);`.
- Read in order: `else` (if any) comes first, then `then`; the arms come after the `goto` and run after it, once the target exits.

### 4.1 With `requires … else`

Both can be written. They run at different times:

```moonshot
goto await_lock(until: $clock::now() + t) else {
    goto abort(alarm: ALM_BAD_TIMEOUT);       // refused: runs now, in this state
} then {
    locked(alt) => { goto descent(alt: alt, rate: r, phase: Phase::Brake); }
    timed_out   => { goto abort(alarm: ALM_NO_LOCK); }
}
```

- **`else` is caller code that runs now.** The target refused entry, so nothing was saved and the
  caller is still running.
- **`then` arms run later.** The target ran, maybe for a long time and through restarts, and then
  exited.

Part 3's rules for `else` are unchanged.

## 5. Arms (built)

An arm is code that runs after the target exits. The compiler makes each arm a **state of its
own, with no name**, written where it's used. Its rules follow from that:

1. **What it sees.** It sees the exit's values (`alt`), and the caller's parameters, `let`s and
   `var`s that it mentions (`r`, `a`). Those caller values are **taken when the `goto` runs**
   and saved with the target. A `var` the caller would have changed later doesn't matter: the
   `goto` ended the caller.
2. **`..` in an arm** means the caller's values: in a `goto tick(runs: runs + 1, ..)` written in
   `tick`, the `..` fills the rest of `tick`'s parameters from the values taken at the goto.
3. **How it ends.** Every path ends in `goto`, `done`, `abort(…)` or `restart(…)` (section 7).
   It can't fall through, because there's nothing after it to fall into.
4. **No `commit`.** An arm may call repeatable subs, and its `let`s, `var`s and loops work as
   anywhere else. Something that must happen once belongs in a named state, where the
   reader sees it.
5. **On restart.** A restart while an arm runs runs the arm again from its start, with the same
   exit values and saved caller values. With no `commit` in it, that's always safe.
6. **Nesting.** An arm may itself `goto X(…) then { … }`. Section 6 says what that saves.
7. **Exiting.** An `exit` in an arm is an exit of the state it's written in, its home: the arm
   keeps the home's pending return, as one that goes back with `..` does, and the exit takes it
   (built in part 3; until then it was E0422).

The build report lists, for each `goto … then`, the caller values it saves and their words of
erasable memory. Mentioning a caller value in an arm costs memory, and the report is where
that shows.

**Diagnostics name arms by place:** `descent.then.locked` (the state, `then`, the exit), in
errors, restart traces, `restart-at:` lines and the DSKY's restart display.

## 6. What's saved, and why it's bounded (built)

- **A `goto … then` saves a return.** Along with the target's arguments, it saves which call site
  it came from (one word) and the caller values that site's arms use.
- **`exit locked(alt: h)` hands control back.** It saves the arm's state: the exit values plus the
  saved caller values, and makes the arm current, in one journaled save like any `goto`. The
  return is used up. There's no stack, because an arm always ends in a `goto`, `done`, `abort`
  or `restart`, never back into the target.
- **A state with exits can hand them on.** If `await_lock` does `goto wait(…) then goto
  await_lock(..)`, its own return is among the caller values that arm uses, so it's saved with
  `wait` and comes back unchanged.
- **Bounded memory.** The compiler sees the whole program, so it sizes each state's return area to
  the largest set any call site needs. **A cycle is an error:** a state that, through arms that
  take exits, is called with `then` from inside itself would need unbounded memory (E0425).
  A target re-entered from its own arms with `..`, like `await_lock` above, doesn't grow
  anything: the same return goes round.

As built, after part 3 (t:arm-captures-read-place-erasable): there's no return area. A
`goto … then` saves only the site word; the arms read what they capture, and the return they
hand on, in place, from the caller's workspace (MIR's `Body.in_place`). Nothing writes it while
the target runs: a state is written only by its own body or a save into it, entering it again
with a `then` would be a cycle (E0425), and entering it with a plain `goto` drops the returns
that would have read it. The one save that can write it before the arm reads it is the arm's
own `goto` back into its caller, and that copies an argument that reads another of the target's
parameters to a staging word first, as a self-`goto` does (tests/programs/restart/arm_swaps.moon).
The exit still saves its values into the arm's parameters. The argument assumes one job:
phase 4, with several, should check it again.

How it's built:
- **Lowering.** Each call site's arms are states the compiler generates, and `exit k(…)` is a
  `goto` to the arm that the saved call site selects (a jump table on the site word).
- **Alternative.** Copy the target once per call site, so no site word is saved: more fixed
  memory, less erasable. The compiler could choose per state. Start with the jump table.

## 7. Abort and restart are states (built)

```moonshot
goto abort(alarm: ALM_NO_LOCK);      // the program's safe: sub, then P00, with the alarm on PROG
goto restart(alarm: ALM_SENSOR_HUNG); // a deliberate software restart (BAILOUT); user codes only, like alarm()
```

- **They come from the runtime library** and are always in scope, like `$clock::now()`. Every
  way out of a state is then a `goto` (to a state, an arm, `abort` or `restart`), `exit` or `done`,
  with no new keywords.
- **`abort` is always safe after a `commit`.** Nothing restarts, so nothing can fire twice.
  `restart` after a `commit` is E0412, since the restart would run the commit again.
- **`alarm(code)` stays a call.** It records a code and the state carries on. `check` stays too:
  both are expressions inside a state, not ways out of one.
- **A failed check under the `abort` policy** behaves as if it did `goto abort(alarm: code)`.
  This changes nothing at runtime, but it gives the docs one story.

## 8. Waits are states: `after` and `at` go (built)

```moonshot
state wait(for: duration) exits { elapsed }      // built in
state wait_until(time: time) exits { reached }   // built in

goto wait(for: 50ms) then goto settle(samples: samples + 1);
goto wait_until(time: tick_at) then goto countdown(remaining: remaining - 1, tick_at: tick_at + 1s);
```

- **The two are built into the runtime library** and lower to what `after` and `at` lower to
  today: a Waitlist wake task, then `JOBSLEEP` (semantics 7).
- **`wait(for: d)` saves its deadline, not `d`.** The goto works out `now + d` (wrapping, so it
  can't fail) and saves that, so a restart while waiting re-arms the wait for the time that's
  left. It doesn't start the timer again. `wait_until` takes a `time` and is checked, as `at` is.
- **The restart behaviour doesn't change.** A restart during the wait waits out the rest; a
  restart after waking runs the arm without waiting again.
- **What it fixes.** Today the wake time is saved with the target's arguments, which is how a
  self-goto could read a parameter it was changing (wake_kept.moon, the copying fix in part 2).
  Now the wake time is just `wait`'s argument.
- **What it costs.** Nothing at runtime: the arm's saved caller values are the words the target's
  arguments use today. In the source, `then goto` is longer than `after`.
- **Steady cadence** uses `wait_until(time: due)` with `due + period` handed on, as now. A
  `wait(for:)` loop drifts by the body's run time.

As built: `wait`'s parameter is `deadline: time`, and `for:` is the name a `goto` gives it, with
`$clock::now() + d` as its value. "Nothing at runtime" didn't hold for erasable memory: the
values an arm reads are saved in the wait's return area, then copied into the arm's parameters
by the exit, so a program that waits uses more words than it did (states.moon 24 to 49, ex16_2
16 to 24; exits.moon, which already waited in a state, stays at 56). Letting the arm read its
captures from the target's return area, with no copy at the exit, would win that back. An arm
also knows a captured value only by its type, so a check range analysis removed before the wait
can come back in the arm (ex16_2's `remaining - 1`). Both are gone now (t:arm-captures-read-place-erasable):
the arms read what they capture in place, with no return area and no copy (section 6), so
states.moon is at 28 words and ex16_2 at 15, and range analysis starts an arm with what the
caller knew at its `goto`s, so `remaining - 1` has no check again.

## 9. Tests end in a state (built)

```moonshot
goto $tests::pass;
goto $tests::fail(code: 2);     // e.g. wake_kept.moon's "woke late", instead of a slot and an expect: line
```

- `$tests::pass` ends the program like `done`, and the harness reports it.
- `$tests::fail(code:)` ends it as failed, with the code in the run output. A program test fails
  on it whatever its `expect:` lines say.
- `$tests::set_raw` and `expect:` lines stay, for values the test checks from outside.
- The harness lines (`restart-at:`, `expect-error:`, `expect-alarm:`, `on-error:`) stay comments,
  because they tell the harness what to do to the program, which states can't.
- A program test that ends in `done` stays valid: that's a pass if its `expect:` lines hold.

## 10. What a library can now offer

```moonshot
// sketches; the real ones come with the phases that build their hardware
state wait(for: duration) exits { elapsed }
state wait_until(time: time) exits { reached }
state $dsky::confirm(verb: Verb, noun: Noun) exits { proceed, terminate }      // V50/V06, phase 7
state $dsky::enter(noun: Noun) exits { entered(value: int), terminated }
state $job::await(event: Event, until: time) exits { signalled, timed_out }    // phase 4
state $radar::await_lock(until: time) exits { locked(alt: Altitude), timed_out }
```

- That covers semantics 9.4's crew dialogue, and phase 4 needs no waiting keyword.
- A library state is just a state with exits, so programs write their own the same way.

**Not covered:** a library state that takes the condition to wait for. There are no function
values, so one `poll(until: f)` can't serve every condition. Each condition gets its own small
state.

## 11. What this trims

- **`after` and `at`** (section 8), with the wake-time copying in the save.
- **Waiting keywords for phase 4** are never added: `$job::await` is a state.
- **Crew-dialogue builtins** planned in semantics 9.4 become `$dsky` states.
- **Kept:**
  - `done`, the one way to end with nothing next;
  - `alarm` and `check`, which stay expressions inside a state;
  - phases (semantics 6.3), which keep a long procedure's restart points inside one state.

## 12. Options considered

- **A. State values as arguments** (`then: state`): data can only flow in, and inside the
  library a `goto then` doesn't name its target.
- **B. State values with holes** (`locked: descent(alt: _, …)`): data flows out, but long argument
  lists with holes read badly. C does the same with names.
- **D. A state that returns (async/await)**: `let alt = await await_lock(…)`. Code after it spans
  a restart, so its locals would be saved without the reader seeing it. That's what removing
  `yield` fixed.
- **E. Compile-time state parameters**: this is how C can be built (section 6), not syntax of its
  own.
- **F. Error handlers on a state**, `state descent(…) on_error(code) => hold(alt: alt) { … }`:
  where the program is decides how a failed check recovers, with the job's policy as the fallback.
  It fits the arm machinery. **To be discussed once exits are built**, alongside phase 4's
  `on_error`, so there's one way to do it.

## 13. New diagnostics (built)

| Code | Rule |
|---|---|
| E0420 | `goto` to a state with exits has no `then` (or a `then` where the target has none) |
| E0421 | `then` arms aren't exhaustive, handle an exit twice, or name one the target doesn't have |
| E0422 | `exit` in a state that doesn't declare it, or its values don't match |
| E0423 | a path through an arm doesn't end in `goto`, `done`, `abort` or `restart` |
| E0424 | `commit` in an arm |
| E0425 | a cycle of `goto … then` through exits: unbounded saved returns |
| E0426 | `then goto X(…);` where the target has more than one exit, or its exit has values |

`after` and `at` get a removal error that points at `wait` and `wait_until`, like the retired
`[values]`: E0816 (built).

## 14. Order of work

After restart model part 3 (`requires`, `goto … else`) merges:
1. **`abort` and `restart` as runtime states** (section 7). This is small, and part 3's `else`
   blocks want it.
2. **Exits, `exit`, `goto … then` and arms** (sections 3–6, 13), with:
   - an example in examples/ (a radar-lock wait with a timeout);
   - restart programs under tests/programs/restart/ with an exit, an arm and a nested `then`, so
     the sweep covers arms;
   - the build report's saved-value table.
3. **Waits as states** (section 8):
   - `wait` and `wait_until`;
   - every `after` and `at` in examples/, tests/ and the docs moved over;
   - the wake time taken out of the save;
   - the removal error.
4. **`$tests::pass` and `$tests::fail`** (section 9), with the harness change and the tests
   that write flag slots moved over.
5. **semantics.md**: sections 6, 7, 9.4 and 10 rewritten on top of this.
