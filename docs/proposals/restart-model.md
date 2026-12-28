# Proposal: a restart model you can read

Status: **approved** by Ryan on 27 Dec 2026, and **fully built**, in three parts.
Since then, `goto … after` and `at` have gone: a wait is a state, `goto wait(for: d) then goto
S(…)` or `wait_until(time: t)` (docs/proposals/state-exits.md, 8; E0816). This proposal keeps
the old forms as they were agreed.
- **Part 1, built** (t:restart-model-1-states-as): sections 2, 3, 7 and 9 without `once` and
  `commit`. A state is its parameters, `goto … after/at` and `goto S(a: x, ..)`, one restart point
  per state, and "commit" renamed "save". semantics.md 6, 7 and 16 describe it, 9.4 is marked
  open, and examples/states.moon shows it.
- **Part 2, built** (t:restart-model-2-once-signatures): `once` in signatures and the `commit`
  keyword (sections 4 and 5). E0410-E0413, W0004 and W0005 replace E0402-E0404; semantics 6.4
  describes it, runtime/interface.moon declares effects in signatures, and
  examples/restart_safety.moon (section 6.1) and phases.moon (3.2) show it.
- **Part 3, built** (t:restart-model-3-requires-states), added after approval: a state's
  `requires { … }` and `goto S(…) else { … }`. E0810-E0814, W0006 and W0007; semantics 6.5 describes
  it, and examples/requires.moon shows it.

What part 1 settled that this proposal left open:
- **`after d` wraps.** `goto S(…) after d` is `at $clock::now() + d` with the sum wrapping, as the
  mission clock does (every 2^28 cs, about 31 days), so it can't fail, even after a `once` call.
  `at t + d` written out is checked as usual.
- **A save reads only what the old state staged.** In a `goto` of a state to itself, an argument
  that reads another parameter, or a wake time that reads a parameter the `goto` changes, is
  copied into a word of its own first, so a save the restart path runs again reads the same
  values (tests/programs/restart/wake_kept.moon caught the wake case).
- **A `goto` with no wait into a state that has one** saves the wake as zero, a time long past.

What part 2 settled:
- **Section 5's check runs after range analysis**, so section 3.2's `left - 1` can come after the
  `commit`. Range analysis keeps one interval per value, so it learns `left >= 1` from
  `if left <= 0 { goto … }`, not from `left == 0`: section 3.2 tests `left <= 0`.
- **An unknown, repeated or written-out `repeatable` effect is E0413.** E0412 names the nearest
  failure after the action (the first in the source among those as many branches away), once
  per failure.

What part 3 settled:
- **The `else` must leave the state by `goto` or `done` on every path (E0812).** The design said
  "or an alarm", but `alarm(…)` records and goes on (semantics 10.1), so an `else` ending in one
  would fall into the code after the `goto`.
- **`requires { a, b }` is one braced list** (Ryan, 27 Dec), each condition proven or checked
  on its own; a bare `requires a` or a second clause is E0814.
- **`main` can't have a `requires` (E0109):** the program starts in it with no `goto` to check.
- **An `else` into a state with no `requires` is E0813**, rather than a warning, since nothing
  could ever run it.
- **The check comes after range analysis**, like section 5's: a plain `goto` whose fail edge range
  analysis can't remove is E0811, so a proven check costs nothing and E0412 never sees an
  unchecked one.

It replaces semantics 6 (states, values and restarts), 6.4 (effects), 7 (`yield`) and 9.4 (crew
dialogue), and the examples in 16 that use them.

Agreed in discussion on 27 Dec 2026 (t:investigate-moonshot-repo-language-desig).

## 1. Why

The phase 3 semantics are sound, but you can't see them in the code. To tell whether a state is
restart-safe, a reader has to know:

- which functions are `once`, which nothing at the call shows;
- where a restart goes back to: the state's entry, or whichever `yield` the job passed last;
- which locals the compiler quietly promoted to values because they live across a `yield`;
- what a *checkpoint* is, which is an implementation word;
- which expressions can fail, and so why `goto burn(cycles: left - 1)` after the jets is an error
  while the same subtraction one line up is fine.

The aim is the one Rust's borrow checker meets: **the syntax states what the code means to do, and
the compiler proves it's safe.** A reader reasons from the syntax and never needs a model of the
analysis.

## 2. The model

> **A state is its parameters. A restart runs the state the job is in again, from the top, with the
> arguments it was given.**

That's all a reader needs to know about restarts. The rest follows from it:

- What survives a restart is exactly the state's parameter list. Nothing else is kept.
- The only way to move on is `goto` (or `done`). A `goto` saves the new state and its arguments,
  all at once: a restart sees either the old state or the new one, never a mix.
- An action that must not happen twice is called with `commit`. The compiler proves that a restart
  can't repeat it.

## 3. States

```moonshot
state countdown (remaining: int, tick_at: time) {
    …
}
```

- **A state has parameters and a body.** There's no `[values]` header and there are no
  initialisers. A state that takes nothing is `state main () { … }`.
- **Parameters are read-only in the body.** They're the state's memory, and they change only by
  `goto`. Locals (`let`, `var`) are scratch: they last one run of the body and are rebuilt after a
  restart.
- **The body runs top to bottom and ends every path in `goto`, `done` or `$program::change`.** A
  path that falls off the end is an error, as now.
- **A state's writes to `shared` data are saved with its `goto`** (semantics 8.3), so a restart
  throws away a half-run body's writes along with everything else.

### 3.1 Moving on: `goto`

| Form | Meaning |
|---|---|
| `goto S(a: x, b: y)` | Save `S` and its arguments, then run `S`. |
| `goto S(a: x, ..)` | The same, with every argument not named unchanged. Only for a `goto` to the same state. |
| `goto S(…) after d` | Save, then wait `d`, then run `S`. Sugar for `at $clock::now() + d`. |
| `goto S(…) at t` | Save, then wait until the mission time `t`, then run `S`. |
| `done` | End the job. |

- **The arguments are worked out first, in the old state.** That can fail. If it does, a restart
  runs the old state again, and nothing has been saved.
- **A wait is part of the `goto`.** The wake time is saved with the arguments. A restart while the
  job waits re-arms the same wait: a timer doesn't start from zero. A restart after the job wakes
  runs `S` from the top, without waiting again.
- **Repeating is a `goto` to the same state.** There's no separate loop-with-a-wait construct. A
  cycle that runs for ever, a counted sequence and a guidance loop are all a self-`goto`:

  ```moonshot
  state countdown (remaining: int, tick_at: time) {
      display_value = remaining;
      if remaining <= 0 {
          done;
      }
      goto countdown(remaining: remaining - 1, tick_at: tick_at + 1s) at tick_at;
  }
  ```

  Passing `tick_at + 1s` gives a fixed one-second cadence that restarts don't stretch.

- **Loops inside a body are still allowed** (`for`, `while … bound N`), but they can't wait. Waiting
  is always between runs of a state.

### 3.2 Procedures in phases

A procedure with several stages is one state with a phase parameter, or several states. `match`
must be exhaustive, so the compiler checks that every phase is handled. This is the shape of
Luminary's own restart tables, where a job's progress is a phase number in its restart group.

```moonshot
enum Phase { Ullage, Ignite, Thrust, Shutdown }

state descent_burn (phase: Phase, left: int, lit: time, impulse: int) {
    match phase {
        Phase::Ullage => {
            set_ullage(on: true);                         // a discrete: repeatable
            goto descent_burn(phase: Phase::Ignite, ..) after 1s;
        }
        Phase::Ignite => {
            set_engine(on: true);
            set_ullage(on: false);
            goto descent_burn(phase: Phase::Thrust, lit: $clock::now(), ..);
        }
        Phase::Thrust => {
            if left <= 0 {
                goto descent_burn(phase: Phase::Shutdown, ..);
            }
            let pulses = trim_pulses(left: left);
            let next_impulse = impulse + 3;
            commit fire_trim(pulses: pulses);
            goto descent_burn(phase: Phase::Thrust, left: left - 1, impulse: next_impulse, ..)
                after 50cs;
        }
        Phase::Shutdown => {
            set_engine(on: false);
            done;
        }
    }
}
```

`left - 1` can come after the `commit`: `left >= 1` on that path, so range analysis proves it
can't fail. Had it been able to fail, the compiler would say so (section 5).

## 4. Effects and `commit`

### 4.1 Declaring an effect

An effect says what a call does outside the program's memory, judged by one question: **what if a
restart makes it happen twice?**

- **repeatable** (the default, never written): doing it again is harmless. Arithmetic, reads (the
  clock, a sensor's last sample) and writes of an absolute value (the throttle, a discrete, the
  display).
- **`once`**: doing it again does more, because it adds up or can't be undone. Gyro torquing
  pulses, CDU drive pulses, jet firings.

`once` is written in the signature, after the parameters and before the return type, as Swift
writes `async throws`:

```moonshot
sub fire_jets(pulses: int) once { … }
sub torque(axis: Axis, pulses: int) once -> int { … }
sub pulses_for(cycles: int) -> int { … }      // repeatable
```

- The effects are a list between `)` and `->`. Today `once` is the only effect. Later ones (say,
  `interp` for a sub that uses the interpreter) go in the same list, space-separated, in a fixed
  order.
- A runtime function declares its effect the same way in the runtime interface (semantics 18).
- A plain `@asm` is `once`. `@asm(effect: repeatable)` says it isn't.
- **A sub that commits must say `once`** (error E0411). A sub declared `once` that never commits is
  a warning (W0004): the declaration may be deliberate, but it's probably stale.

### 4.2 Calling: `commit`

**Calling a `once` function, or running a plain `@asm`, takes `commit`.** `commit` means *I am
committing to this critical action*. It's the call-site half of the declaration, as `unsafe { }`
is to `unsafe fn`:

```moonshot
commit fire_jets(pulses: n);

let sent = commit torque(axis: Axis::Y, pulses: n);   // the single form is an expression

commit {
    fire_jets(pulses: n);
    torque(axis: Axis::Z, pulses: m);
}
```

- **A `once` call without `commit` is an error** (E0410), and so is a plain `@asm` without it.
- **`commit` is needed inside `once` subs too**, like Rust 2024's `unsafe` blocks inside an
  `unsafe fn`. Every `once` action has `commit` where it happens:

  ```moonshot
  sub fire_jets(pulses: int) once {
      var n: int = pulses;
      commit {
          @asm CA (n);
          @asm TS (n);
      }
  }
  ```

- **`commit` on a repeatable call is a warning** (W0005, "`commit` isn't needed"), like Rust's
  `unused_unsafe`. That keeps the keyword meaningful.
- **A `commit { }` block is a statement with no value.** To get a value out, assign a `var` declared
  before it. Values of blocks are open (section 8).
- **A block can hold any statements**, including `if` and `match`. `commit` is permission, not
  protection: the check in section 5 applies to what's inside the block as much as to what follows it.
- A task can't `commit` (semantics 8.2). A task has no saved state, so nothing could stop a restart
  from repeating its action.

## 5. What the compiler proves

> **A `commit`ted action can't happen twice because of a failure in the program.**

A restart runs the state again from the top. So from a `commit`ted action to the state's `goto` or
`done`, **nothing may fail**: no check that can trip, no call that can fail. That covers:

- the code after the action, including the `goto`'s arguments;
- later statements in the same `commit` block, and the bodies of `once` subs it calls, up to their
  own action.

What can fail: a checked operation (overflow, divide by zero, a narrowing `as`, a `while` bound
running out with no `else`), `check`, `alarm` with abort, and a call to a sub that can fail. What
can't: moves, comparisons, branches, arithmetic that range analysis proves safe, and calls to subs
that can't fail.

The error speaks only of the code:

```
error[E0412]: `fire_jets` could fire twice
  --> burn.moon:9:5
   |
 9 |     commit fire_jets(pulses: pulses);
   |     -------------------------------- the jets fire here
10 |     goto burn(left: left - 1, total: next_total);
   |                     -------- this can overflow, and a restart would run `burn` again
   |                              from the top and fire them again
   |
   = help: work out `left - 1` before the `commit`
```

**What it can't promise.** A hardware restart (a power transient, a parity fail, the Night
Watchman) can land between the action and the save, and repeat the action. No language can prevent
that: an effect on the world can't be part of a save to erasable memory. The window is the few
instructions between the action and the save, and the timing analysis can report it. `once`
functions in the runtime still journal what they've sent, as Luminary's do.

The restart-loop protection (semantics 10.3) is unchanged: three restarts without a save escalate
to an abort.

## 6. The examples, rewritten

### 6.1 examples/restart_safety.moon

```moonshot
sub fire_jets(pulses: int) once {
    var n: int = pulses;
    commit {
        @asm CA (n);
        @asm TS (n);
    }
}

sub pulses_for(cycles: int) -> int {
    return cycles + 1;
}

state main () {
    goto burn(left: 3, total: 0);
}

// Three cycles of 4, 3 and 2 pulses. Everything that can fail comes before the jets fire.
state burn (left: int, total: int) {
    let pulses = pulses_for(cycles: left);
    let next_total = total + pulses;
    let remaining = left - 1;
    commit fire_jets(pulses: pulses);
    if remaining > 0 {
        goto burn(left: remaining, total: next_total);
    }
    goto coast(impulse: next_total, trim: 1);
}

// Two trim pulses, a cycle apart. A restart runs the trim it was on again, so each fires once.
state coast (impulse: int, trim: int) {
    if trim > 2 {
        $tests::exit_with(value: impulse);
        done;
    }
    let next_impulse = impulse + 1;
    let next_trim = trim + 1;
    commit fire_jets(pulses: 1);
    goto coast(impulse: next_impulse, trim: next_trim) after 2cs;
}
```

### 6.2 examples/states.moon

```moonshot
state main () {
    goto ullage(steps: 4);
}

// The ullage jets settle the propellant for a second before the engine lights.
state ullage (steps: int) {
    let lit = $clock::now() + 1s;
    goto burn(left: steps, lit: lit, delivered: 0) at lit;
}

// Each half-second step delivers 3 units of impulse.
state burn (left: int, lit: time, delivered: int) {
    if left == 0 {
        let burned = $clock::now() - lit;
        if burned < 2s or burned > 210cs {
            alarm(0o1);
        }
        goto shutdown(impulse: delivered);
    }
    goto burn(left: left - 1, delivered: delivered + 3, ..) after 50cs;
}

state shutdown (impulse: int) {
    $tests::exit_with(value: impulse);
    done;
}
```

### 6.3 16.5's P66 (the state, abridged)

```moonshot
@deadline(150ms)
state rod_hold (commanded: Cmd, clicks_seen: int) {
    let clicks = $lm::rod_clicks();
    let new_clicks = wrap(clicks - clicks_seen);
    let cmd = saturate((commanded + CLICK * new_clicks) as Cmd);
    …
    $lm::throttle(thrust: thrust);            // an absolute write: repeatable, no `commit`
    goto rod_hold(commanded: cmd, clicks_seen: clicks) after 100ms;
}
```

## 7. Underneath

The machinery is phase 3's, renamed and simplified.

- **"Commit" becomes "save" in the compiler, the runtime and the docs**, so that the word means only
  the critical action. The journaled `goto` (semantics 6.1 rule 4, 16.7) is unchanged: stage the
  arguments, save them under `INHINT` with the save-pending word, enter. The runtime's `COMMIT`
  becomes `SAVE`, and *commit-pending* becomes *save-pending*.
- **There's no staging of initialisers**, because there are none. The staging area holds the
  arguments.
- **`goto … at t` saves the wake time with the arguments.** The new state's phase starts by waiting
  until the saved time: today's `yield at` lowering, moved to a state's entry. A restart lands on
  that wait, so it re-arms with what's left.
- **Each state has one restart point**, its entry. Yield phases, the promotion pass (promote.rs) and
  the working copies of values go away. Writes to `shared` data still use working copies, saved
  with the `goto`.
- **`commit` adds no code.** It's a checked marker. The check in section 5 replaces E0402–E0404 with
  E0410–E0412 and becomes simpler: there's one point a restart can go back to, so it's a
  straight-line question of what lies between each action and the next save.
- **`..` copies the unchanged arguments.** In a self-`goto` they're already in place, so the
  compiler copies nothing for them.

## 8. Open, and left for later

Deferred by agreement; none of them changes the model:

1. **Bounding waiting loops.** A self-`goto` doesn't prove the procedure ends, as `while … bound N`
   with a `yield` did. A possible declaration: `state burn (left: int, …) decreases left`, checked
   by the compiler.
2. **Crew dialogue** (semantics 9.4). `match yield $dsky::flash(…)` waited for a key in the middle of
   a body. It needs a `goto` whose argument arrives later, for example
   `goto answered(key: wait $dsky::flash(verb: 99, noun: N62))`.
3. **Long computations.** The bare `yield;` saved progress and let higher-priority jobs run. Now a
   long computation is split into phases. The timing analysis still inserts priority checks inside
   long bodies (semantics 8.1).
4. **Values of `commit` blocks**, together with block expressions and if-as-expression.
5. **Computed values on entry.** Initialisers computed a value once per entry. Now the state that
   does the `goto` works it out, or the body does on each run.

## 9. What changes in the repo

| Area | Change |
|---|---|
| docs | semantics 6, 6.4, 7, 9.4, 16; ir.md; diagnostics.md (E0402–E0404 retired, E0410–E0412, W0004–W0005); architecture.md where it says commit |
| crates/syntax | grammar: no `[values]`, no `yield`; `goto … after/at`, `..`; `once` in signatures; `commit` call and block |
| crates/compiler | resolve and typeck: read-only parameters, `commit` rules; mir_build: no yield phases; promote.rs removed; analysis/effects.rs: the check in section 5; points.rs: one point per state; lower: the wait at state entry, the renames |
| runtime/ | `COMMIT` → `SAVE`, commit-pending → save-pending |
| tests | about 190 program tests and examples use the `[values]` header or `yield`, and need rewriting; the restart programs and the sweep keep their meaning |

Order of work, before phase 4 (jobs build on these constructs):

1. Update semantics.md and the other docs from this proposal.
2. The syntax and the checks: states with parameters only, `goto … after/at` and `..`, `once` and
   `commit`, with every test and example migrated in the same change, so the tree stays green.
3. The lowering: the wait at state entry, removing yield phases and promotion, the renames.
4. Run the full restart sweep (`MOONSHOT_SWEEP=full`).
