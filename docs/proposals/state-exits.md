# Proposal: states that exit, and arms that say where to go next

Status: **draft, for Ryan's review.** Agreed so far in discussion on 27 Dec 2026
(t:investigate-moonshot-repo-language-desig): named exits (option C below), kept separate from
`requires … else`, with full code allowed in arms, but no `commit` in them and every path
ending in `goto`, `done` or `abort`.

It builds on docs/proposals/restart-model.md (a state is its parameters; `once` and `commit`)
and on restart model part 3 (`requires` on states, `goto … else`).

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
what happens on each one. Library states become possible, and restart safety comes from the
rules already in place.

## 2. The model in one paragraph

A state may declare named exits, each with typed values. It ends by taking one of them:
`exit locked(alt: h)`. A `goto` to such a state must say, in a `then { … }` block, what happens
on each exit. The compiler checks that every exit is handled. An arm is code that runs **after**
the target exits, as a state of its own: it sees the exit's values and the caller values it
mentions, which are taken when the `goto` ran and saved with the target. It can't `commit`, and
every path through it ends in `goto`, `done` or `abort`. A restart in an arm runs the arm again.

## 3. Declaring exits

```moonshot
state await_lock(timeout: duration, until: time) exits {
    locked(alt: Altitude),
    timed_out,
} {
    if $radar::locked() {
        exit locked(alt: $radar::altitude());
    }
    if $clock::now() >= until {
        exit timed_out;
    }
    goto await_lock(..) after 10cs;
}
```

- `exits { … }` comes after the parameters and after `requires`, if there is one, and before
  the body.
- Each exit has a name and, optionally, typed values: `locked(alt: Altitude)`, `timed_out`.
- **`exit name(values)` ends the state**, like `goto` and `done`. It's allowed only in a state
  that declares that exit, and its values are type-checked like a `goto`'s arguments.
- An exit is a save like any `goto`. Nothing can fail between a `commit` and an `exit`
  (E0412 applies to it as to `goto`).
- A state with exits can still `goto` itself or other states. The exits stay pending, and
  whoever finally takes one hands control back (section 6).

## 4. Entering a state that has exits

```moonshot
goto await_lock(timeout: 5s, until: $clock::now() + 5s) then {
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
- Arms are exhaustive, like a `match`: each exit is handled exactly once. `_` binds a value
  you don't need, and `name(..)` ignores all of them.
- Read in order: the arms come after the `goto`, and they run after it, once the target exits.

### 4.1 With `requires … else`

Both can be written. They run at different times:

```moonshot
goto await_lock(timeout: t, until: $clock::now() + t) else {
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

## 5. Arms

An arm is code that runs after the target exits. The compiler makes each arm a **state of its own,
with no name**, written where it's used. Its rules follow from that:

1. **What it sees.** It sees the exit's values (`alt`), and the caller's parameters, `let`s and
   `var`s that it mentions (`r`, `a`). Those caller values are **taken when the `goto` runs**
   and saved with the target. A `var` the caller would have changed later doesn't matter: the
   `goto` ended the caller.
2. **How it ends.** Every path ends in `goto`, `done`, `abort(…)` or `restart(…)` (section 7).
   It can't fall through, because there's nothing after it to fall into.
3. **No `commit`.** An arm may call repeatable subs, and its `let`s, `var`s and loops work as
   anywhere else. Something that must happen once belongs in a named state, where the
   reader sees it.
4. **On restart.** A restart while an arm runs runs the arm again from its start, with the same
   exit values and saved caller values. With no `commit` in it, that's always safe.
5. **Nesting.** An arm may itself `goto X(…) then { … }`. Section 6 says what that saves.

The build report lists, for each `goto … then`, the caller values it saves and their words of
erasable memory. Mentioning a caller value in an arm costs memory, and the report is where
that shows.

**Diagnostics name arms by place:** `descent.then.locked` (the state, `then`, the exit), in
errors, restart traces and the DSKY's restart display.

## 6. What's saved, and why it's bounded

- **A `goto … then` saves a return.** Along with the target's arguments, it saves which call site
  it came from (one word) and the caller values that site's arms use.
- **`exit locked(alt: h)` hands control back.** It saves the arm's state: the exit values plus the
  saved caller values, and makes the arm current, in one journaled save like any `goto`. The
  return is used up. There's no stack, because an arm always ends in a `goto`, `done` or
  `abort`, never back into the target.
- **A state with exits can hand them on.** If `await_lock` does `goto X(…) then { … }` and one of
  those arms does `exit locked(…)`, then `await_lock`'s own return is one of the values that
  arm uses. It's saved with `X`, like any other.
- **Bounded memory.** The compiler sees the whole program, so it sizes each state's return area to
  the largest set any call site needs. **A cycle is an error:** a state that, through arms that
  take exits, is called with `then` from inside itself would need unbounded memory (new code).
  A plain self-`goto` (`goto await_lock(..) after 10cs`) doesn't save a new return. It keeps the
  one there.

How it's built:
- **Lowering.** Each call site's arms are states the compiler generates, and `exit k(…)` is a
  `goto` to the arm that the saved call site selects (a jump table on the site word).
- **Alternative.** Copy the target once per call site, so no site word is saved: more fixed
  memory, less erasable. The compiler could choose per state. Start with the jump table.

## 7. Abort and restart are states

```moonshot
goto abort(alarm: ALM_NO_LOCK);      // the program's safe: sub, then P00, with the alarm on PROG
goto restart(alarm: 0o1202);         // a deliberate software restart (BAILOUT)
```

- **They come from the runtime library** and are always in scope, like `$clock::now()`. Every
  way out of a state is then a `goto` (to a state, an arm, `abort` or `restart`), `exit` or `done`,
  with no new keywords.
- **`abort` is always safe after a `commit`.** Nothing restarts, so nothing can fire twice.
  `restart` after a `commit` is E0412, since the restart would run the commit again.
- **`alarm(code)` stays a call.** It records a code and the state carries on.
- **A failed check under the `abort` policy** behaves as if it did `goto abort(alarm: code)`.
  This changes nothing at runtime, but it gives the docs one story.

## 8. What a library can now offer

```moonshot
// runtime library sketches; the real ones come with the phases that build their hardware
state wait(time: duration) exits { elapsed } { … }
state $dsky::confirm(verb: Verb, noun: Noun) exits { proceed, terminate } { … }       // V50/V06
state $radar::await_lock(timeout: duration) exits { locked(alt: Altitude), timed_out } { … }
```

That covers semantics 9.4's crew dialogue and the bounded waiting loops that
restart-model.md section 8 left open. A library state is just a state with exits, so programs can
write their own the same way.

**Not covered:** a library state that takes the condition to wait for. There are no function
values, so one `poll(until: f)` can't serve every condition. Each condition gets its own small
state.

## 9. Options considered

- **A. State values as arguments** (`then: state`): data can only flow in, and inside the
  library a `goto then` doesn't name its target.
- **B. State values with holes** (`locked: descent(alt: _, …)`): data flows out, but long argument
  lists with holes read badly. C does the same with names.
- **D. A state that returns (async/await)**: `let alt = await await_lock(…)`. Code after it
  spans a restart, so its locals would be saved without the reader seeing it. That's what
  removing `yield` fixed.
- **E. Compile-time state parameters**: this is how C can be built (section 6), not syntax of its own.
- **F. Error handlers on the state** (`on_error: hold(…)`): useful alongside C, and left open.

## 10. New diagnostics (codes provisional)

| Code | Rule |
|---|---|
| E0420 | `goto` to a state with exits has no `then` (or a `then` where the target has none) |
| E0421 | `then` arms aren't exhaustive, handle an exit twice, or name one the target doesn't have |
| E0422 | `exit` in a state that doesn't declare it, or its values don't match |
| E0423 | a path through an arm doesn't end in `goto`, `done`, `abort` or `restart` |
| E0424 | `commit` in an arm |
| E0425 | a cycle of `goto … then` through exits: unbounded saved returns |

## 11. Open

- **Order of `requires` and `exits`** in a state's header. This draft puts `requires` first.
- **Whether `exit` may carry a wait,** like `exit locked(alt: h) after 2cs`.
- **Typed exits in records or enums,** for a state with many similar exits.
- **F (error handlers on states).**

## 12. Order of work

After restart model part 3 (`requires`, `goto … else`) merges:
1. **`abort` and `restart` as runtime states** (section 7). This is small, and part 3's `else`
   blocks want it.
2. **Exits, `exit`, `goto … then` and arms** (sections 3–6, 10), with:
   - an example in examples/ (a radar-lock wait with a timeout);
   - restart programs under tests/programs/restart/ with an exit, an arm and a nested `then`, so
     the sweep covers arms;
   - the build report's saved-value table;
   - semantics.md updates, including 9.4 rewritten on top of it, for phase 7's DSKY.
