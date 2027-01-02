// expect: ASSRTVAL = 1197
//
// Exits: a state that ends in one of several named ways, and the caller saying what comes next
// on each.
//
// `state await_lock (…) exits { locked(alt: int), timed_out, }` declares two ways out, the
// first with a value; `exit locked(alt: a);` takes one. A `goto` into a state with exits says
// what happens on each, in `then { … }` arms, written after the `goto` and run after the target
// exits, which may be much later and after restarts. Arms are exhaustive, like a `match`'s.
//
// Each arm is a state of its own, named by place (`main.then.locked`), so a restart in it runs
// the arm again. It sees the exit's values and the caller's values it mentions, taken when the
// `goto` ran and saved with the target. That costs erasable memory, and the build report lists
// it. An arm ends like a state, with `goto` or `done`, and commits no action.
//
// Waiting is a state with exits too, the runtime's `wait(for: d) exits { elapsed }`, and a state
// with exits can wait without losing them. The arm after the wait is written in `await_lock`, so
// its `exit timed_out;` is `await_lock`'s exit, and going back with `goto await_lock(…, ..)` and
// no `then` hands the same return on. Nothing grows.
//
// Here the descent waits for the landing radar to lock, for up to a second, then waits for it
// again with too short a timeout and reports the altitude it had. The radar is a stand-in: it
// locks on the third poll.
//
// `moonshot report examples/exits.moon` ends with the returns: for each state with exits, each
// `goto … then` into it. That saves only its site: the arms read the caller's values, and the
// return `wait`'s site hands on, in place, from the caller's workspace. Then the erasable words
// all the program's workspaces take. An `exit` jumps on that site through a table, one word a
// site, so `await_lock` and `wait`, each with two callers here, pay a word for each, not a copy
// of the jump:
//
//     Checks remaining: 4 (0 removed)
//       examples/exits.moon:63:12 in radar_altitude: overflow in `1200 - polls` (alarm 03001)
//         it can be -15183..17583, and `int` holds -16383..16383
//       examples/exits.moon:68:16 in main: overflow in `$clock::now() + 1s` (alarm 03001)
//         it can be 100..268435555, and `dp<B28>` holds -268435455..268435455
//       examples/exits.moon:83:28 in descent: overflow in `$clock::now() + 5cs` (alarm 03001)
//         it can be 5..268435460, and `dp<B28>` holds -268435455..268435455
//       examples/exits.moon:110:36 in await_lock.then.elapsed: overflow in `polls + 1` (alarm 03001)
//         it can be -16382..16384, and `int` holds -16383..16383
//     Returns: 2 states with exits; a `goto … then` saves only its site, 1 word
//       await_lock:
//         examples/exits.moon:67:5 in main
//         examples/exits.moon:83:5 in descent, reads `alt` in place
//       wait:
//         examples/exits.moon:105:5 in await_lock, reads `until`, `polls`, the return of `await_lock` in place
//     Erasable: 44 of 582 words, 89 before overlay (−51%): 21 in workspaces, 22 for the scheduler, 0 for vars and their working copies, 1 for tests
//       MAIN: 22 words: 13 in workspaces (states 13 of 27, subs 5 of 8), 9 for the scheduler, 0 for working copies
//       DSKY: 17 words: 8 in workspaces (states 5 of 9, subs 7 of 22), 9 for the scheduler, 0 for working copies
//     Fixed: 595 of 27696 words of code, in 1 bank (05 595); 23 in bank 03 for the tables (106 left), 43 in bank 02 (24 left)
//       bank 05: 595 of 1023: the fresh start 1, MAIN 331 (10 states, 3 subs), DSKY 240 (4 states, 7 subs), constants 10, CADRs 13
//
// The examples test checks this report is still what the compiler says.

const ALM_NO_LOCK: int = 0o1520;

// The landing radar's data-good bit, and its altitude.
sub radar_locked(polls: int) -> bool {
    return polls >= 3;
}

sub radar_altitude(polls: int) -> int {
    return 1200 - polls;
}

state main () {
    goto await_lock(
        until: $clock::now() + 1s,
        polls: 0,
    ) then {
        locked(alt) => {
            goto descent(alt: alt);
        },
        timed_out => {
            alarm(ALM_NO_LOCK);
            done;
        },
    }
}

// The same wait, a second call site: `exit` goes back to the arms of whichever `goto` came in.
state descent (alt: int) {
    goto await_lock(until: $clock::now() + 5cs, polls: 0) then {
        locked(again) => {
            $tests::exit_with(value: again);
            done;
        },
        timed_out => {
            $tests::exit_with(value: alt);
            done;
        },
    }
}

state await_lock (
    until: time,
    polls: int,
) exits {
    locked(alt: int),
    timed_out,
} {
    if radar_locked(polls: polls) {
        exit locked(alt: radar_altitude(polls: polls));
    }
    goto wait(for: 10cs) then {
        elapsed => {
            if $clock::now() >= until {
                exit timed_out;
            }
            goto await_lock(polls: polls + 1, ..);
        },
    }
}
