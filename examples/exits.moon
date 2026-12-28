// expect: ASSRTVAL = 1197
//
// Exits: a state that ends in one of several named ways, and the caller saying what comes next
// on each.
//
// `state await_lock (…) exits { locked(alt: int,), timed_out, }` declares two ways out, the
// first with a value; `exit locked(alt: a);` takes one. A `goto` into a state with exits says
// what happens on each, in `then { … }` arms, written after the `goto` and run after the target
// exits, which may be much later and after restarts. Arms are exhaustive, like a `match`'s.
//
// Each arm is a state of its own, named by place (`main.then.locked`), so a restart in it runs
// the arm again. It sees the exit's values and the caller's values it mentions, taken when the
// `goto` ran and saved with the target. That costs erasable memory, and the build report lists
// it. An arm ends like a state, with `goto` or `done`, and commits no action.
//
// A state with exits can wait and come back to itself without losing them: `goto pause() after
// 10cs then goto await_lock(polls: polls + 1, ..);` is the short form for a state with one exit,
// and an arm going back to its own state with no `then` hands the same return on. Nothing grows.
//
// Here the descent waits for the landing radar to lock, for up to a second, then waits for it
// again with too short a timeout and reports the altitude it had. The radar is a stand-in: it
// locks on the third poll.
//
// `moonshot report examples/exits.moon` ends with the returns: for each state with exits, the
// words its parameters keep for one, and what each `goto … then` into it saves. `pause`'s
// sites save `await_lock`'s own return, so its area is sized after `await_lock`'s:
//
//     Checks remaining: 4 (0 removed)
//       examples/exits.moon:54:12 in radar_altitude: overflow in `1200 - polls` (alarm 03001)
//         it can be -15183..17583, and `int` holds -16383..16383
//       examples/exits.moon:59:16 in main: overflow in `$clock::now() + 1s` (alarm 03001)
//         it can be 100..268435555, and `dp<B28>` holds -268435455..268435455
//       examples/exits.moon:74:28 in descent: overflow in `$clock::now() + 5cs` (alarm 03001)
//         it can be 5..268435460, and `dp<B28>` holds -268435455..268435455
//       examples/exits.moon:99:57 in await_lock.then.elapsed: overflow in `polls + 1` (alarm 03001)
//         it can be -16382..16384, and `int` holds -16383..16383
//     Returns: 2 states with exits, 8 words for what `goto … then` saves
//       await_lock: 2 words
//         examples/exits.moon:58:5 in main: the site 1
//         examples/exits.moon:74:5 in descent: the site 1, `alt` 1
//       pause: 6 words
//         examples/exits.moon:99:5 in await_lock: the site 1, `polls` 1, `until` 2, the return of `await_lock` 2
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
    locked(alt: int,),
    timed_out,
} {
    if radar_locked(polls: polls) {
        exit locked(alt: radar_altitude(polls: polls));
    }
    if $clock::now() >= until {
        exit timed_out;
    }
    goto pause() after 10cs then goto await_lock(polls: polls + 1, ..);
}

// A wait as a state with one exit.
state pause () exits { elapsed, } {
    exit elapsed;
}
