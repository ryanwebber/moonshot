// A long state header reads well across lines: each clause on its own, trailing commas in every
// list, and the body's brace after the last clause. `else` comes before `then`; `descend`'s
// goto to itself hands its return on, and its `else` can still `exit`.
// expect: TESTW0 = 30
// expect: TESTW1 = 1
state main () {
    goto descend(
        alt: 40,
        rate: 10,
    ) then {
        landed(after) => {
            $tests::set_raw(slot: 0, value: after);
            done;
        },
        aborted(at,) => {
            $tests::set_raw(slot: 1, value: at);
            done;
        },
    }
}

state descend (
    alt: int,
    rate: int,
) requires {
    rate > 0,
    alt >= 0,
} exits {
    landed(after: int,),
    aborted(at: int,),
} {
    if alt <= rate {
        $tests::set_raw(slot: 1, value: 1);
        exit landed(after: 30);
    }
    goto descend(alt: alt - rate, ..) else {
        exit aborted(at: alt);
    }
}
