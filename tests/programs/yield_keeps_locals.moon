// A bare `yield` is a checkpoint: what the state keeps across it (here the loop's counter, a
// local and a value) is committed, and the job gives way to any of higher priority, then goes on.
// expect: TESTW0 = 21
// expect: TESTW1 = 6
// expect: TESTW2 = 7
state main () [sum: int = 0] {
    let start: int = 7;
    var steps: int = 0;
    for i in 1..6 {
        sum = sum + i;
        steps = steps + 1;
        yield;
    }
    $tests::set_raw(slot: 0, value: sum);
    $tests::set_raw(slot: 1, value: steps);
    $tests::set_raw(slot: 2, value: start);
    done;
}
