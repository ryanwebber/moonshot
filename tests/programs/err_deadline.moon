// A job's response must be within its deadline, counting what can run first: STEER wakes every
// 10 cs with a 1 cs deadline, and LOW's long state, below it, runs on to its next switch point
// first.
// expect-error: 8:1 error[E1007]: job STEER's response to a start is over its deadline of 1 cs by at least 2643 mct
// expect-error: 8:1 error[E1007]: job STEER's response to a wake is over its deadline of 1 cs by at least 2939 mct
type Count = int in 0 .. 100;

job STEER(priority: 15, deadline: 1cs) {
    state start () {
        goto wait(for: 10cs) then goto start;
    }
}

job LOW(priority: 10) {
    state start () {
        for i in 1..60 {
            $tests::set_raw(slot: 0, value: i);
        }
        goto wait(for: 20cs) then goto start;
    }
}

state main () {
    $core::start(STEER);
    $core::start(LOW);
    done;
}
