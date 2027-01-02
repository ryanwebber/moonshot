// A job that declares `period:` and no `deadline:` must respond to each wake within its period:
// STEER's `wait_until` loop is every 3 cs, and the DSKY's job, above it, can run first for longer
// than that.
// expect-error: 5:1 error[E1008]: job STEER's response to a wake is over its period of 3 cs by at least 878 mct
job STEER(priority: 15, period: 3cs) {
    state start () {
        goto wait_until(time: $clock::now() + 3cs) then goto start;
    }
}

state main () {
    $core::start(STEER);
    done;
}
