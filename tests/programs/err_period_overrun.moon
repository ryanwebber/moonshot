// A job that declares `period:` and no `deadline:` must respond to each wake within its period:
// STEER's `wait_until` loop is every 5 cs, and the DSKY's job, above it, can run first for longer
// than that.
// expect-error: 5:1 error[E1008]: job STEER's response to a wake is over its period of 5 cs by at least 1461 mct
job STEER(priority: 15, period: 5cs) {
    state start () {
        goto wait_until(time: $clock::now() + 5cs) then goto start;
    }
}

state main () {
    $core::start(STEER);
    done;
}
