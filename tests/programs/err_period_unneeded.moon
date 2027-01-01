// A job declares `period:` only when the compiler can't time its releases: STEER's one sleep is
// `wait(for: 30cs)`, which it times, so there's nothing to declare.
// expect-error: 4:1 error[E1004]: job STEER's `period:` declares nothing: the compiler times its every release
job STEER(priority: 20, period: 30cs) {
    state start () {
        goto wait(for: 30cs) then goto start;
    }
}

state main () {
    $core::start(STEER);
    done;
}
