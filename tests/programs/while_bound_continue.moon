// Under `on_error: OnError::Continue`, a `while` with no `else` whose bound runs out records alarm 03005
// and leaves the loop.
// expect-alarm: 03005
// expect: ASSRTVAL = 104
// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        var n: int = 0;
        while n < 10 bound 4 {
            n = n + 1;
        }
        $tests::exit_with(value: n + 100);
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}
