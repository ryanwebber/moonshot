// A job must reach a switch point (a yield, a sleep, its end) within the Night Watchman's 640 ms.
// FIRE's loop runs after a committed action in a job RETRY can restart, so it has no yield
// (W0008), and its 5000 rounds take a second. night_watchman_loop.moon's take 400 ms.
// expect-error: 5:1 error[E1010]: job FIRE can run for at least 1097.2 ms without a switch point, over the Night Watchman's 639.0 ms by 458.2 ms
job FIRE (priority: 5) {
    state start () {
        commit pulse();
        var sum: int = 0;
        for i in 1..5000 {
            sum = wrap(sum + i);
        }
        $tests::set_raw(slot: 0, value: sum);
        done;
    }
}

job RETRY (priority: 9, on_error: OnError::Restart) {
    state start () {
        $tests::set_raw(slot: 1, value: 1);
        done;
    }
}

state main () {
    $core::start(FIRE);
    $core::start(RETRY);
    done;
}

sub pulse () once {
    var x: int = 0;
    commit {
        @asm CA (x);
        @asm TS (x);
    }
}
