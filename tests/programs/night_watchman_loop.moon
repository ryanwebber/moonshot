// err_night_watchman.moon's FIRE, with a loop of 2000 rounds: it has no yield (W0008), and with interrupts takes
// 400 ms, under the Night Watchman's 640 ms.
// expect: TESTW0 = 2152
// expect: TESTW1 = 1
job FIRE (priority: 5) {
    state start () {
        commit pulse();
        var sum: int = 0;
        for i in 1..2000 {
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
