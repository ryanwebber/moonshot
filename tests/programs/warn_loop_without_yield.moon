// A restart resumes every job from its last save. So when another job can restart the program,
// by `goto restart` or a failed check under `OnError::Restart`, a job that gave way to it between
// a committed action and its save would run the action again. There, a loop has no yield, and
// nor has a loop in a sub called there: no job of lower priority runs while it does. A loop
// before the action yields as usual.
// expect: TESTW0 = 55
// expect: TESTW1 = 1
job FIRE (priority: 5) {
    state start () {
        var before: int = 0;
        for i in 1..3 {
            before = before + i;
        }
        commit pulse();
        var sum: int = 0;
        for i in 1..10 {
            sum = wrap(sum + i);
        }
        $tests::set_raw(slot: 0, value: sum);
        let n = settle();
        done;
    }

    sub settle () -> int {
        var n: int = 0;
        for i in 1..4 {
            n = wrap(n + 1);
        }
        return n;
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
