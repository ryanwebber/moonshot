// A job other than MAIN, declared and checked but not yet run: only MAIN runs until phase 4
// step 2 starts jobs. Its block's states and subs see the job's own items and its module's.
// expect: TESTW0 = 5
const P: int in 1..31 = 12;

job ROD(priority: P, on_error: OnError::Restart) {
    state start () {
        goto hold(n: twice(n: 0));
    }

    state hold (n: int) {
        goto hold(n: step(n: n));
    }

    sub step(n: int) -> int {
        return wrap(n + 1);
    }
}

sub twice(n: int) -> int {
    return n + n + 1;
}

state main () {
    $tests::set_raw(slot: 0, value: twice(n: 2));
    done;
}
