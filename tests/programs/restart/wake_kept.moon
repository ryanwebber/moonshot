// A self-goto that waits until a parameter it also changes: `goto tick(due: due + 5cs, ..) at
// due`. The save copies the wake first, so it must read the old `due`, and a restart in the
// middle of the save runs it again: by then `due` is the new one, so the save works the wake out
// before it starts, into a word of its own. Read from `due` again, the wake would be 5 cs late,
// and the body would run at its own `due` instead of before it. Each run checks it's early.
// expect: TESTW0 = 3
// expect: TESTW1 = 0
// restart-at: tick.save, hit 2, after 20 cycles    # `due` copied, the phase not yet changed
// restart-at: tick.save, hit 3, after 6 cycles    # the wake copied, nothing else
// restart-at: tick.entry, hit 3, after 2000 cycles    # waiting

state main () {
    let now: time = $clock::now();
    goto tick(runs: 0, due: now + 5cs) at now;
}

state tick (runs: int, due: time) {
    if $clock::now() >= due {
        $tests::set_raw(slot: 1, value: runs + 1);  // late: woke at its own `due`
    }
    if runs >= 3 {
        $tests::set_raw(slot: 0, value: runs);
        done;
    }
    goto tick(runs: runs + 1, due: due + 5cs) at due;
}
