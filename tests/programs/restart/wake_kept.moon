// A steady cadence: `tick` waits until its own `due`, and goes on to the next one, `due + 5cs`,
// as `goto wait_until(time: due) then goto tick(…, due: due + 5cs)`. The wait saves `due` as its
// time, and the arm reads the `due` the `goto` captured, so a restart in the middle of a save,
// or while the wait sleeps, wakes at the same time: the old `due`, not the new one, which would
// be 5 cs late, and the body would run at its own `due` instead of before it. Each run checks
// it's early. The cadence is as short as it can be: a restart wakes the job up to 4 cs late
// (wait_rearmed.moon says why, and the restart window, RSTWIN, can wait a tick more), and at 4 cs
// that made some runs late.
// TICKER declares `period: 5cs`, the gap the load check can't work out from `due + 5cs`.
// restart-at: TICKER::wait_until.save, hit 2, after 6 cycles    # the time copied, the phase not yet changed
// restart-at: TICKER.tick.then.reached.save, hit 2, after 6 cycles    # `runs` copied, nothing else
// restart-at: TICKER::wait_until.entry, hit 3, after 2000 cycles    # sleeping
// expect-timing: E1008

job TICKER(priority: 10, period: 5cs) {
    state start () {
        let now: time = $clock::now();
        goto wait_until(time: now) then goto tick(runs: 0, due: now + 5cs);
    }

    state tick (runs: int, due: time) {
        if $clock::now() >= due {
            goto $tests::fail(code: 1);  // late: woke at its own `due`
        }
        if runs >= 2 {
            goto $tests::pass;
        }
        goto wait_until(time: due) then goto tick(runs: runs + 1, due: due + 5cs);
    }
}

state main () {
    $core::start(TICKER);
    done;
}
