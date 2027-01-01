// A task's stores are staged: they take effect at its end save, all at once (`runs`, which the run
// reads after storing, through a working copy; `mirror` and `stamp` from what the run stored),
// so a restart anywhere in the run, the save included, leaves every `var` it writes as the last
// whole run left them. PAIR writes three `var`s that must agree: `runs`, `mirror`
// (always minus `runs`) and `stamp`, a two-word `time` that its first run carries from 16383 cs to
// 16384 cs, across a word. Each run stores to `mirror` twice, the first time wrongly, so a restart
// that published part of a run, or a store from before its end, would show. WATCH checks they
// agree each time it runs: tasks don't interrupt each other, so it reads all three between two of
// PAIR's runs. (A job couldn't: PAIR can run between two of its reads, as semantics 8.3 says.)
// MAIN checks that nothing disagreed and that PAIR ran three times (a run a restart made count
// twice would leave four), and disarms WATCH, since the run ends only when nothing is left armed.
// The sweep GOJAMs at each address of PAIR's run and save at least once (every instruction under
// MOONSHOT_SWEEP=full), and at each `restart-at` line below.
// restart-at: PAIR.run.entry, hit 2    # due, `runs`'s copy loaded
// restart-at: PAIR.run.body, hit 2    # all three stored, not yet saved
// restart-at: PAIR.run.save, hit 1, after 4 cycles    # mid end save, stamp crossing the word
// restart-at: PAIR.run.save, hit 3, after 8 cycles    # mid the save that disarms it
// expect-timing: E1006

type Runs = int in 0 .. 10;

var runs: Runs = 0;         // PAIR's
var mirror: int = 0;        // PAIR's: minus `runs`
var stamp: time = 16383cs;  // PAIR's: 16383 cs and then 1 cs more each run
var torn: Runs = 0;         // WATCH's: how many of its runs saw them disagree

task PAIR (every: 4cs) {
    sub run() {
        mirror = 99;
        runs = saturate((runs + 1) as Runs);
        stamp = stamp + 1cs;
        mirror = wrap(0 - runs);
        if runs == 3 {
            $core::disarm(PAIR);
        }
    }
}

task WATCH (every: 2cs) {
    sub run() {
        var expected: time = 16386cs;
        if runs == 0 {
            expected = 16383cs;
        } else if runs == 1 {
            expected = 16384cs;
        } else if runs == 2 {
            expected = 16385cs;
        }
        if mirror != wrap(0 - runs) or stamp != expected {
            torn = saturate((torn + 1) as Runs);
        }
    }
}

state main () {
    let now = $clock::now();
    $core::arm(PAIR, at: now + 1cs);
    $core::arm(WATCH, at: now + 2cs);
    goto wait(for: 10cs) then goto check;
}

state check () {
    $core::disarm(WATCH);
    if torn != 0 {
        goto $tests::fail(code: 1);
    }
    if runs != 3 {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}
