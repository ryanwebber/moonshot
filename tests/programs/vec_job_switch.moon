// A job switch in the middle of interpretive code keeps each job's interpreter state: its MPAC,
// FIXLOC, push-down list and OVFIND. SPIN takes 40 `dot`s that overflow, and turns a vector with a
// `mat` each time, with nothing that waits, so it yields only inside its interpretive code, at
// DANZIG, some of the time just after a `DOT` has set OVFIND. HIGH, of higher priority, wakes
// again and again partway through and takes a `dot` of its own, which doesn't overflow. Had the
// switch not kept SPIN's OVFIND, its MPAC or its push-down list, SPIN's results would be wrong
// (each overflow fails 03001 under continue; FAILREG keeps the first three, the third as 43001):
// a runtime that loses any of the three fails this test.
// TESTW0 is one more than the pass at which SPIN first saw HIGH had run: past 1, so the switch
// came mid-loop.
// expect-alarm: 03001 03001 43001
// expect: ASSRTVAL = 1
// expect-timing: E1006
type Pass = int in 0 .. 41;
type Wakes = int in 0 .. 31;

var high_ran: bool = false;  // HIGH's
var w: vec<dp<B1>> = [0.5, 0.25, 0.75];  // no one's: its range is the type's, so HIGH's check stays

// HIGH wakes 30 times, 1 cs apart, so that some of the switches come between a `DOT` and its
// check.
job HIGH (priority: 30) {
    state start () {
        goto wait(for: 5cs) then goto look(n: 0);
    }

    state look (n: Wakes) {
        let v = w;
        if dot(v, v) == 0.875 {
            high_ran = true;
        }
        if n < 30 {
            goto wait(for: 1cs) then goto look(n: (n + 1) as Wakes);
        }
        done;
    }
}

state main () {
    $core::start(SPIN);
    $core::start(HIGH);
    done;
}

job SPIN (priority: 10, on_error: OnError::Continue) {
    state start () {
        let turn: mat<dp<B1>> = [[0.0, -1.0, 0.0], [1.0, 0.0, 0.0], [0.0, 0.0, 1.0]];
        let x: vec<dp<B1>> = [0.5, 0.25, 0.0];
        let big: vec<dp<B1>> = [1.5, 1.5, 1.5];
        var seen: Pass = 0;
        var bad = false;
        for k in 0 .. 40 {
            let y = turn * x;
            if y[0] != -0.25 or y[1] != 0.5 or y[2] != 0.0 {
                bad = true;
            }
            if dot(big, big) != 3.99999998509883880615234375 {
                bad = true;
            }
            if seen == 0 and high_ran {
                seen = (k + 1) as Pass;
            }
        }
        $tests::set_raw(slot: 0, value: seen);
        if bad or seen < 2 {
            goto $tests::fail(code: 1);
        }
        $tests::exit_with(value: 1);
        done;
    }
}
