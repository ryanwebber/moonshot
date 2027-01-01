// A task interleaves with the job it interrupts, and what each sees depends on when it runs. TICK
// flips `stamp` every 1 cs between 16383 cs and 16384 cs, which differ in both words of a `time`,
// and MAIN reads it in loops that run across several of TICK's runs, without waiting. A job reads
// a two-word `var` a task writes with one `DCA`, which T3RUPT can't split, so it sees one value or
// the other, never the upper word of one with the lower word of the other (0 cs or 32767 cs); and
// it sees the value change, since TICK runs while MAIN loops.
// expect-timing: E1006

type Count = int in 0 .. 1000;

var stamp: time = 16383cs;  // TICK's

task TICK (every: 1cs) {
    sub run() {
        if stamp == 16383cs {
            stamp = 16384cs;
        } else {
            stamp = 16383cs;
        }
    }
}

state main () {
    $core::arm(TICK, at: $clock::now());
    goto watch(i: 0, last: 16383cs, flips: 0, torn: false);
}

state watch (i: Count, last: time, flips: Count, torn: bool) {
    var bad = torn;
    var was = last;
    var changed = flips;
    for k in 0 .. 40 {
        let t = stamp;
        if t != 16383cs and t != 16384cs {
            bad = true;
        }
        if t != was {
            changed = saturate((changed + 1) as Count);
            was = t;
        }
    }
    if i < 3 {
        goto watch(i: (i + 1) as Count, last: was, flips: changed, torn: bad);
    }
    $core::disarm(TICK);
    if bad {
        goto $tests::fail(code: 1);
    }
    if changed < 3 {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}
