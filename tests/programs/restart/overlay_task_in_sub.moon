// A task's workspace is in a region of its own: SAMPLE pre-empts MAIN wherever MAIN is, inside
// `mix` among the rest, and the temporaries SAMPLE writes take none of the words MAIN holds.
// expect: TESTW0 = 40
// expect: TESTW1 = 10
// restart-at: SAMPLE.run.body, hit 5
// restart-at: SAMPLE.run.save, hit 7, after 4 cycles
// restart-at: spin.save, hit 30, after 4 cycles
// restart-at: wait.entry, hit 1, after 500 cycles

type Count = int in 0 .. 100;

var samples: Count = 0;    // SAMPLE's

task SAMPLE (every: 1cs) {
    sub run() {
        // The next count, by way of enough temporaries to cover MAIN's words, were they shared.
        let a: int = samples as int;
        let b: int = a + 1;
        let c: int = b + 1;
        let d: int = c + 1;
        let e: int = d + 1;
        let f: int = e + 1;
        let g: int = f + 1;
        let h: int = g + 1;
        samples = saturate((h - 6) as Count);
        if samples == 10 {
            $core::disarm(SAMPLE);
        }
    }
}

state main () {
    $core::arm(SAMPLE, at: $clock::now());
    goto spin(i: 0, acc: 0);
}

state spin (i: int, acc: int) {
    if i >= 40 {
        $tests::set_raw(slot: 0, value: acc);
        goto wait(for: 2cs) then goto check;
    }
    let v: int = mix(n: i);
    goto spin(i: i + 1, acc: acc + v);
}

state check () {
    $tests::set_raw(slot: 1, value: samples as int);
    done;
}

// 1, by way of two temporaries.
sub mix(n: int) -> int {
    let a: int = n + n + n;
    let b: int = a - n - n;
    return b - n + 1;
}
