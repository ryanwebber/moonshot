// A task's workspace is in a region of its own: SAMPLE pre-empts MAIN wherever MAIN is, inside
// `mix` among the rest, and the temporaries SAMPLE writes take none of the words MAIN holds.
// `mix` counts the samples taken while it ran, and `spin` fails unless that happened at least
// once: each restart below shifts when SAMPLE runs, so each run checks it again. `spin` calls
// `mix` fourteen times between saves, so most of its time is inside `mix`, and 22 samples are
// enough. Too few is sensitive to a few mct anywhere in the program: 12 weren't for a restart
// 7850 cycles in, once DOWNRUPT came every 2 cs, nor 21 for restarts 27674 cycles in, once the
// LIR peephole made the code cheaper. 23 is over the sweep budget.
// The period is tuned against the sweep: at 1 cs SAMPLE takes most of the CPU, so after a restart
// its late runs back up and MAIN barely moves; at 2 cs some restarts phase-lock SAMPLE to `spin`'s
// save, where interrupts are off, and it never lands inside `mix`, and so do some with eight or
// twelve calls between saves.
// expect: TESTW0 = 0
// expect: TESTW1 = 22
// restart-at: SAMPLE.run.body, hit 5
// restart-at: SAMPLE.run.save, hit 7, after 4 cycles
// restart-at: spin.save, hit 3, after 4 cycles
// restart-at: wait.entry, hit 1, after 500 cycles
// expect-timing: E1008

type Count = int in 0 .. 100;

var samples: Count = 0;    // SAMPLE's

task SAMPLE (every: 3cs) {
    sub run() {
        // The next count, by way of enough temporaries to cover MAIN's words, were they shared:
        // all live until the sum, so each takes a word of its own.
        let a: int = samples as int;
        let b: int = a + 1;
        let c: int = b + 1;
        let d: int = c + 1;
        let e: int = d + 1;
        let f: int = e + 1;
        let g: int = f + 1;
        let h: int = g + 1;
        let i: int = h + 1;
        let j: int = i + 1;
        samples = saturate((a + b + c + d + e + f + g + h + i + j - 9 * a - 44) as Count);
        if samples == 22 {
            $core::disarm(SAMPLE);
        }
    }
}

state main () {
    $core::arm(SAMPLE, at: $clock::now());
    goto spin(i: 0, sound: 0, inside: 0);
}

// At least 40 calls, fourteen a visit, and on until SAMPLE has pre-empted one or disarmed. `sound`
// counts the calls whose temporaries held, `inside` those SAMPLE pre-empted.
state spin (i: int, sound: int, inside: int) {
    if i >= 40 and (inside > 0 or samples == 22) {
        if inside == 0 {
            goto $tests::fail(code: 1);
        }
        $tests::set_raw(slot: 0, value: i - sound);
        goto wait(for: 1cs) then goto check(polls: 1);
    }
    var sound_now: int = sound;
    var inside_now: int = inside;
    for k in 0..13 {
        let ran: int = mix(n: i + k);
        if ran >= 0 and ran <= 22 {
            sound_now = sound_now + 1;
        }
        if ran > 0 {
            inside_now = inside_now + 1;
        }
    }
    goto spin(i: i + 14, sound: sound_now, inside: inside_now);
}

// Polls until SAMPLE has disarmed, however late a restart has made it, and fails if it hasn't
// in a second: SAMPLE's count went wrong.
state check (polls: int) {
    if samples < 22 {
        if polls >= 100 {
            goto $tests::fail(code: 2);
        }
        goto wait(for: 1cs) then goto check(polls: polls + 1);
    }
    $tests::set_raw(slot: 1, value: samples as int);
    done;
}

// How many samples SAMPLE took while it ran, by way of temporaries that add up to nothing, all
// live until the sum so that SAMPLE's would clobber them, were they shared.
sub mix(n: int) -> int {
    let before: int = samples as int;
    let t0: int = n + n;
    let t1: int = t0 + n - n;
    let t2: int = t1 + n - n;
    let t3: int = t2 + n - n;
    let t4: int = t3 + n - n;
    let t5: int = t4 + n - n;
    let t6: int = t5 + n - n;
    let t7: int = t6 + n - n;
    let t8: int = t7 + n - n;
    return (t0 + t1 + t2 + t3 + t4 + t5 + t6 + t7 + t8 - 18 * n) as int + (samples as int) - before;
}
