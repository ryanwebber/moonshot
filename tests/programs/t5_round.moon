// Several T5 tasks are a round (semantics.md 8.2): A, B and C share 10 cs, so T5RUPT runs them
// in the order they're declared, 3, 3 and 4 cs apart, each once a period. Each times its run from
// the one before it. B disarms itself at its fifth run: A and C keep their slots, so C still
// comes 6 cs after A. T5 runs are late by at most a centisecond or two, so each gap has 2 cs of
// room. The program ends once the last of them disarms itself, with no job left.
// expect: TESTW0 = 0

type Count = int in 0 .. 20;
type Gap = int in -200 .. 200;

var a_at: time = 0cs;   // A's: its last run, how long after C's, and its runs
var a_gap: Gap = 0;
var a_runs: Count = 0;
var b_at: time = 0cs;   // B's
var b_gap: Gap = 0;
var b_runs: Count = 0;
var c_gap: Gap = 0;     // C's: how long after B's run and after A's
var c_from_a: Gap = 0;
var c_at: time = 0cs;
var bad: Count = 0;     // C's: the gaps it saw out of place

sub cs(from: time, to: time) -> Gap {
    return saturate((wrap(to - from) / 1cs) as Gap);
}

task A (every: 10cs, timer: Timer::T5) {
    sub run() {
        let now = $clock::now();
        a_gap = cs(from: c_at, to: now);
        a_at = now;
        a_runs = saturate((a_runs + 1) as Count);
        if a_runs == 8 {
            $core::disarm(A);
        }
    }
}

task B (every: 10cs, timer: Timer::T5) {
    sub run() {
        let now = $clock::now();
        b_gap = cs(from: a_at, to: now);
        b_at = now;
        b_runs = saturate((b_runs + 1) as Count);
        if b_runs == 5 {
            $core::disarm(B);
        }
    }
}

task C (every: 10cs, timer: Timer::T5) {
    sub run() {
        let now = $clock::now();
        c_at = now;
        // A's first run may come after C's: from A's second on, every gap is in place.
        if a_runs < 2 {
            return;
        }
        let from_a = cs(from: a_at, to: now);
        if from_a < 5 or from_a > 8 {
            bad = saturate((bad + 1) as Count);
        }
        if a_gap < 3 or a_gap > 6 {
            bad = saturate((bad + 1) as Count);
        }
        if b_runs < 5 {
            let gap = cs(from: b_at, to: now);
            if b_gap < 2 or b_gap > 5 or gap < 2 or gap > 5 {
                bad = saturate((bad + 1) as Count);
            }
        }
        $tests::set_raw(slot: 0, value: bad as int);
        if a_runs == 8 {
            $core::disarm(C);
        }
    }
}

// An arm a state: three in one save would hold the interrupts off too long (E1009).
state main () {
    $core::arm(A, at: $clock::now());
    goto arm_b;
}

state arm_b () {
    $core::arm(B, at: $clock::now());
    goto arm_c;
}

state arm_c () {
    $core::arm(C, at: $clock::now());
    done;
}
