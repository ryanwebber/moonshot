// The idle loop's exit test sees an armed T5 task: MAIN arms DAP and ends, leaving no job and
// nothing on the T3 list, only DAP, which T5RUPT runs off it. The program goes on until DAP
// disarms itself at its fourth run; then nothing can run again, and it ends. Without the T5
// test it would end as MAIN does, before DAP ever ran.
// expect: TESTW0 = 4

type Count = int in 0 .. 10;

var runs: Count = 0;

task DAP (every: 10cs, timer: Timer::T5) {
    sub run() {
        runs = saturate((runs + 1) as Count);
        $tests::set_raw(slot: 0, value: runs as int);
        if runs == 4 {
            $core::disarm(DAP);
        }
    }
}

state main () {
    $core::arm(DAP, at: $clock::now());
    done;
}
