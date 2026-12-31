// A task's $core::start of a job that has ended starts it again, each time: three kicks, three
// runs. The kicks are 5 cs apart. A task run with a start costs about 815 mct with T3RUPT, nearly
// all of a 1 cs period, so a 1 cs kick would starve the job and read as lost starts (the report's
// Load section says so).
// expect: TESTW2 = 3
// expect: TESTW3 = 3
type Kicks = int in 0 .. 3;
var kicks: Kicks = 0;
var runs: Kicks = 0;
task KICK (every: 5cs) {
    sub run() {
        $core::start(HIGH);
        kicks = saturate((kicks + 1) as Kicks);
        if kicks >= 3 {
            $core::disarm(KICK);
        }
    }
}
job HIGH (priority: 30) {
    state start () {
        runs = saturate((runs + 1) as Kicks);
        done;
    }
}
state main () {
    $core::arm(KICK, at: $clock::now() + 10cs);
    goto wait(for: 40cs) then goto finish();
}
state finish () {
    $tests::set_raw(slot: 2, value: runs);
    $tests::set_raw(slot: 3, value: kicks);
    $tests::exit_with(value: 1);
    done;
}
