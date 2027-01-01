// Jobs that start each other, in a cycle of requests, each with a declared `period:` that bounds
// how often it starts. PING counts and starts PONG, which sleeps 50 cs and starts PING again,
// until the count is 3.
// expect: TESTW0 = 3
type Count = int in 0 .. 3;

var pings: Count = 0;    // PING's

job PING(priority: 12, period: 50cs) {
    state start () {
        pings = saturate((pings + 1) as Count);
        $tests::set_raw(slot: 0, value: pings);
        if pings < 3 {
            $core::start(PONG);
        }
        done;
    }
}

job PONG(priority: 11, period: 50cs) {
    state start () {
        goto wait(for: 50cs) then goto kick;
    }

    state kick () {
        $core::start(PING);
        done;
    }
}

state main () {
    $core::start(PING);
    done;
}
