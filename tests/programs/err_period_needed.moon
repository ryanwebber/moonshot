// A job needs `period:` where the compiler can't bound how often it's released: STEER's loop
// passes a `wait_until`, whose gap it doesn't know, and PING and PONG start each other, a cycle
// of requests with no run to bound it.
// expect-error: 7:1 error[E1003]: job STEER sleeps for a time the compiler can't bound, so it needs a `period:`
// expect-error: 13:1 error[E1003]: job PING's starts have no rate the compiler can bound, so it needs a `period:`
// expect-error: 24:1 error[E1003]: job PONG's starts have no rate the compiler can bound, so it needs a `period:`
job STEER(priority: 20) {
    state start () {
        goto wait_until(time: $clock::now() + 5cs) then goto start;
    }
}

job PING(priority: 12) {
    state start () {
        $core::start(PONG);
        goto wait(for: 5cs) then goto rest;
    }

    state rest () {
        done;
    }
}

job PONG(priority: 11) {
    state start () {
        $core::start(PING);
        goto wait(for: 5cs) then goto rest;
    }

    state rest () {
        done;
    }
}

state main () {
    $core::start(STEER);
    $core::start(PING);
    done;
}
