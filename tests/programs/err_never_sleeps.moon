// A job that goes round its code without sleeping has no bound on its load, and starves the jobs
// below it. SPIN goes a → b → a above LOW; TIE and TIE2 loop at the same, lowest, priority, so
// neither is the one lowest job that may take the slack.
// expect-error: 7:1 error[E1005]: job SPIN can go round its code without sleeping
// expect-error: 23:1 error[E1005]: job TIE can go round its code without sleeping
// expect-error: 29:1 error[E1005]: job TIE2 can go round its code without sleeping
job SPIN(priority: 12) {
    state start () {
        goto b;
    }

    state b () {
        goto start;
    }
}

job LOW(priority: 11) {
    state start () {
        goto wait(for: 10cs) then goto start;
    }
}

job TIE(priority: 5) {
    state start () {
        goto start;
    }
}

job TIE2(priority: 5) {
    state start () {
        goto start;
    }
}

state main () {
    $core::start(SPIN);
    $core::start(LOW);
    $core::start(TIE);
    $core::start(TIE2);
    done;
}
