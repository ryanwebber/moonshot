// The dispatch finds the job to run in a word, a bit for each started job: at most 14, MAIN and
// DSKY among them.
// expect-error: error[E0920]: the program starts 15 jobs, with `MAIN` and `DSKY`, but at most 14
job J1 (priority: 10) {
    state start () {
        done;
    }
}

job J2 (priority: 10) {
    state start () {
        done;
    }
}

job J3 (priority: 10) {
    state start () {
        done;
    }
}

job J4 (priority: 10) {
    state start () {
        done;
    }
}

job J5 (priority: 10) {
    state start () {
        done;
    }
}

job J6 (priority: 10) {
    state start () {
        done;
    }
}

job J7 (priority: 10) {
    state start () {
        done;
    }
}

job J8 (priority: 10) {
    state start () {
        done;
    }
}

job J9 (priority: 10) {
    state start () {
        done;
    }
}

job J10 (priority: 10) {
    state start () {
        done;
    }
}

job J11 (priority: 10) {
    state start () {
        done;
    }
}

job J12 (priority: 10) {
    state start () {
        done;
    }
}

job J13 (priority: 10) {
    state start () {
        done;
    }
}

state main () {
    $core::start(J1);
    $core::start(J2);
    $core::start(J3);
    $core::start(J4);
    $core::start(J5);
    $core::start(J6);
    $core::start(J7);
    $core::start(J8);
    $core::start(J9);
    $core::start(J10);
    $core::start(J11);
    $core::start(J12);
    $core::start(J13);
    done;
}
