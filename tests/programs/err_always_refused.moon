// A start or arm of a root some program lists takes only while one of those programs is
// selected: A runs only in P1, so its start of B and arm of BEEP, which only P2 lists, never
// take. B's select names P2, so P2 has a row; C, in no program, may start B under P2.
// expect-error: error[E0918]: `A` starts `B`, which no program it runs in lists
// expect-error: error[E0918]: `A` arms `BEEP`, which no program it runs in lists
job A(priority: 10) {
    state start () {
        $core::start(B);
        $core::arm(BEEP, at: $clock::now());
        done;
    }
}

job B(priority: 11) {
    state start () {
        goto $program::select(next: P2);
    }
}

job C(priority: 12) {
    state start () {
        $core::start(B);
        done;
    }
}

task BEEP {
    sub run () {}
}

program P1(number: 1) { A }

program P2(number: 2) { B, BEEP }

state main () {
    $core::start(C);
    goto $program::select(next: P1);
}
