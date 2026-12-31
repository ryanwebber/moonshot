// A task selects while no job runs (load.md 5.1, B2): MAIN arms the one-shot PICK and ends, so
// the AGC idles with only PICK armed. PICK's end save selects P1, and the select steps only the row
// of the job it interrupted, none here, leaving SHOW's step to CHANJOB. The idle loop counts a
// pending step as work, not as the end, so it goes to CHANJOB, which steps SHOW's row and starts
// it, and SHOW passes: the program doesn't exit with P1's job unstarted.
task PICK {
    sub run () {
        $core::select(P1);
    }
}

job SHOW(priority: 10) {
    state start () {
        goto $tests::pass;
    }
}

program P1(number: 1) { SHOW }

state main () {
    $core::arm(PICK, at: $clock::now() + 2cs);
    done;
}
