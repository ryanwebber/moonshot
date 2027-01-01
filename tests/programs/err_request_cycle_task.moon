// A cycle of requests through a task: CHECK arms PICK, and PICK's select of P1 starts CHECK again
// once it has ended. So CHECK's starts have no rate the compiler can bound. The response analysis
// follows the cycle from the job to the task and back, and stops where it closes.
// expect-error: 11:1 error[E1003]: job CHECK's starts have no rate the compiler can bound, so it needs a `period:`
task PICK (every: 20cs) {
    sub run () {
        $core::select(P1);
    }
}

job CHECK(priority: 10) {
    state start () {
        $core::arm(PICK, at: $clock::now() + 1cs);
        goto wait(for: 50cs) then goto check;
    }

    state check () {
        $core::select(P00);
        done;
    }
}

program P1(number: 1) { CHECK, PICK }

state main () {
    goto $program::select(next: P1);
}
