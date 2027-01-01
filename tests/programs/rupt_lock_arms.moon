// err_rupt_lock.moon's arms, two of them, with no select in the same state: the save holds
// interrupts off for less than the Rupt Lock's bound, and both tasks run.
type Count = int in 0 .. 10;

var a_runs: Count = 0;
var b_runs: Count = 0;

task A {
    sub run () {
        a_runs = saturate((a_runs + 1) as Count);
    }
}

task B {
    sub run () {
        b_runs = saturate((b_runs + 1) as Count);
    }
}

job CHECK(priority: 10) {
    state start () {
        $core::arm(A, at: $clock::now() + 10cs);
        $core::arm(B, at: $clock::now() + 10cs);
        goto wait(for: 20cs) then goto check;
    }

    state check () {
        $core::select(P00);
        if a_runs != 1 or b_runs != 1 {
            goto $tests::fail(code: 1);
        }
        goto $tests::pass;
    }
}

program P1(number: 1) { CHECK, A, B }

state main () {
    goto $program::select(next: P1);
}
