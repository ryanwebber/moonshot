// T5RUPT waits for a select's inhibited steps: DAP, the T5 task, runs every 10 cs while MAIN
// selects back and forth between P1 and P2, each select stepping the rows of two sleeping jobs
// (J1 and J2) and two T3 tasks, A and B. programs.rs measures how late DAP's runs come against
// the longest interrupts-off stretch; here DAP only counts, and MAIN checks it ran. It passes
// the load check: DAP waits for one stretch or handler run at most, and J1 and J2, with one
// wake entry each, wake at most once a 59 cs in A's and B's windows, however often MAIN
// selects. t5_select_miss.moon is a program that truly misses.

type Count = int in 0 .. 1000;

var runs: Count = 0;     // DAP's
var over: bool = false;  // MAIN's: J1 and J2 end at their next wake

task DAP (every: 10cs, timer: Timer::T5) {
    sub run() {
        runs = saturate((runs + 1) as Count);
    }
}

task A(every: 20cs) {
    sub run () {
    }
}

task B(every: 30cs) {
    sub run () {
    }
}

job J1(priority: 1) {
    state start () {
        if over {
            done;
        }
        goto wait(for: 60cs) then goto start;
    }
}

job J2(priority: 2) {
    state start () {
        if over {
            done;
        }
        goto wait(for: 70cs) then goto start;
    }
}

program P1(number: 1) { J1 }

program P2(number: 2) { J1, J2, A, B }

state main () {
    $core::arm(DAP, at: $clock::now());
    goto to_two(n: 0);
}

state to_two (n: Count) {
    $core::select(P2);
    goto wait(for: 100cs) then goto to_one(n: n);
}

state to_one (n: Count) {
    $core::select(P1);
    if n < 3 {
        goto wait(for: 100cs) then goto to_two(n: saturate((n + 1) as Count));
    }
    goto last;
}

state last () {
    $core::select(P00);
    $core::disarm(DAP);
    over = true;
    if runs < 10 {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}
