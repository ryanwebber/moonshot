// A T5 task: T5RUPT runs it every 10 cs, beside the T3 timer list, as Luminary's DAP runs.
//
// `task NAME (every: 10cs, timer: Timer::T5) { … }` puts a periodic task on T5 instead of the
// T3 list. It's armed and disarmed like any task, with `$core::arm` and `$core::disarm`, but its
// run doesn't wait for T3: every T5RUPT, whatever T3 has due, runs it while it's armed. A build
// has at most one T5 task, and its `every`, which is T5's period, is at most 10 cs (E0924). A restart keeps it armed
// and T5 comes back with it, so it runs again from its next period. While it's armed the program goes
// on, even with every job ended and the T3 list empty.
//
// Here `DAP` counts its runs into `cycles`, from when `main` arms it, and disarms itself at 4:
// `main` waits 60 cs and checks it got there. The load check counts `DAP` as an interrupt: its
// run and T5RUPT's together must end within the Rupt Lock's 139 ms (E1009), and each 10 cs it
// takes its WCET from every job, which `moonshot report` shows in the load timing.
//
// `moonshot report examples/dap.moon` shows it in the load, as a root of its own, beside the
// interrupts: T5RUPT's share there is its own, with the task run apart. Its response is its
// run with T5RUPT's after one wait at most, for an interrupts-off stretch or another handler's
// run (T5RUPT is above every other interrupt, and handlers don't nest), within its 10 cs. A
// select that moves a T5 task in or out of a program leaves its row a step, which T5RUPT's next
// run may take: the load check charges it once with the select, not in every run. This program
// doesn't select, so its T5RUPT runs are the armed run alone.
//
//     Load (worst case, of the CPU):
//       P00: 28.6% of its load_limit 100%
//         MAIN        job    1471 mct a start                                                                            0.0%
//         DSKY        job    1305 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, 4501 a round each 96 cs      8.6%
//         DAP         task   375 mct every 10 cs                                                                         4.4%
//         interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                         15.7%
//         at interrupt level: 20.1%, busy period 2643 mct
//       responses: blocking 778 mct
//         DAP   run         1588 mct  within every 10 cs
//         MAIN  start      13984 mct
//         MAIN  wake       14241 mct
//       rupt lock: longest stretch 778 mct of 2464, longest interrupt 582 mct of 11861
//       night watchman: longest run 5632 mct of 54527 (DSKY)
//       latency: T5RUPT 925 mct, T3RUPT 1507 mct of 10240, T4RUPT 1940 mct of 10240, DOWNRUPT 2272 mct (over its 1706: word pairs lost)
//
// The examples test checks this report is still what the compiler says.

type Count = int in 0 .. 10;

var cycles: Count = 0;      // DAP's

task DAP (every: 10cs, timer: Timer::T5) {
    sub run() {
        cycles = saturate((cycles + 1) as Count);
        if cycles == 4 {
            $core::disarm(DAP);
        }
    }
}

state main () {
    $core::arm(DAP, at: $clock::now());
    goto wait(for: 60cs) then goto check;
}

state check () {
    let n = cycles;
    $tests::set_raw(slot: 0, value: n as int);
    if n == 4 {
        goto $tests::pass;
    }
    goto $tests::fail(code: 1);
}
