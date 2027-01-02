// T5 tasks: T5RUPT runs them every 10 cs, beside the T3 timer list, as Luminary's DAP runs.
//
// `task NAME (every: 10cs, timer: Timer::T5) { … }` puts a periodic task on T5 instead of the
// T3 list. It's armed and disarmed like any task, with `$core::arm` and `$core::disarm`, but its
// run doesn't wait for T3: T5RUPT runs it each period, whatever T3 has due, while it's armed. Its
// `every` is at most 10 cs (E0924). A restart keeps it armed and T5 comes back with it, so it runs
// again from its next period. While one is armed the program goes on, even with every job ended
// and the T3 list empty.
//
// A T5 task runs with interrupts off, so Luminary splits its DAP's pass in two, PAXIS and QRAXIS,
// each in a T5RUPT of its own. Several T5 tasks are a round: they share one `every`, and T5RUPT
// runs one a time, in the order they're declared, spread over it in whole centiseconds (E0924).
// Here `PAXIS` and `QRAXIS` come 5 cs apart, each every 10 cs: each counts its runs into its own
// var, from when `main` arms it, and disarms itself at 4; `main` waits 60 cs and checks they got
// there. A slice hands what it works out to the next in a module var, as `QRAXIS` reads `p_runs`.
//
// The load check counts each as an interrupt: its run and T5RUPT's together must end within the
// Rupt Lock's 139 ms (E1009), and each 10 cs it takes its WCET from every job, which `moonshot
// report` shows in the load timing. A T5RUPT run costs its dispatch besides the task, so a
// slice is worth it only where the run it splits is long: the latency line counts at most one T5
// run a slot, the dearest first.
//
// `moonshot report examples/dap.moon` shows each as a root of its own, beside the interrupts:
// T5RUPT's share there is its own, with the tasks' runs apart. A response is its run with
// T5RUPT's after one wait at most, for an interrupts-off stretch or another handler's run
// (T5RUPT is above every other interrupt, and handlers don't nest), within its 10 cs. A select
// that moves a T5 task in or out of a program leaves its row a step, which T5RUPT's next run may
// take: the load check charges it once with the select, not in every run. This program doesn't
// select, so its T5RUPT runs are the armed runs alone.
//
//     Load (worst case, of the CPU):
//       P00: 37.0% of its load_limit 100%
//         MAIN        job    2447 mct a start                                                                            0.0%
//         DSKY        job    1305 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, 4501 a round each 96 cs      8.6%
//         PAXIS       task   398 mct every 10 cs                                                                         4.7%
//         QRAXIS      task   467 mct every 10 cs                                                                         5.5%
//         interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                         18.4%
//         at interrupt level: 28.5%, busy period 3955 mct
//       responses: blocking 843 mct
//         PAXIS   run         1689 mct  within every 10 cs
//         QRAXIS  run         1848 mct  within every 10 cs
//         MAIN    start      17053 mct
//         MAIN    wake       16452 mct
//       rupt lock: longest stretch 843 mct of 2464, longest interrupt 687 mct of 11861
//       night watchman: longest run 7098 mct of 54527 (DSKY)
//       latency: T5RUPT 990 mct, T3RUPT 1677 mct of 10240, T4RUPT 2110 mct of 10240, DOWNRUPT 2442 mct (over its 1706: word pairs lost)
//
// The examples test checks this report is still what the compiler says.

type Count = int in 0 .. 10;

var p_runs: Count = 0;      // PAXIS's
var qr_runs: Count = 0;     // QRAXIS's
var behind: Count = 0;      // QRAXIS's: its runs PAXIS hadn't run before, this round

task PAXIS (every: 10cs, timer: Timer::T5) {
    sub run() {
        p_runs = saturate((p_runs + 1) as Count);
        if p_runs == 4 {
            $core::disarm(PAXIS);
        }
    }
}

task QRAXIS (every: 10cs, timer: Timer::T5) {
    sub run() {
        qr_runs = saturate((qr_runs + 1) as Count);
        if p_runs != qr_runs {
            behind = saturate((behind + 1) as Count);
        }
        if qr_runs == 4 {
            $core::disarm(QRAXIS);
        }
    }
}

state main () {
    $core::arm(PAXIS, at: $clock::now());
    goto arm_qraxis;
}

state arm_qraxis () {
    $core::arm(QRAXIS, at: $clock::now());
    goto wait(for: 60cs) then goto check;
}

state check () {
    $tests::set_raw(slot: 0, value: p_runs as int);
    $tests::set_raw(slot: 1, value: qr_runs as int);
    if p_runs == 4 and qr_runs == 4 and behind == 0 {
        goto $tests::pass;
    }
    goto $tests::fail(code: 1);
}
