// Load: is there time? The compiler adds up, for each program, the worst-case time of everything
// that runs in it against how often it runs, and checks the total against the program's
// `load_limit`, and each job's and task's response time against its deadline or period.
//
// What runs how often comes from the program: a task's `every`, a job's own `wait(for: d)` loop,
// the rate of whoever starts a job. Where the compiler can't work it out, the job says:
// `period: t` is the least time between two of its releases. `STEER` here waits until a time it
// computes, so it declares `period: 50cs`, and `deadline: 50cs` asks that each release finish
// within 50 cs of its wake. `@budget(12ms)` before `SAMPLE`'s `run` claims each run's worst case
// is at most 12 ms.
//
// `program P1(number: 1, load_limit: 80, background: 10)` caps the program's load at 80% of the
// CPU, with 10% of it taken by what the compiler can't see (cycle stealing by the PIPAs and CDUs,
// downlink). Each of these is an error when it doesn't hold, and says by how much.
//
// A response is a bound, not a typical time. `STEER`'s own wake is 1504 mct, but its response
// counts, in the same window, the DSKY's job and MAIN above it, the walk of the select that
// starts P1, the interrupt level's busy period before it is dispatched, and the interrupts and
// the background over the window: about 40 cs, so a `deadline: 30cs` here fails (E1007).
//
// The computer restarts itself when interrupts stay off too long or a job runs too long without
// yielding (the Rupt Lock and the Night Watchman), so those are checked too, with the background.
// A select walks every row before the next job is dispatched, so a task that selects more often
// than a walk takes would keep every job from running (E1005).
//
// `moonshot report examples/load.moon` shows each program's load, line by line, the response
// times, with the blocking from interrupts-off stretches (a task's run, a save) charged to each,
// and how far under the alarms' bounds the program stays:
//
//     Load (worst case, of the CPU):
//       P00: 19.3% of its load_limit 100%
//         MAIN        job    2163 mct a start                                   0.0%
//         DSKY        job    6759 mct a second (trusted)                        8.0%
//         interrupts         T4RUPT, T5RUPT, counters                          11.4%
//         at interrupt level: 11.4%, busy period 1425 mct
//       P1: 41.1% of its load_limit 80%
//         MAIN        job    2163 mct a start                                   0.0%
//         DSKY        job    6759 mct a second (trusted)                        8.0%
//         STEER       job    898 mct a start, 1504 mct a wake, every 50 cs      5.2%
//         SAMPLE      task   1125 mct every 20 cs                               6.6%
//         interrupts         T4RUPT, T5RUPT, counters                          11.4%
//         background         declared                                          10.0%
//         at interrupt level: 18.5%, busy period 5360 mct
//       responses: blocking 1077 mct
//         SAMPLE  run         4507 mct  within every 20 cs  TASKNEXT k=1
//         MAIN    start      25503 mct
//         STEER   start      26054 mct  within deadline 50 cs
//         STEER   wake       33500 mct  within deadline 50 cs
//       rupt lock: longest stretch 1197 mct of 2464, longest interrupt 1688 mct of 11861
//       night watchman: longest run 13147 mct of 54527 (DSKY)
//
// STEER passes on its third wake, once `SAMPLE` has run at least twice.
// expect: TESTW0 = 3
type Count = int in 0 .. 3;

var samples: Count = 0;    // SAMPLE's

task SAMPLE (every: 20cs) {
    @budget(12ms)
    sub run() {
        samples = saturate((samples + 1) as Count);
    }
}

job STEER(priority: 15, period: 50cs, deadline: 50cs) {
    state start () {
        goto wait_until(time: $clock::now() + 50cs) then goto look(n: 1);
    }

    state look (n: Count) {
        $tests::set_raw(slot: 0, value: n);
        if n == 3 {
            $core::disarm(SAMPLE);
            if samples >= 2 {
                goto $tests::pass;
            }
            goto $tests::fail(code: 1);
        }
        goto wait_until(time: $clock::now() + 50cs) then goto look(n: saturate((n + 1) as Count));
    }
}

program P1(number: 1, load_limit: 80, background: 10) { SAMPLE, STEER }

state main () {
    $core::arm(SAMPLE, at: $clock::now());
    goto $program::select(next: P1);
}
