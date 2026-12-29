// The runtime library's waits (proposal state-exits, section 8). Every program can `goto` them,
// and the compiler adds each only to a program that does. A wait's entry sleeps until its one
// parameter through the scheduler's `SLEEPJOB`, and a restart while it sleeps sleeps again for
// what's left. Then it takes its exit, and the `goto`'s arm runs.

// `goto wait(for: d)` gives it the deadline `$clock::now() + d`, not `d`.
state wait (deadline: time) exits { elapsed, } {
    @asm(effect: repeatable) DCA (deadline);
    @asm(effect: repeatable) TC SLEEPJOB;
    exit elapsed;
}

state wait_until (time: time) exits { reached, } {
    @asm(effect: repeatable) DCA (time);
    @asm(effect: repeatable) TC SLEEPJOB;
    exit reached;
}
