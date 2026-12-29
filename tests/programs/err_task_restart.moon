// A task's `on_error` is `Abort` or `Continue`. `Restart` would restart inside whatever job the
// task interrupted, and with no job running nothing would count it towards an escalation.
// expect-error: error[E0907]: `TICK` restarts the computer when a check in it fails
task TICK(every: 10cs, on_error: OnError::Restart) {
    sub run() {}
}

state main () {
    done;
}
