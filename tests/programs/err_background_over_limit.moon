// A program's background load must leave room below its load limit.
// expect-error: 7:51 error[E1006]: `P1`'s background takes 60%, and its load limit is 60%
job STEER(priority: 20) {
    state start () { done; }
}

program P1(number: 1, load_limit: 60, background: 60) { STEER }

state main () {
    goto $program::select(next: P1);
}
