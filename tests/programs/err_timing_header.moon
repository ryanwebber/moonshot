// The timing fields of a header: a job's `period` and `deadline` are times from 1cs, a
// program's `load_limit` is a percentage from 1 to 100 and its `background` one from 0 to 99.
// expect-error: 8:32 error[E0208]: `0cs` is outside `dp<B28, cs> in 1..129600000`
// expect-error: 12:35 error[E0118]: `5.0` has no unit, but `PLAIN`'s `deadline` is in `cs`
// expect-error: 16:37 error[E0208]: `101` is outside `int in 1..100`
// expect-error: 18:36 error[E0208]: `100` is outside `int in 0..99`
// expect-error: 20:38 error[E0118]: `50.0cs` is in `cs`, but `TIMED`'s `load_limit` has no unit
job ZERO(priority: 10, period: 0cs) {
    state start () { done; }
}

job PLAIN(priority: 11, deadline: 5) {
    state start () { done; }
}

program OVER(number: 1, load_limit: 101) { ZERO }

program ALL(number: 2, background: 100) { PLAIN }

program TIMED(number: 3, load_limit: 50cs) { ZERO }

state main () {
    done;
}
