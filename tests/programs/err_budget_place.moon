// `@budget` goes before a sub or a state, once, with one positive literal duration, and it's the
// one annotation. A budget counts in thirds of an MCT: a fraction of one needs a `~`.
// expect-error: 15:1 error[E1001]: `count` is a `var`, and only a sub or a state has a budget
// expect-error: 18:1 error[E1001]: `SLOW` is a job, and only a sub or a state has a budget
// expect-error: 21:5 error[E1001]: `start` has two budgets
// expect-error: 27:1 error[E1001]: `TICK` is a task, and only a sub or a state has a budget
// expect-error: 29:5 error[E1001]: unknown annotation `@deadline`
// expect-error: 33:1 error[E1001]: a budget is one positive duration: this is zero
// expect-error: 36:1 error[E1001]: a budget is one positive duration: this isn't a duration
// expect-error: 39:9 error[E0209]: a budget is counted in thirds of an MCT, and this isn't a whole number of them
// expect-error: 42:1 error[E1001]: a budget is one positive duration: this isn't a literal
// expect-error: 45:1 error[E1001]: a budget is one positive duration: this has 2 values
const LIMIT: int = 10;

@budget(10ms)
var count: int = 0;

@budget(1ms)
job SLOW (priority: 20) {
    @budget(1ms)
    @budget(2ms)
    state start () {
        goto start();
    }
}

@budget(1cs)
task TICK (every: 10cs) {
    @deadline(10cs)
    sub run() {}
}

@budget(0mct)
sub a() {}

@budget(10m)
sub b() {}

@budget(1.5mct)
sub c() {}

@budget(LIMIT)
sub d() {}

@budget(1ms, 2ms)
sub e() {}

@budget(~1.5mct)
state main () {
    a();
    b();
    c();
    d();
    e();
    done;
}
