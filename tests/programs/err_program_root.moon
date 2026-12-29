// A program lists jobs and tasks, each once.
// expect-error: error[E0912]: `P1` lists `A` twice
// expect-error: error[E0912]: `P1` lists `B`, which isn't a job or a task
// expect-error: error[E0912]: `P1` lists `C`, which isn't a job or a task
job A(priority: 10) {
    state start () {
        done;
    }
}

const B: int = 1;

program P1(number: 1) { A, A, B, C }

state main () {
    goto $program::select(next: P1);
}
