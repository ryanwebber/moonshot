// A task runs its block's `sub run()` from T3RUPT: no parameters, since nothing passes them, no
// result, since nothing takes it, and nothing else calls it. It is repeatable: a restart in it
// runs it again from the top, so it can't be `once` or commit an action.
// expect-error: error[E0906]: `SAMPLE` has no `run`
// expect-error: error[E0906]: `run` has parameters, but nothing gives them values
// expect-error: error[E0906]: `run` returns a value, but nothing takes it
// expect-error: error[E0906]: a task's `run` is called by nothing but its timer
// expect-error: error[E0906]: `run` commits an action, but a restart runs it again from the top
// expect-error: error[E0906]: `run` is `once`, but a restart runs it again from the top
task SAMPLE {
    sub sample() {}
}

task TAKES {
    sub run(n: int) {}
}

task GIVES {
    sub run() -> int {
        return 1;
    }
}

task CALLED {
    sub run() {}

    sub again() {
        run();
    }
}

sub pulse() once {
    commit {
        @asm TC ALARM;
    }
}

task LIGHT {
    sub run() {
        commit pulse();
    }
}

task BLINK {
    sub run() once {}
}

state main () {
    done;
}
