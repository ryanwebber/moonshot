// The interpreter may yield between any two of its ops. So when another job can restart the
// program, interpreter code (`dp * dp`, `/` by a `dp`, `dot`, `cross`) can't run between a job's
// committed action and its save, nor in a sub called there: the restart would resume the job
// from its last save and run the action again. Before the action, or in the next state, it can.
// expect-error: error[E0922]: `dp * dp` after a committed action in `FIRE`
// expect-error: error[E0922]: `/` by a `dp` after a committed action in `FIRE`
// expect-error: error[E0922]: `dp * dp` after a committed action in `FIRE`
job FIRE (priority: 5) {
    state start () {
        let a: dp<B2> = 1.5;
        let before = a * a;
        commit pulse();
        let after = a * a;
        let q = saturate(a / a);
        let s = square(x: a);
        goto next(x: a);
    }

    state next (x: dp<B2>) {
        let y = x * x;
        done;
    }

    sub square (x: dp<B2>) -> dp<B4> {
        return x * x;
    }
}

job RETRY (priority: 9, on_error: OnError::Restart) {
    state start () {
        done;
    }
}

state main () {
    $core::start(FIRE);
    $core::start(RETRY);
    done;
}

sub pulse () once {
    var x: int = 0;
    commit {
        @asm CA (x);
        @asm TS (x);
    }
}
