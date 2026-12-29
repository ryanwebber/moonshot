// A task may store to a module-level `var` of a word or two, which a job reads with one `DCA`
// that the task's end save can't come between. A longer one could be read torn: half before
// the save, half after.
// expect-error: error[E0919]: task `SAMPLER` stores to `fix`, which is 3 words
type Fix = { at: time, ok: bool };

var fix: Fix = Fix { at: 0cs, ok: false };
var short: Option<sp<B9, m/s>> = None;

task SAMPLER (every: 2cs) {
    sub run() {
        fix = Fix { at: $clock::now(), ok: true };
        short = Some(1.0m/s);
    }
}

state main () {
    $core::arm(SAMPLER, at: $clock::now());
    goto $tests::pass;
}
