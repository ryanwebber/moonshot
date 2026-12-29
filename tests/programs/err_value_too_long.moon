// A value is at most 255 words: a module-level `var`, a local, a parameter and a return value.
// expect-error: error[E0136]: `log` is a `Option<Log>`, which is 289 words
// expect-error: error[E0136]: `l` is a `Log`, which is 288 words
// expect-error: error[E0136]: `nothing` returns a `Option<Log>`, which is 289 words
// expect-error: error[E0136]: `copy` is a `Option<Log>`, which is 289 words
type Block = { a: vec<dp<B1>>, b: vec<dp<B1>>, c: vec<dp<B1>>, d: vec<dp<B1>>, e: vec<dp<B1>>, f: vec<dp<B1>>, g: vec<dp<B1>>, h: vec<dp<B1>> };
type Log = { a: Block, b: Block, c: Block, d: Block, e: Block, f: Block };

var log: Option<Log> = None;

sub keep(l: Log) {
}

sub nothing() -> Option<Log> {
    return None;
}

state main () {
    let copy = log;
    done;
}
