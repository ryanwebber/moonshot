// A value is at most 255 words: a module-level `var`, a local, a parameter, a return value, and
// any value an expression makes on the way, such as a record that is only read a field of.
// expect-error: error[E0136]: `log` is a `Option<Log>`, which is 289 words
// expect-error: error[E0136]: `l` is a `Log`, which is 288 words
// expect-error: error[E0136]: `nothing` returns a `Option<Log>`, which is 289 words
// expect-error: error[E0136]: this is a `Log`, which is 288 words
// expect-error: error[E0136]: `copy` is a `Option<Log>`, which is 289 words
// expect-error: error[E0136]: this is a `Log`, which is 288 words
type Block = { a: vec<dp<B1>>, b: vec<dp<B1>>, c: vec<dp<B1>>, d: vec<dp<B1>>, e: vec<dp<B1>>, f: vec<dp<B1>>, g: vec<dp<B1>>, h: vec<dp<B1>> };
type Log = { a: Block, b: Block, c: Block, d: Block, e: Block, f: Block };

var log: Option<Log> = None;

sub keep(l: Log) {
}

sub nothing() -> Option<Log> {
    return None;
}

sub last(b: Block) -> dp<B1> {
    return Log { a: b, b: b, c: b, d: b, e: b, f: b }.f.h[2];
}

state main () {
    let copy = log;
    let z: vec<dp<B1>> = [0.0, 0.0, 0.0];
    let b = Block { a: z, b: z, c: z, d: z, e: z, f: z, g: z, h: z };
    let first = Log { a: b, b: b, c: b, d: b, e: b, f: b }.a;
    done;
}
