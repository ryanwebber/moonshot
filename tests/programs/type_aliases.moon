// expect: ASSRTVAL = 21
// `type X = T;` names a type. Declarations are order-independent: `Rate` names `Speed`, which is
// declared after it, and `main` uses both before either.
state main () [] {
    let r: Rate = 2.5;
    let n: Count = twice(r: r) as Count;
    $tests::exit_with(value: n + 16);
    done;
}

type Rate = Speed;
type Count = int;

sub twice(r: Rate) -> Rate {
    return r + r;
}

type Speed = sp<B4>;
