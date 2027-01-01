// expect: ASSRTVAL = 4213
// Another module's enum and its variants: `$pinball::Key` as a type (a parameter, a return, an
// alias, a local and an `Option` payload), and `$pinball::Key::Load` as a value and a pattern.
type Key = $pinball::Key;

state main () {
    let k: $pinball::Key = $pinball::Key::Load;
    let later: Option<$pinball::Key> = Some(after(key: k));
    var total: int = (digit(key: k) * 1000) as int;
    match later {
        Some(n) => { total = (total + digit(key: n) * 100) as int; }
        None => alarm(0o1),
    }
    let idle: Key = $pinball::Key::Idle;
    if idle == $pinball::Key::Idle and k != idle {
        total = total + 10 + digit(key: $pinball::Key::Display);
    }
    total = total + 2;
    $tests::exit_with(value: total);
    done;
}

sub digit(key: Key) -> int {
    return match key {
        $pinball::Key::Idle => 0,
        $pinball::Key::Display => 1,
        $pinball::Key::Load => 4,
        _ => 2,
    };
}

sub after(key: $pinball::Key) -> $pinball::Key {
    return match key {
        $pinball::Key::Load => $pinball::Key::Extended,
        _ => key,
    };
}
