// A program can name the stdlib's types and variants by module: `$pinball::Key`, the kind of
// request pinball hands the DSKY job, as a parameter, a `var`'s type and a pattern.
// expect: ASSRTVAL = 1234

sub code(key: $pinball::Key) -> int {
    return match key {
        $pinball::Key::Display => 1,
        $pinball::Key::Load => 2,
        $pinball::Key::Extended => 3,
        $pinball::Key::Program => 4,
        _ => 0,
    };
}

state main () {
    var key: $pinball::Key = $pinball::Key::Display;
    var total = code(key: key);
    key = $pinball::Key::Load;
    total = (total * 10) as int + code(key: key);
    total = (total * 10) as int + code(key: $pinball::Key::Extended);
    total = (total * 10) as int + code(key: $pinball::Key::Program);
    $tests::exit_with(value: total);
    done;
}
