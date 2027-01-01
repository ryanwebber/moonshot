// V25 N40 E loads a program's noun: three decimal words, which `load` keeps; V06 N40 E shows them.
// A register's sign is keyed first, then all five digits. The 35 keys go a second apart, the key
// bucket's sustained pace (runtime/pinball/pinball.agc): at 0.2 s they would overflow the queue.
// keys: V25N40E +12345E -00042E +00007E V06N40E
// key-gap: 1s
// max-time: 45s
// expect-dsky: VERB 06
// expect-dsky: NOUN 40
// expect-dsky: R1 +12345
// expect-dsky: R2 -00042
// expect-dsky: R3 +00007
// expect-lights: none

type Word = dp<B28> in -99999 .. 99999;

var x: Word = 0;
var y: Word = 0;
var z: Word = 0;

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: Some(x));
        $dsky::set(register: 2, value: Some(y));
        $dsky::set(register: 3, value: Some(z));
        return true;
    }
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    if number != 40 {
        return false;
    }
    match $dsky::keyed(register: 1) {
        Some(v) => { x = v; }
        None => {}
    }
    match $dsky::keyed(register: 2) {
        Some(v) => { y = v; }
        None => {}
    }
    match $dsky::keyed(register: 3) {
        Some(v) => { z = v; }
        None => {}
    }
    return true;
}

sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    $dsky::oper_err();
    done;
}

state main () {
    goto wait(for: 40s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
