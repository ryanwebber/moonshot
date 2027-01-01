// Keys faster than the key bucket: 21 keys at the crew's fastest, 0.2 s apart. Pinball takes 8 at
// once and then one each 108 cs; the rest wait on the queue, and none is lost: the load keeps
// both words (V24 goes on to V22 for R2, as Luminary's does), and no OPR ERR lights.
// keys: V24N40E +12345E -00042E
// max-time: 30s
// expect-dsky: VERB 22
// expect-dsky: NOUN 40
// expect-dsky: R1 +12345
// expect-dsky: R2 -00042
// expect-lights: none
// expect: TESTW0 = 1
// expect: TESTW1 = 1

type Word = dp<B28> in -99999 .. 99999;

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: Some(0 as Word));
        $dsky::set(register: 2, value: Some(0 as Word));
        $dsky::set(register: 3, value: None);
        return true;
    }
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    if number != 40 {
        return false;
    }
    match $dsky::keyed(register: 1) {
        Some(v) => { if v == 12345 { $tests::set_raw(slot: 0, value: 1); } }
        None => {}
    }
    match $dsky::keyed(register: 2) {
        Some(v) => { if v == -42 { $tests::set_raw(slot: 1, value: 1); } }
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
    goto wait(for: 25s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
