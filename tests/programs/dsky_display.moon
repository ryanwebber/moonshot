// $dsky::display shows a verb and noun as if the crew keyed them, without flashing: V06 N36
// shows the clock.
// expect-dsky: VERB 06
// expect-dsky: NOUN 36
// expect-dsky: R1 +00000
// expect-lights: none

state main () {
    $dsky::display(verb: 6, noun: 36);
    goto wait(for: 1s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
