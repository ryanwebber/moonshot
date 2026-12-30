// expect-error: error[E0305]: this `TS` can overflow, and its skip goes into the middle of an instruction
// expect-error: error[E0305]: this `CCS` can skip 1 word, into the middle of an instruction
// An `AD` can overflow, and on an overflow `TS` skips the next word: in `bump` that is the first
// of the two-word `EXTEND QXCH` that takes back its return address. A `CCS` goes to one of the
// next four words, and the second of them is inside the two-word `DCA` that `goto $tests::pass`
// starts with.
sub bump(n: int) {
    var x: int = n;
    @asm(effect: repeatable) AD (x);
    @asm(effect: repeatable) TS (x);
}

state main () {
    var y: int = 3;
    bump(n: y);
    @asm(effect: repeatable) CCS (y);
    goto $tests::pass;
}
