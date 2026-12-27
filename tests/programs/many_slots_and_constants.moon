// More than eight constants, and more than eight slots in one workspace: yaYUL reads an
// address offset like `+ 10` as octal, so emit must write offsets past 7 as `+ 10D`.
// expect: ASSRTVAL = 4095
state main () [] {
    let a0: int = 1;
    let a1: int = 2;
    let a2: int = 4;
    let a3: int = 8;
    let a4: int = 16;
    let a5: int = 32;
    let a6: int = 64;
    let a7: int = 128;
    let a8: int = 256;
    let a9: int = 512;
    let a10: int = 1024;
    let a11: int = 2048;
    $tests::exit_with(value: a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11);
    done;
}
