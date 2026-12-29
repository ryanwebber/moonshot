// A program bigger than a bank: 72 states, each with an arm, over 150 restart points, so its code
// fills one bank and goes on in the next, six banks in all, and the resume table goes in the
// last, with `mix`. Every state calls `mix`, so most calls are far, and so is each goto to a state
// in another bank; a restart resumes through the table at a point in any bank. A GOJAM anywhere
// redoes the step it was in, from the state's parameter, so the sum comes out the same.
// expect: TESTW0 = 2628
// restart-at: s40.entry, hit 1, after 16 cycles    # in its far call to `mix`
// restart-at: s45.then.stepped.entry, hit 1    # resumed from another bank's table
// restart-at: s70.entry, hit 1, after 4 cycles
state main () {
    goto s01(acc: 0);
}

sub mix(acc: int, k: int) -> int {
    return acc + k;
}

state step0 () exits { stepped, } {
    exit stepped;
}

state step1 () exits { stepped, } {
    exit stepped;
}

state step2 () exits { stepped, } {
    exit stepped;
}

state step3 () exits { stepped, } {
    exit stepped;
}

state step4 () exits { stepped, } {
    exit stepped;
}

state step5 () exits { stepped, } {
    exit stepped;
}

state step6 () exits { stepped, } {
    exit stepped;
}

state step7 () exits { stepped, } {
    exit stepped;
}

state s01 (acc: int) {
    let next = mix(acc: acc, k: 1);
    goto step1 then goto s02(acc: next);
}

state s02 (acc: int) {
    let next = mix(acc: acc, k: 2);
    goto step2 then goto s03(acc: next);
}

state s03 (acc: int) {
    let next = mix(acc: acc, k: 3);
    goto step3 then goto s04(acc: next);
}

state s04 (acc: int) {
    let next = mix(acc: acc, k: 4);
    goto step4 then goto s05(acc: next);
}

state s05 (acc: int) {
    let next = mix(acc: acc, k: 5);
    goto step5 then goto s06(acc: next);
}

state s06 (acc: int) {
    let next = mix(acc: acc, k: 6);
    goto step6 then goto s07(acc: next);
}

state s07 (acc: int) {
    let next = mix(acc: acc, k: 7);
    goto step7 then goto s08(acc: next);
}

state s08 (acc: int) {
    let next = mix(acc: acc, k: 8);
    goto step0 then goto s09(acc: next);
}

state s09 (acc: int) {
    let next = mix(acc: acc, k: 9);
    goto step1 then goto s10(acc: next);
}

state s10 (acc: int) {
    let next = mix(acc: acc, k: 10);
    goto step2 then goto s11(acc: next);
}

state s11 (acc: int) {
    let next = mix(acc: acc, k: 11);
    goto step3 then goto s12(acc: next);
}

state s12 (acc: int) {
    let next = mix(acc: acc, k: 12);
    goto step4 then goto s13(acc: next);
}

state s13 (acc: int) {
    let next = mix(acc: acc, k: 13);
    goto step5 then goto s14(acc: next);
}

state s14 (acc: int) {
    let next = mix(acc: acc, k: 14);
    goto step6 then goto s15(acc: next);
}

state s15 (acc: int) {
    let next = mix(acc: acc, k: 15);
    goto step7 then goto s16(acc: next);
}

state s16 (acc: int) {
    let next = mix(acc: acc, k: 16);
    goto step0 then goto s17(acc: next);
}

state s17 (acc: int) {
    let next = mix(acc: acc, k: 17);
    goto step1 then goto s18(acc: next);
}

state s18 (acc: int) {
    let next = mix(acc: acc, k: 18);
    goto step2 then goto s19(acc: next);
}

state s19 (acc: int) {
    let next = mix(acc: acc, k: 19);
    goto step3 then goto s20(acc: next);
}

state s20 (acc: int) {
    let next = mix(acc: acc, k: 20);
    goto step4 then goto s21(acc: next);
}

state s21 (acc: int) {
    let next = mix(acc: acc, k: 21);
    goto step5 then goto s22(acc: next);
}

state s22 (acc: int) {
    let next = mix(acc: acc, k: 22);
    goto step6 then goto s23(acc: next);
}

state s23 (acc: int) {
    let next = mix(acc: acc, k: 23);
    goto step7 then goto s24(acc: next);
}

state s24 (acc: int) {
    let next = mix(acc: acc, k: 24);
    goto step0 then goto s25(acc: next);
}

state s25 (acc: int) {
    let next = mix(acc: acc, k: 25);
    goto step1 then goto s26(acc: next);
}

state s26 (acc: int) {
    let next = mix(acc: acc, k: 26);
    goto step2 then goto s27(acc: next);
}

state s27 (acc: int) {
    let next = mix(acc: acc, k: 27);
    goto step3 then goto s28(acc: next);
}

state s28 (acc: int) {
    let next = mix(acc: acc, k: 28);
    goto step4 then goto s29(acc: next);
}

state s29 (acc: int) {
    let next = mix(acc: acc, k: 29);
    goto step5 then goto s30(acc: next);
}

state s30 (acc: int) {
    let next = mix(acc: acc, k: 30);
    goto step6 then goto s31(acc: next);
}

state s31 (acc: int) {
    let next = mix(acc: acc, k: 31);
    goto step7 then goto s32(acc: next);
}

state s32 (acc: int) {
    let next = mix(acc: acc, k: 32);
    goto step0 then goto s33(acc: next);
}

state s33 (acc: int) {
    let next = mix(acc: acc, k: 33);
    goto step1 then goto s34(acc: next);
}

state s34 (acc: int) {
    let next = mix(acc: acc, k: 34);
    goto step2 then goto s35(acc: next);
}

state s35 (acc: int) {
    let next = mix(acc: acc, k: 35);
    goto step3 then goto s36(acc: next);
}

state s36 (acc: int) {
    let next = mix(acc: acc, k: 36);
    goto step4 then goto s37(acc: next);
}

state s37 (acc: int) {
    let next = mix(acc: acc, k: 37);
    goto step5 then goto s38(acc: next);
}

state s38 (acc: int) {
    let next = mix(acc: acc, k: 38);
    goto step6 then goto s39(acc: next);
}

state s39 (acc: int) {
    let next = mix(acc: acc, k: 39);
    goto step7 then goto s40(acc: next);
}

state s40 (acc: int) {
    let next = mix(acc: acc, k: 40);
    goto step0 then goto s41(acc: next);
}

state s41 (acc: int) {
    let next = mix(acc: acc, k: 41);
    goto step1 then goto s42(acc: next);
}

state s42 (acc: int) {
    let next = mix(acc: acc, k: 42);
    goto step2 then goto s43(acc: next);
}

state s43 (acc: int) {
    let next = mix(acc: acc, k: 43);
    goto step3 then goto s44(acc: next);
}

state s44 (acc: int) {
    let next = mix(acc: acc, k: 44);
    goto step4 then goto s45(acc: next);
}

state s45 (acc: int) {
    let next = mix(acc: acc, k: 45);
    goto step5 then goto s46(acc: next);
}

state s46 (acc: int) {
    let next = mix(acc: acc, k: 46);
    goto step6 then goto s47(acc: next);
}

state s47 (acc: int) {
    let next = mix(acc: acc, k: 47);
    goto step7 then goto s48(acc: next);
}

state s48 (acc: int) {
    let next = mix(acc: acc, k: 48);
    goto step0 then goto s49(acc: next);
}

state s49 (acc: int) {
    let next = mix(acc: acc, k: 49);
    goto step1 then goto s50(acc: next);
}

state s50 (acc: int) {
    let next = mix(acc: acc, k: 50);
    goto step2 then goto s51(acc: next);
}

state s51 (acc: int) {
    let next = mix(acc: acc, k: 51);
    goto step3 then goto s52(acc: next);
}

state s52 (acc: int) {
    let next = mix(acc: acc, k: 52);
    goto step4 then goto s53(acc: next);
}

state s53 (acc: int) {
    let next = mix(acc: acc, k: 53);
    goto step5 then goto s54(acc: next);
}

state s54 (acc: int) {
    let next = mix(acc: acc, k: 54);
    goto step6 then goto s55(acc: next);
}

state s55 (acc: int) {
    let next = mix(acc: acc, k: 55);
    goto step7 then goto s56(acc: next);
}

state s56 (acc: int) {
    let next = mix(acc: acc, k: 56);
    goto step0 then goto s57(acc: next);
}

state s57 (acc: int) {
    let next = mix(acc: acc, k: 57);
    goto step1 then goto s58(acc: next);
}

state s58 (acc: int) {
    let next = mix(acc: acc, k: 58);
    goto step2 then goto s59(acc: next);
}

state s59 (acc: int) {
    let next = mix(acc: acc, k: 59);
    goto step3 then goto s60(acc: next);
}

state s60 (acc: int) {
    let next = mix(acc: acc, k: 60);
    goto step4 then goto s61(acc: next);
}

state s61 (acc: int) {
    let next = mix(acc: acc, k: 61);
    goto step5 then goto s62(acc: next);
}

state s62 (acc: int) {
    let next = mix(acc: acc, k: 62);
    goto step6 then goto s63(acc: next);
}

state s63 (acc: int) {
    let next = mix(acc: acc, k: 63);
    goto step7 then goto s64(acc: next);
}

state s64 (acc: int) {
    let next = mix(acc: acc, k: 64);
    goto step0 then goto s65(acc: next);
}

state s65 (acc: int) {
    let next = mix(acc: acc, k: 65);
    goto step1 then goto s66(acc: next);
}

state s66 (acc: int) {
    let next = mix(acc: acc, k: 66);
    goto step2 then goto s67(acc: next);
}

state s67 (acc: int) {
    let next = mix(acc: acc, k: 67);
    goto step3 then goto s68(acc: next);
}

state s68 (acc: int) {
    let next = mix(acc: acc, k: 68);
    goto step4 then goto s69(acc: next);
}

state s69 (acc: int) {
    let next = mix(acc: acc, k: 69);
    goto step5 then goto s70(acc: next);
}

state s70 (acc: int) {
    let next = mix(acc: acc, k: 70);
    goto step6 then goto s71(acc: next);
}

state s71 (acc: int) {
    let next = mix(acc: acc, k: 71);
    goto step7 then goto s72(acc: next);
}

state s72 (acc: int) {
    $tests::set_raw(slot: 0, value: mix(acc: acc, k: 72));
    done;
}
