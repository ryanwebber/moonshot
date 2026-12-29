// A program is a bit in each job's and task's membership word, and P00 lists nothing, so there
// are at most 15 programs with P00.
// expect-error: error[E0914]: the program has 16 programs, with `P00`, but at most 15
program Q1(number: 1) {}

program Q2(number: 2) {}

program Q3(number: 3) {}

program Q4(number: 4) {}

program Q5(number: 5) {}

program Q6(number: 6) {}

program Q7(number: 7) {}

program Q8(number: 8) {}

program Q9(number: 9) {}

program Q10(number: 10) {}

program Q11(number: 11) {}

program Q12(number: 12) {}

program Q13(number: 13) {}

program Q14(number: 14) {}

program Q15(number: 15) {}

state main () {
    goto $program::select(next: Q1);
}
