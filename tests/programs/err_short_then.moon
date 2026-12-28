// `then goto X(…);` stands for the one arm of a state with one exit that carries no values.
// expect-error: error[E0426]: `then goto …` stands for the one arm of a state with one exit, with no values, and `pick` has more
state main () {
    goto pick(n: 1) then goto main();
}

state pick (n: int) exits { big(v: int), small, } {
    if n > 1 {
        exit big(v: n);
    }
    exit small;
}
