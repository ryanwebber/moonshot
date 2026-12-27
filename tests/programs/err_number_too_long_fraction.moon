// Leading zeros count: this has 40 digits, though its value needs only 38. It used to panic.
// expect-error: error[E0005]: `0.0000076293944744065811391919851303100586` has too many digits
state main () [] {
    var a: dp<B-16> = 0.0000076293944744065811391919851303100586;
    done;
}
