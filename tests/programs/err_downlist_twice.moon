// Each downlist slot takes one var, across every downlist block.
// expect-error: error[E0143]: `TTF8` is filled twice
var a: dp<B10, s> = 0.0s;
var b: dp<B10, s> = 0.0s;

downlist {
    TTF8: a,
}

downlist {
    TTF8: b,
}

state main () {
    a = 1.0s;
    done;
}
