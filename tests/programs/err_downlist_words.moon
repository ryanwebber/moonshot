// A downlist slot sends its words whole: the var, or the field, must be as many words as the
// slot's pairs hold, or one word for a slot's single word. RN is three pairs, a position; TTF8
// is one, a dp; CDUXD is one word.
// expect-error: error[E0142]: `n` is 1 word, and `TTF8` sends 2 words
// expect-error: error[E0142]: `nav.at` is 2 words, and `RN` sends 6 words
// expect-error: error[E0142]: `nav.at` is 2 words, and `CDUXD` sends 1 word
type Nav = { r: vec<dp<B24, m>>, at: time };

var n: int = 0;
var nav: Nav = Nav { r: [0.0m, 0.0m, 0.0m], at: 0cs };

downlist {
    TTF8: n,
    RN: nav.at,
    VN: nav.r,
    CDUXD: nav.at,
}

state main () {
    n = 1;
    done;
}
