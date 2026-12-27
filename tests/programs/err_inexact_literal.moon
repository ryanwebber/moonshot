// A literal its type can't hold exactly is an error: an sp<B9> has steps of 1/32, so 0.3 is
// between 0.28125 and 0.3125. A `~` in front accepts the nearest value. A literal converted to
// its place's unit counts the same: 15 ms is 1.5 cs. So does one in `*` or `/` that takes the
// smallest scale that holds it: 0.1 is an sp<B-3>.
// expect-error: 10:21 error[E0209]: `0.3` isn't exact as an `sp<B9>`: the nearest values are 0.28125 and 0.3125
// expect-error: 11:21 error[E0209]: `-0.3` isn't exact as an `sp<B9>`: the nearest values are -0.3125 and -0.28125
// expect-error: 12:26 error[E0209]: `15ms` isn't exact as an `sp<B14, cs>`: the nearest values are 1cs and 2cs
// expect-error: 14:30 error[E0209]: `0.1` isn't exact as an `sp<B-3>`: the nearest values are 0.09999847412109375 and 0.100006103515625
state main () [] {
    let a: sp<B9> = 0.3;
    let b: sp<B9> = -0.3;
    let t: sp<B14, cs> = 15ms;
    let ok: sp<B9> = ~0.3;
    let tenth: sp<B9> = ok * 0.1;
    let fine: sp<B9> = -~0.3 + ok;
    done;
}
