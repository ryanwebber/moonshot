// `sin` and `cos` of an angle, as Luminary's QUICTRIG takes a CDU's sines and cosines: single
// precision, in basic code, so a job, a task or an abort program's job can call them. The angle is
// an `sp<B-1, rev>`, half a revolution each way, as a CDU reads; the result an `sp<B0>`, within 2
// units of its last bit, with ±1 as 16383/16384. An angle at another scale, or without `rev`, is
// an error until converted with `as`.
//
// The program has `SPSIN` (32 words of bank 03, and TEMK and SQ in erasable) only when it calls
// it, and a job holds INHINT for the call, as the routine keeps its state in TEMK and SQ; the build
// report counts both. A 30-degree pitch, as a CDU angle: its sine is a half and its cosine √3/2.

const PITCH: sp<B-1, rev> = ~0.0833333rev; // 30 degrees
const CLOSE: sp<B0> = ~0.0002; // about 3 units of the last bit
const ROOT3_2: sp<B0> = ~0.8660254;

state main () {
    let s = sin(PITCH);
    let c = cos(PITCH);
    if abs(s - 0.5) > CLOSE or abs(c - ROOT3_2) > CLOSE {
        goto $tests::fail(code: 1);
    }
    // Sine is odd and cosine even.
    if sin(-PITCH) != -s or cos(-PITCH) != c {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}
