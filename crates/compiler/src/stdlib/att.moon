// The attitude maths on the CDUs (docs/proposals/hardware.md 5.3), in basic code on `sin` and `cos`
// of an `sp` (Luminary's SPSIN and SPCOS). x, y and z are the outer, inner and middle gimbal angles,
// CDUX, CDUY and CDUZ.

// The DAP's gimbal-to-body elements, Luminary's GPMATRIX (T4RUPT_PROGRAM.agc:1318-1361): the ones
// of the gimbal-to-body matrix that aren't 0 or 1.
type Gp = { m11: sp<B0>, m21: sp<B0>, m31: sp<B0>, m22: sp<B0>, m32: sp<B0> };

// Rates or errors about the body axes, P (X), Q (Y) and R (Z).
type Body = { p: $imu::Angle, q: $imu::Angle, r: $imu::Angle };

// m11 = sin z, m21 = cos z cos x, m31 = -cos z sin x, m22 = sin x, m32 = cos x.
sub gimbal_to_body(cdus: $imu::Cdus) -> Gp {
    let sx = sin(cdus.x);
    let cx = cos(cdus.x);
    let cz = cos(cdus.z);
    return Gp { m11: sin(cdus.z), m21: (cz * cx) as sp<B0>, m31: -((cz * sx) as sp<B0>), m22: sx, m32: cx };
}

// A CDU difference (desired - current, or a change over a cycle, each `wrap(a - b)`) in body axes,
// as DAPIDLER (DAPIDLER_PROGRAM.agc:280-320) and the P axis (P-AXIS_RCS_AUTOPILOT.agc:189-240) turn
// them: p = d.x + m11 d.y, q = m21 d.y + m22 d.z, r = m31 d.y + m32 d.z. Each sum saturates, as
// DAPIDLER's OVERSUB2 pins it.
sub to_body(m: Gp, d: $imu::Cdus) -> Body {
    return Body {
        p: saturate(d.x + m.m11 * d.y) as $imu::Angle,
        q: saturate(m.m21 * d.y + m.m22 * d.z) as $imu::Angle,
        r: saturate(m.m31 * d.y + m.m32 * d.z) as $imu::Angle,
    };
}

// The stable-member-to-navigation-base matrix, Luminary's XNB from FLESHPOT
// (POWERED_FLIGHT_SUBROUTINES.agc:327-420), Rx(x) Rz(z) Ry(y): row i is body axis i in
// stable-member coordinates. Built from the `sp` sines, as QUICTRIG gives SERVICER's LR path its
// sines (SERVICER207.agc:1235-1250), so its bits are SPSIN's. `smnb * v` is CDU*SMNB and
// `transpose(smnb) * v` CDU*NBSM. A sum of two products, which the sines' error could take past 1, saturates.
sub smnb(cdus: $imu::Cdus) -> mat<dp<B1>> {
    let sx = sin(cdus.x);
    let cx = cos(cdus.x);
    let sy = sin(cdus.y);
    let cy = cos(cdus.y);
    let sz = sin(cdus.z);
    let cz = cos(cdus.z);
    return [
        [times(a: cy, b: cz), sz as dp<B1>, -times(a: sy, b: cz)],
        [
            saturate(times(a: sx, b: sy) - times3(a: cx, b: sz, c: cy)),
            times(a: cx, b: cz),
            saturate(times3(a: cx, b: sz, c: sy) + times(a: sx, b: cy)),
        ],
        [
            saturate(times3(a: sx, b: sz, c: cy) + times(a: cx, b: sy)),
            -times(a: sx, b: cz),
            saturate(times(a: cx, b: cy) - times3(a: sx, b: sz, c: sy)),
        ],
    ];
}

// a b and a b c, single precision (`MP`), widened to B1 so that two of them add.
sub times(a: sp<B0>, b: sp<B0>) -> dp<B1> {
    return (a * b) as dp<B1>;
}

sub times3(a: sp<B0>, b: sp<B0>, c: sp<B0>) -> dp<B1> {
    return times(a: (a * b) as sp<B0>, b: c);
}
