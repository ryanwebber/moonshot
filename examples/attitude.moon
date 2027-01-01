// The attitude maths on the CDUs, the stdlib's `$att` (docs/proposals/hardware.md 5.3), on `sin`
// and `cos` of an `sp`. x, y and z are the outer, inner and middle gimbal angles.
//
// - `$att::gimbal_to_body(cdus)` gives the DAP's gimbal-to-body elements, Luminary's GPMATRIX,
//   which T4RUPT runs 4 times a second: basic code, so a task runs it.
// - `$att::to_body(m, d)` turns a CDU difference, such as the attitude error, into the body axes
//   P, Q and R, as DAPIDLER does, each sum saturating.
// - `$att::smnb(cdus)` is the stable-member-to-navigation-base matrix, FLESHPOT's XNB: `smnb * v`
//   takes a stable-member vector to body axes, one `MXV`, so in a job.
//
// Here the IMU's CDUs read zero, so the body axes are the stable member's: the error in body axes
// is the CDU error, and `smnb` is the identity to a unit of its last bit.

type Cdus = $imu::Cdus;

// The attitude to hold, as CDU angles.
const DESIRED: $imu::Angle = 0.0078125rev; // 2.8 degrees

var current: Cdus = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev }; // MAIN's: `$imu::cdus` runs in a job
var error_p: $imu::Angle = 0.0rev; // ATTITUDE's

// The DAP's cycle: the attitude error, desired less current, in body axes.
task ATTITUDE {
    sub run() {
        let now = current;
        let m = $att::gimbal_to_body(cdus: now);
        let d = Cdus { x: wrap(DESIRED - now.x), y: wrap(DESIRED - now.y), z: 0.0rev };
        error_p = $att::to_body(m: m, d: d).p;
    }
}

state main () {
    current = $imu::cdus();
    $task::schedule_at(which: ATTITUDE, time: $clock::now() + 1cs);
    goto wait(for: 2cs) then goto check;
}

state check () {
    // P is the outer gimbal's error plus sin z times the inner's, and z is zero.
    if abs(error_p - DESIRED) > 0.0001220703125rev {
        goto $tests::fail(code: 1);
    }
    // The navigation base's x axis, from the stable member's.
    let x: vec<dp<B1>> = [1.0, 0.0, 0.0];
    let body = $att::smnb(cdus: $imu::cdus()) * x;
    if abs(body[0] - 1.0) > 0.0001220703125 or abs(body[1]) > 0.0001220703125 {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}
