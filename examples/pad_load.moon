// The pad load: the words the ground loads before a mission, which the program only reads or
// keeps up, never starts from. A `pad var` has no first value: the fresh start (PROGINIT) leaves
// it be, and so do restarts. `moonshot report` lists each one's address, E-bank, scale and
// unit, what the ground needs to load it, and a test loads each with a `// pad:` line, a value
// as a `var`'s first value would be written.
// `moonshot scenario` writes it into a NASSP scenario from Luminary099's words (docs/nassp.md, 4):
//   moonshot scenario examples/pad_load.moon --from LUMINARY.scn -o MOONSHOT.scn --pad REFSMMAT=refsmmat
//     --pad nav.position=lm.position --pad nav.velocity=lm.velocity --pad nav.at=lm.time
//     --pad site=site --pad TLAND=tland
// pad: REFSMMAT = [[0.0, 0.0, 1.0], [0.0, 1.0, 0.0], [-1.0, 0.0, 0.0]]
// pad: nav = NavState { position: [0.0m, 0.0m, 1_737_550.0m], velocity: [0.0m/s, 0.0m/s, -1.0m/s], at: 0cs }
// pad: site = [0.0m, 0.0m, 1_737_400.0m]
// pad: TLAND = 60_000cs
// expect: TESTW0 = 599
// expect: TESTW1 = 1696
// expect: TESTW2 = -15
type Rotation = mat<dp<B1>>;                 // REFSMMAT, scaled as Luminary's
type Position = vec<dp<B24, m>>;             // ±16,777 km, to 1/16 m
type NavState = {
    position: Position,
    velocity: vec<dp<B13, m/s>>,             // ±8192 m/s
    at:       time,
};

pad var REFSMMAT: Rotation;                  // read only: no writer
pad var nav: NavState;                       // SERVICER's, which keeps it up
pad var site: Position;
pad var TLAND: time;

job SERVICER(priority: 20) {
    state start () {
        goto integrate;
    }
}

// One pass of navigation, from the state vector the ground loaded.
state integrate () {
    let was = nav;
    let dv: vec<dp<B13, m/s>> = [0.0m/s, 0.0m/s, -0.5m/s];   // the pass's PIPA and gravity, elided
    nav = NavState { position: was.position, velocity: was.velocity + dv, at: was.at + 200cs };
    $tests::set_raw(slot: 2, value: saturate((nav.velocity[2] * 10 / 1m/s) as int));
    done;
}

state main () {
    $core::start(SERVICER);
    let to_go = wrap(TLAND - $clock::now());
    $tests::set_raw(slot: 0, value: saturate((to_go / 100) as int));
    let s: Position = saturate(REFSMMAT * site);             // the site in stable-member axes
    $tests::set_raw(slot: 1, value: saturate((s[0] / 1024 / 1m) as int));
    done;
}
