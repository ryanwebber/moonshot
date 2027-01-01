// A pad var is made of numbers, since every word the ground loads must be a value of its type:
// no `bool`, enum, `Option`, handle or ranged number, in a record either.
// expect-error: 9:9 error[E0141]: `pad var armed` can't be of type `bool`: the ground can load words that are no `bool`
// expect-error: 10:9 error[E0141]: `pad var site` can't be of type `Site`, which holds a `Mode`: the ground can load words that are no `Mode`
// expect-error: 11:9 error[E0141]: `pad var throttle` can't be of type `sp<B0> in 0.25..0.75`: the ground can load words that are no `sp<B0> in 0.25..0.75`
// expect-error: 12:9 error[E0141]: `pad var fallback` can't be of type `Option<dp<B28, cs>>`: the ground can load words that are no `Option<dp<B28, cs>>`
enum Mode { Auto, Manual }
type Site = { at: vec<dp<B24, m>>, mode: Mode };
pad var armed: bool;
pad var site: Site;
pad var throttle: sp<B0> in 0.25..0.75;
pad var fallback: Option<time>;
pad var TLAND: time;
state main () {
    done;
}
