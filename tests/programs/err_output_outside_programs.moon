// Only a root some program lists commands an output: MAIN, in none, would go on commanding the
// engine through an abort.
// expect-error: error[E0917]: `MAIN` commands the engine (`$dps::engine_on` and `engine_off`), but no program lists it
state main () {
    $dps::engine_on();
    done;
}
