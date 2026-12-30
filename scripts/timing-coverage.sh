#!/bin/sh
# Lists what no run of the program tests reached (proposal timing, 5.5): each program's segments
# and, with --pieces, its pieces and yields that switched jobs, that every one of its runs left
# unmeasured. Each run of `cargo test -p moonshot --test programs` writes its coverage to
# target/tmp/timing/programs, which each test run empties first.
#
# Usage: scripts/timing-coverage.sh [--pieces] [DIR]
#   DIR defaults to <repo>/target/tmp/timing/programs. Needs jq.

set -eu

repo=$(cd "$(dirname "$0")/.." && pwd)
pieces=false
if [ "${1:-}" = "--pieces" ]; then
    pieces=true
    shift
fi
dir=${1:-"$repo/target/tmp/timing/programs"}
if ! ls "$dir"/*.json >/dev/null 2>&1; then
    echo "no coverage in $dir: run cargo test -p moonshot --test programs first" >&2
    exit 1
fi

# A program's runs are its own, unpoisoned, restart, verified and verified restart runs.
jq -rs --argjson pieces "$pieces" '
  def program: sub("-(unpoisoned|restart[0-9]+|verified(-restart[0-9]+)?)$"; "");
  def items:
    (.segments[] | {what: "segment \(.segment)", measured})
    , (if $pieces then (.pieces[] | {what: "piece \(.from) → \(.to)", measured}), (.yields[] | {what: "yield \(.yield)", measured})
       else empty end);
  [.[] | (.run | program) as $p | items | . + {program: $p}]
  | group_by([.program, .what])
  | map(select(all(.[]; .measured == null)) | "\(.[0].program): \(.[0].what)")
  | .[]
' "$dir"/*.json
