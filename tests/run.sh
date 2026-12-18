#!/usr/bin/env bash
# Native physics tests with gfortran, then a headless run of the WebAssembly build in Node.
set -euo pipefail
cd "$(dirname "$0")/.."
B=build/native
mkdir -p "$B"
for f in gfx font icons elements sim; do
  gfortran -O2 -c -fno-range-check -J "$B" "src/$f.f90" -o "$B/$f.o"
done
gfortran -O2 -I "$B" tests/test_sim.f90 "$B"/gfx.o "$B"/elements.o "$B"/sim.o -o "$B/test_sim"
"$B/test_sim"
if [ -f docs/particle95.wasm ]; then
  mkdir -p build/shots
  node tests/headless.mjs build/shots
fi
