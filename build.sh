#!/usr/bin/env bash
# Build Fortress: Fortran -> WebAssembly with LFortran + wasm-ld, output in docs/.
# Needs lfortran and wasm-ld on PATH, e.g.:
#   micromamba create -p ~/.local/share/fortran-wasm -c conda-forge lfortran lld
#   PATH=~/.local/share/fortran-wasm/bin:$PATH ./build.sh
set -euo pipefail
cd "$(dirname "$0")"

SRC="lfrt lfrt_str gfx font icons elements sim ui app"
OUT=build/wasm
mkdir -p "$OUT" docs

objs=()
for f in $SRC; do
  (cd "$OUT" && lfortran --fast --separate-compilation --target=wasm32-unknown-unknown \
      -c "../../src/$f.f90" -o "$f.o")
  objs+=("$OUT/$f.o")
done

wasm-ld --no-entry --allow-undefined --export-dynamic --strip-debug -O3 \
  -z stack-size=1048576 -o docs/fortress.wasm "${objs[@]}"

echo "built docs/fortress.wasm ($(stat -c %s docs/fortress.wasm) bytes)"
if command -v wasm-objdump >/dev/null; then
  imports=$(wasm-objdump -x -j Import docs/fortress.wasm | grep -c ' <- ' || true)
  echo "imports from JS: $imports"
  wasm-objdump -x -j Import docs/fortress.wasm | grep ' <- ' || true
fi
