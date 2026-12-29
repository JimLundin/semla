#!/bin/sh
# Lets the compiler in `compiler/` compile itself, and checks that what comes out compiles itself to the same bytes.
#
#     NODE=node host/itself.sh [DIRECTORY]
#
# It needs a Node with stack switching and stringref, such as 27. The compiler is left in the directory.

set -eu
cd "$(dirname "$0")/.."
dune build bin
out=${1:-$(mktemp -d)}
rostfri=$PWD/_build/default/bin/main.exe
run="${NODE:-node} --stack-size=30000 --wasm-wasmfx --wasm-stringref $PWD/host/run.mjs"
cd compiler
"$rostfri" wasm compile.fri >/dev/null
mv compile.wasm "$out/by-ocaml.wasm"
echo compile | $run "$out/by-ocaml.wasm"
mv compile.wasm "$out/rostfri.wasm"
echo compile | $run "$out/rostfri.wasm" >/dev/null
cmp compile.wasm "$out/rostfri.wasm"
rm compile.wasm
echo "The compiler compiles itself to the same file: $out/rostfri.wasm"
