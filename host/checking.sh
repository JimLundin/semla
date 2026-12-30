#!/bin/sh
# Checks the compiler made by host/itself.sh, including programs it must refuse.
#
#     NODE=node host/checking.sh DIRECTORY

set -eu
out=$(realpath "$1")
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
ln -s "$root/compiler/library" "$work/library"
cd "$work"

run() {
  echo "$2" | "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
}

# Errors are printed by the program. A successful Node exit alone says nothing about the check.
refuse() {
  cat >wrong.fri
  run "$compiler" wrong >message
  if [ -e wrong.wasm ] || ! grep -Fq -- "$1" message || ! grep -Fq -- "--> $2" message; then
    echo "$compiler should have refused this program at $2 with $1" >&2
    cat wrong.fri message >&2
    exit 1
  fi
}

for compiler in "$out/by-ocaml.wasm" "$out/rostfri.wasm"; do
  refuse 'there is nothing called `missing`' wrong.fri:1:21 <<'EOF'
export main = () -> missing()
EOF
  refuse 'there are two labels called `price`' wrong.fri:1:23 <<'EOF'
Tea: (.price -> Int, .price -> String)
export main = () -> ()
EOF
  refuse 'has to be a function that takes no input' wrong.fri:1:8 <<'EOF'
export main = n -> n + 1
EOF
  refuse 'has to be a function that takes no input' wrong.fri:1:8 <<'EOF'
export main = 42
EOF
  refuse 'has to be a function that takes no input' wrong.fri:2:1 <<'EOF'
export main = () -> ()
test_price = n -> n
EOF
  refuse 'each side of `+` has to be `Number`' wrong.fri:2:21 <<'EOF'
export main = () -> ()
test_amount = () -> "tea" + 1
EOF
  echo 'export add = n -> n + 1' >prices.fri
  refuse 'each side of `+` has to be `Number`' prices.fri:1:19 <<'EOF'
from prices import add
export main = () -> add("tea")
EOF
  refuse 'nothing answers `Ask!`' wrong.fri:2:8 <<'EOF'
Ask!: () -> String
export main = () -> Ask!()
EOF
  refuse "can't have \`? String\`" wrong.fri:1:8 <<'EOF'
export main = () -> "no"?
EOF
  echo "$compiler refused invalid programs without writing wasm"
done

# Make both tools from source with the self-hosted compiler.
for tool in check graph; do
  run "$out/rostfri.wasm" "$root/compiler/$tool"
  test -s "$tool.wasm"
done
cat >calls.fri <<'EOF'
from terminal import Print!
keep = x -> x
down = n -> if n > 0 then down(n - 1) else n
test_word = () -> keep("tea")
unused = () -> 0
export main = () -> Print!(keep(down(2)))
EOF
run check.wasm calls >result
run graph.wasm calls >calls.dot
nodes=$(grep -c 'shape=' calls.dot)
grep -Fx "calls: nothing wrong, $nodes pieces of work" result
grep -Fq 'calls.main() -> () ! Print", shape=box' calls.dot
grep -Fq 'calls.test_word() -> String", shape=box' calls.dot
grep -Fq 'calls.keep(\"tea\") -> String' calls.dot
grep -Fq 'calls.keep(Int) -> Int' calls.dot
grep -Eq '^  (n[0-9]+) -> \1;$' calls.dot
if grep -q 'unused' calls.dot; then exit 1; fi
for compiler in check.wasm graph.wasm; do
  refuse 'each side of `+` has to be `Number`' wrong.fri:1:21 <<'EOF'
export main = () -> "tea" + 1
EOF
done
mv check.wasm graph.wasm "$out/"
echo "The checker and the graph agree on the example"
