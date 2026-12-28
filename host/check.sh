#!/bin/sh
# Runs the programs in test/wasm as wasm in Chrome, and compares what they print with what `rostfri run` prints.
#
#     CHROME=google-chrome host/check.sh
#
# It is no part of `dune test`, since it needs a Chrome that knows stack switching. Version 159 does.

set -eu
cd "$(dirname "$0")/.."
dune build
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp test/wasm/*.fri test/programs/points.fri "$work"
bad=0

for file in "$work"/*.fri; do
  name=$(basename "$file" .fri)
  if ! grep -q "^export main" "$file"; then continue; fi
  ./_build/default/bin/main.exe run "$file" >"$work/want" 2>&1 || true
  ./_build/default/bin/main.exe wasm "$file" >"$work/made"
  cat >"$work/$name.html" <<END
<pre></pre>
<script type="module">
const out = [];
let program;
const fail = () => { throw new WebAssembly.Exception(program.exports.fail, ["no"]); };
const world = { terminal: { Print: (value) => out.push(value) }, file: { Read: fail, Write: fail } };
const bytes = Uint8Array.from(atob("$(base64 -w0 "$work/$name.wasm")"), (sign) => sign.charCodeAt(0));
try {
  const texts = { builtins: ["js-string"], importedStringConstants: "'" };
  program = (await WebAssembly.instantiate(bytes, world, texts)).instance;
  program.exports.main();
} catch (why) {
  out.push("stopped: " + why);
}
document.querySelector("pre").textContent = "START\n" + out.join("\n") + "\nEND\n";
</script>
END
  "${CHROME:-google-chrome}" --headless --no-sandbox --js-flags=--wasm-wasmfx --virtual-time-budget=5000 --dump-dom \
    "file://$work/$name.html" 2>/dev/null |
    sed -n '/START/,/^END$/p;/^END$/q' | sed '1d;$d' | sed 's/&lt;/</g;s/&gt;/>/g;s/&amp;/\&/g' >"$work/got"
  if diff "$work/want" "$work/got"; then
    echo "$name: the same, $(head -1 "$work/made" | sed 's/.*: //')"
  else
    echo "$name: DIFFERENT"
    bad=1
  fi
done
exit "$bad"
