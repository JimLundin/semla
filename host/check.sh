#!/bin/sh
# Runs the programs in test/wasm, the café and others as wasm in Chrome, and compares what they print with what `semla run` prints.
#
#     CHROME=google-chrome host/check.sh
#
# It is no part of `dune test`, since it needs a Chrome that knows stack switching and stringref. Version 159 does.

set -eu
cd "$(dirname "$0")/.."
root=$PWD
dune build
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
cp "$docs"/test/wasm/*.semla "$docs/examples/priced.semla" examples/*.txt "$work"
for name in calc lits main ors points sides solve sticks stock tasks words; do cp "$docs/test/programs/$name.semla" "$work"; done
for name in any_loud any_nested any_pick cell change close func load loud queue ranked remember same sell shape total tree ways; do
  cp "$docs/test/document/$name.semla" "$work"
done
# A number that isn't whole can't become wasm yet, so a large coffee costs a little more here.
sed 's/27\.5/28/' "$docs/examples/cafe.semla" >"$work/cafe.semla"
# The lexer reads itself.
cp "$docs/test/wasm/lexer.semla" "$work/source.txt"
semla=$PWD/_build/default/bin/main.exe
cd "$work"
files=$(for file in *.txt; do printf '"%s": "%s", ' "$file" "$(base64 -w0 "$file")"; done)
bad=0

for file in "$work"/*.semla; do
  name=$(basename "$file" .semla)
  if ! grep -q "^export main" "$file"; then continue; fi
  "$semla" run "$file" >"$work/want" 2>&1 || true
  "$semla" wasm "$file" >"$work/made"
  cat >"$work/$name.html" <<END
<pre></pre>
<script type="module">
const out = [];
let program;
const fail = () => { throw new WebAssembly.Exception(program.exports.fail, ["no"]); };
const files = { $files };
const bytes_of = (text) => Uint8Array.from(atob(text), (sign) => sign.charCodeAt(0));
const read = (name) => (name in files ? new TextDecoder().decode(bytes_of(files[name])) : fail());
const world = { terminal: { Print: (value) => out.push(value) }, file: { Read: read, Write: fail, Write_bytes: fail } };
const bytes = bytes_of("$(base64 -w0 "$work/$name.wasm")");
try {
  program = (await WebAssembly.instantiate(bytes, world)).instance;
  program.exports.main();
} catch (why) {
  out.push("stopped: " + why);
}
document.querySelector("pre").textContent = "START\n" + out.join("\n") + "\nEND\n";
</script>
END
  "${CHROME:-google-chrome}" --headless --no-sandbox "--js-flags=--wasm-wasmfx --wasm-stringref" --virtual-time-budget=5000 --dump-dom \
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
