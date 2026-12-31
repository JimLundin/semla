#!/bin/sh
# Test which edits preserve a definition within one version of the model.
#     NODE=node host/identity.sh PATH/TO/identity.wasm
set -eu
tool=$(realpath "$1")
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
ln -s "$docs/compiler/library" "$work/library"
cd "$work"

inspect() {
  printf '%s\n%s\n' "$1" "$2" | "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$tool"
}

identity() {
  inspect "$1" "$2" >result
  if ! grep -Eq '^@0( = |: )' result; then
    cat result >&2
    exit 1
  fi
  cat result
}

# The root, its dependency and their bindings all move and change names.
cat >first.semla <<'EOF_FIRST'
add = x -> x + 1
total = n -> [
    cost = add(n)
    cost * 2
]
EOF_FIRST
original=$(identity first total)
echo 'export bump = (value) -> value+1' >prices.semla
cat >moved.semla <<'EOF_MOVED'
import prices
# Outside the selected graph
unused = 10
export price = amount -> [
    more = amount |> prices.bump
    more * 2
]
EOF_MOVED
moved=$(identity moved price)
test "$original" = "$moved"
sed -i 's/import prices/from prices import bump/;s/prices.bump/bump/' moved.semla
direct=$(identity moved price)
test "$original" = "$direct"
sed -i 's/value+1/value-1/' prices.semla
edited=$(identity moved price)
test "$original" != "$edited"

cat >units.semla <<'EOF_UNITS'
identity = x -> x
bare = () -> identity()
explicit = () -> identity(())
pipe = () -> () |> identity
wrapped = () -> (()) |> identity
EOF_UNITS
unit=$(identity units bare)
for spelling in explicit pipe wrapped; do
  test "$unit" = "$(identity units "$spelling")"
done

# The position a name refers to matters, including inside a closure.
echo 'a = x -> y -> x
b = x -> y -> y' >captures.semla
outer=$(identity captures a)
inner=$(identity captures b)
test "$outer" != "$inner"

# Follow both members of a cycle once, regardless of declaration order.
cat >cycle.semla <<'EOF_CYCLE'
even = x -> if x == 0 then 1 else odd(x - 1)
odd = x -> if x == 0 then 0 else even(x - 1)
EOF_CYCLE
cycle=$(identity cycle even)
test "$(grep -c '^@' result)" = 2
cat >other.semla <<'EOF_OTHER'
b = n -> if n == 0 then 0 else a(n - 1)
a = n -> if n == 0 then 1 else n - 1 |> b
EOF_OTHER
renamed=$(identity other a)
test "$cycle" = "$renamed"
sed -i '1s/then 0/then 2/' other.semla
changed=$(identity other a)
test "$cycle" != "$changed"

cat >arms.semla <<'EOF_ARMS'
base = fee -> n -> n |> {
    { 0, 1 } -> fee
    ...x -> x + fee
}
pipe = cost -> {
    { 0, 1 } -> cost
    ...value -> value + cost
}
capture = fee -> {
    { 0, 1 } -> fee
    ...x -> fee + fee
}
ordinary = fee -> {
    { 0, 1 } -> fee
    x -> x + fee
}
reordered = fee -> {
    { 1, 0 } -> fee
    ...x -> x + fee
}
inc = n -> n + 1
dec = n -> n - 1
both = n -> n |> { 1 -> inc(n), 2 -> dec(n), 3? -> 7, 4? -> 8 }
swapped = n -> n |> { 4? -> 8, 2 -> dec(n), 3? -> 7, 1 -> inc(n) }
moved = n -> n |> { 4? -> 8, 2 -> inc(n), 3? -> 7, 1 -> dec(n) }
other_channel = n -> n |> { 1 -> inc(n), 2 -> dec(n), 3 -> 7, 4? -> 8 }
duplicate = { 0 -> 1, 0 -> 1 }
single = { 0 -> 1 }
EOF_ARMS
base=$(identity arms base)
pipe=$(identity arms pipe)
test "$base" = "$pipe"
test "$base" != "$(identity arms capture)"
test "$base" != "$(identity arms ordinary)"
test "$base" = "$(identity arms reordered)"
both=$(identity arms both)
test "$both" = "$(identity arms swapped)"
test "$both" != "$(identity arms moved)"
test "$both" != "$(identity arms other_channel)"
test "$(identity arms duplicate)" != "$(identity arms single)"

cat >fields.semla <<'EOF_FIELDS'
left = (.a = x, .b = y, ...rest) -> x - y
renamed = (.b = b, .a = a, ...other) -> a - b
right = (.b = b, .a = a, ...other) -> b - a
EOF_FIELDS
test "$(identity fields left)" = "$(identity fields renamed)"
test "$(identity fields left)" != "$(identity fields right)"

cat >order.semla <<'EOF_ORDER'
subtract = (.a = a, .b = b) -> a - b
first = n -> [
    a = n + 1
    b = a * 2
    (.a = a, .b = b) |> subtract
]
reversed = n -> [
    a = n + 1
    b = a * 2
    (.a = b, .b = a) |> subtract
]
choose = n -> if n > 0 then first else reversed
legacy = n -> choose(n)(n)
piped = n -> n |> (n |> choose)
EOF_ORDER
test "$(identity order first)" != "$(identity order reversed)"
test "$(identity order legacy)" != "$(identity order piped)"
grep -Fq '(apply inputs ' result

cat >wrap.semla <<'EOF_WRAP'
f = n -> if n == 0 then "empty"? else n
handle = n -> n |> f |> { x -> x, ? -> 4 }
plain = n -> f(n) |> { x -> x, ? -> 4 }
EOF_WRAP
test "$(identity wrap handle)" = "$(identity wrap plain)"

# Local effect names can change. Their signatures are dependencies.
echo 'from terminal import Print!
log = n -> Print!(n)' >log.semla
identity log log | grep -Fq '(external terminal Print)'
echo 'Tell!: Int -> ()
log = n -> Tell!(n)
show = n -> log!(n)' >outside.semla
outside=$(identity outside show)
grep -Fq '@2!: Int -> ()' result
sed -i 's/Tell/Report/g' outside.semla
test "$outside" = "$(identity outside show)"
sed -i 's/Int/String/' outside.semla
test "$outside" != "$(identity outside show)"
echo 'Tag: { Small, Large }
choose = { Small -> 1, Large -> 2 }' >nominal.semla
identity nominal choose | grep -Fq '(make @1.Small)'
cat >domains.semla <<'EOF_DOMAINS'
Void: {}
Unit: ()
Nat: { Zero, Succ(Nat) }
Pair: (.right -> Unit, .left -> Nat)
Changed: (.left -> Nat, .right -> Void)
Blocked: (.value -> {})
Order: { Drink{}, Receipt }
Menu: { Special{ Nat, Unit }, Regular }
Box: (.value -> { Int, { String, () }, (.drink -> { Nat, Unit }) })
Callable: (.value -> { Int, String -> Int })
Default: (.value -> Int = 1)
EOF_DOMAINS
identity domains Void | grep -Fxq '@0: {}'
identity domains Unit | grep -Fxq '@0: ()'
identity domains Blocked | grep -Fxq '@0: (.value -> {})'
identity domains Order | grep -Fxq '@0: { Drink{}, Receipt }'
identity domains Menu | grep -Fxq '@0: { Regular, Special{ @1, @2 } }'
box=$(identity domains Box)
sed -i 's/{ Int, { String, () }, (.drink -> { Nat, Unit }) }/{ (.drink -> { Unit, Nat }), Int, { (), String } }/' domains.semla
test "$box" = "$(identity domains Box)"
sed -i 's/(), String/(), Bytes/' domains.semla
test "$box" != "$(identity domains Box)"
identity domains Callable | grep -Fq 'String -> Int'
identity domains Nat | grep -Fxq '@0: { Succ(@0), Zero }'
pair=$(identity domains Pair)
test "$pair" != "$(identity domains Changed)"
cat >renamed.semla <<'EOF_DOMAINS'
One: ()
Natural: { Zero, Succ(Natural) }
Both: (.left -> Natural, .right -> One)
EOF_DOMAINS
test "$pair" = "$(identity renamed Both)"
sed -i 's/Zero, Succ(Natural)/Succ(Natural), Zero/' renamed.semla
test "$pair" = "$(identity renamed Both)"
sed -i 's/Succ(Natural)/Succ(One)/' renamed.semla
test "$pair" != "$(identity renamed Both)"
cat >union.semla <<'EOF_UNION'
Tea: (.price -> Int)
Coffee: (.price -> Int)
Juice: (.fruit -> String)
Item: (.drink -> { Coffee, Tea, Juice }, .special -> Tea)
Same: (.special -> Tea, .drink -> { Juice, Tea, Coffee })
Shared: (.special -> Tea, .drink -> { Juice, Tea, Tea })
First: (.next -> { Second, Third })
Second: (.next -> { First, Third })
Third: (.next -> { Second, First })
EOF_UNION
item=$(identity union Item)
test "$item" = "$(identity union Same)"
test "$item" != "$(identity union Shared)"
cycle=$(identity union First)
sed -i 's/Second, Third/Third, Second/;s/First, Third/Third, First/;s/Second, First/First, Second/;s/Tea/Zebra/g;s/Juice/Apple/g' union.semla
test "$cycle" = "$(identity union First)"
test "$item" = "$(identity union Item)"
identity domains Default | grep -Fxq '@0: (.value -> Int = 1)'
cat >generic.semla <<'EOF'
Box(Item): (.value -> Item, .read = .value)
wrap = x -> Box(.value = x)
display = v -> "value {wrap(v).read}"
EOF
view=$(identity generic display)
sed -i 's/Item/Element/g;s/Box/Wrapper/g;s/wrap/pack/g' generic.semla
test "$view" = "$(identity generic display)"
sed -i 's/value {/result {/' generic.semla
test "$view" != "$(identity generic display)"
echo "Definition identity follows references, bindings, rows and recursion"
