#!/bin/sh
# Checks the compiler made by host/itself.sh, including programs it must refuse.
#
#     NODE=node host/checking.sh DIRECTORY [--programs-only]

set -eu
if [ "$#" -lt 1 ] || [ "$#" -gt 2 ] || { [ "$#" -eq 2 ] && [ "$2" != --programs-only ]; }; then
  echo "usage: $0 DIRECTORY [--programs-only]" >&2
  exit 2
fi
out=$(realpath "$1")
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
ln -s "$docs/compiler/library" "$work/library"
cd "$work"

run() {
  echo "$2" | "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
}

# Errors are printed by the program. A successful Node exit alone says nothing about the check.
refuse() {
  cat >wrong.semla
  run "$compiler" wrong >message
  if [ -e wrong.wasm ] || ! grep -Fq -- "$1" message || ! grep -Fq -- "--> $2" message; then
    echo "$compiler should have refused this program at $2 with $1" >&2
    cat wrong.semla message >&2
    exit 1
  fi
}

# The seed only has to build the compiler. Check today's language with that compiler.
compiler="$out/semla.wasm"
check_programs() {
  refuse 'there is nothing called `missing`' wrong.semla:1:21 <<'EOF'
export main = () -> missing()
EOF
  refuse 'there are two labels called `price`' wrong.semla:1:23 <<'EOF'
Tea: (.price -> Int, .price -> String)
export main = () -> ()
EOF
  refuse '`Impossible` has no constructors' wrong.semla:2:21 <<'EOF'
Impossible: {}
export main = () -> Impossible()
EOF
  refuse 'what `Drink` holds has to be `{}`, but this is `()`' wrong.semla:2:27 <<'EOF'
Order: { Drink{}, Receipt }
export main = () -> Drink(())
EOF
  refuse 'a choice that holds nothing has no brackets' wrong.semla:1:15 <<'EOF'
Order: { Drink{ () }, Receipt }
export main = () -> Receipt
EOF
  refuse '`value` has to be `{}`, but this is `()`' wrong.semla:2:34 <<'EOF'
Box: (.value -> {})
export main = () -> Box(.value = ())
EOF
  refuse '`value` has to be `{}`, but this is `()`' wrong.semla:3:34 <<'EOF'
Impossible: {}
Box: (.value -> Impossible)
export main = () -> Box(.value = ())
EOF
  cat >empty.semla <<'EOF'
from terminal import Print!
Impossible: {}
Never: { Ready }
Unit: ()
Box: (.value -> { Impossible, {}, Int })
Accept!: {} -> ()
export main = () -> [
    _ = Unit()
    Ready |> { Ready -> Box(.value = 42).value + 1 } |> Print!
]
EOF
  run "$compiler" empty
  test -s empty.wasm
  run empty.wasm '' | grep -Fxq 43
  cat >order.semla <<'EOF'
from terminal import Print!
Size: { Small, Medium(Int), Large }
export main = () -> [
    all = (Small = "S", Large = "L")
        .put(.key = Medium(2), .value = "2")
        .put(.key = Medium(1), .value = "1")
    all.join("") |> Print!
    all.take |> { row -> row.rest.join("") |> Print!, ? -> () }
    (all(Medium(2)) or "missing") |> Print!
]
EOF
  sed 's/Small, Medium(Int), Large/Large, Small, Medium(Int)/' order.semla >reordered.semla
  for example in order reordered; do
    run "$compiler" "$example"
    test -s "$example.wasm"
    run "$example.wasm" '' >result
    diff -u - result <<'EOF'
L12S
12S
2
EOF
  done
  echo 'export Color: { Same, Small, Large }' >color.semla
  echo 'export Size: { Same, Medium, Huge }' >size.semla
  cat >keys.semla <<'EOF'
from terminal import Print!
import color
import size
export main = () -> [
    n = 7
    Print!("{n}")
    ()
        .put(.key = size.Medium, .value = "M")
        .put(.key = color.Large, .value = "L")
        .put(.key = color.Small, .value = "S")
        .put(.key = size.Huge, .value = "H")
        .join("") |> Print!
    ()
        .put(.key = size.Same, .value = "S")
        .put(.key = color.Same, .value = "C")
        .join("") |> Print!
]
EOF
  sed '2s/import color/import size/;3s/import size/import color/' keys.semla >swapped.semla
  # Reverse the order of the qualified names as well as the tag declarations.
  echo 'export Alpha: { Huge, Medium, Same }' >apple.semla
  echo 'export Zulu: { Large, Small, Same }' >zebra.semla
  sed 's/color/zebra/g;s/size/apple/g' keys.semla >moved.semla
  for example in keys swapped moved; do
    run "$compiler" "$example"
    test -s "$example.wasm"
    run "$example.wasm" '' >"$example.result"
    grep -Fxq HLMS "$example.result"
    grep -Exq 'CS|SC' "$example.result"
  done
  diff -u keys.result swapped.result
  diff -u keys.result moved.result
  cat >computed.semla <<'EOF'
from terminal import Print!
Box: (.count -> Int, .size = .count * 2)
size_of = box -> box.size
export main = () -> Box(.count = 21) |> size_of |> Print!
EOF
  run "$compiler" computed
  test -s computed.wasm
  run computed.wasm '' | grep -Fxq 42
  cat >empty_rows.semla <<'EOF'
from terminal import Print!
Impossible: {}
Smaller: { ...Impossible, Yes }
Blocked: (.value -> {})
Maybe: { Nope, Yep(Blocked) }
Box: (.value -> Maybe, .answer -> Smaller)
export main = () -> [
    box = Box(.value = Nope, .answer = Yes)
    box.value |> { Nope -> 1 } |> Print!
    box.answer |> { Yes -> 2 } |> Print!
]
EOF
  run "$compiler" empty_rows
  test -s empty_rows.wasm
  run empty_rows.wasm '' >result
  diff -u - result <<'EOF'
1
2
EOF
  refuse 'a function takes one input' wrong.semla:1:27 <<'EOF'
export main = () -> assert(1 == 1, 2 == 2)
EOF
  cp "$docs/test/selfhost/unit_calls.semla" .
  run "$compiler" unit_calls
  test -s unit_calls.wasm
  run unit_calls.wasm '' | grep -Fxq 42
  refuse 'no pattern here is for `Int`' wrong.semla:1:12 <<'EOF'
constant = () -> 42
export main = () -> constant(1)
EOF
  refuse 'no pattern here is for `(.answer -> 1)`' wrong.semla:1:12 <<'EOF'
constant = () -> 42
export main = () -> constant((.answer = 1))
EOF
  refuse 'has to be a function that takes no input' wrong.semla:1:8 <<'EOF'
export main = n -> n + 1
EOF
  refuse 'has to be a function that takes no input' wrong.semla:1:8 <<'EOF'
export main = 42
EOF
  refuse 'has to be a function that takes no input' wrong.semla:2:1 <<'EOF'
export main = () -> ()
test_price = n -> n
EOF
  refuse 'each side of `+` has to be `Number`' wrong.semla:2:21 <<'EOF'
export main = () -> ()
test_amount = () -> "tea" + 1
EOF
  echo 'export add = n -> n + 1' >prices.semla
  refuse 'each side of `+` has to be `Number`' prices.semla:1:19 <<'EOF'
from prices import add
export main = () -> add("tea")
EOF
  refuse 'nothing answers `Ask!`' wrong.semla:2:8 <<'EOF'
Ask!: () -> String
export main = () -> Ask!()
EOF
  # Every function takes one input. The forms this replaces are refused with the form to write.
  refuse 'a function takes one input' wrong.semla:2:24 <<'EOF'
sum = (.first = a, .second = b) -> a + b
export main = () -> sum(5, 4)
EOF
  refuse 'several values have labels' wrong.semla:1:7 <<'EOF'
sum = (a, b) -> a + b
export main = () -> ()
EOF
  refuse 'several values have labels' wrong.semla:1:8 <<'EOF'
Keep!: (String, String) -> ()
export main = () -> ()
EOF
  refuse 'every part in `( )` needs a label or a key' wrong.semla:2:21 <<'EOF'
sum = (.first = a, .second = b) -> a + b
export main = () -> (5, 4) |> sum
EOF
  refuse 'an effect takes one input' wrong.semla:2:60 <<'EOF'
Pick!: (.left -> Int, .right -> Int) -> Int
export main = () -> Pick!(.left = 1, .right = 2) |> { Pick!(a, b) -> a + b, ...n -> n }
EOF
  refuse 'steps stand in `[ ]`' wrong.semla:1:21 <<'EOF'
export main = () -> {
    ()
}
EOF
  refuse 'a `|>` stands before arms' wrong.semla:1:23 <<'EOF'
export main = () -> 1 { 1 -> 0, ... -> 2 }
EOF
  refuse "can't have \`? String\`" wrong.semla:1:8 <<'EOF'
export main = () -> "no"?
EOF
  refuse 'only a name can follow `...` in a value arm' wrong.semla:1:28 <<'EOF'
export main = () -> 1 |> { ...Status(n) -> n }
EOF
  refuse 'only a name can follow `...` in a value arm' wrong.semla:1:28 <<'EOF'
export main = () -> 1 |> { ...why? -> 0 }
EOF
  refuse 'put alternative patterns in braces' wrong.semla:1:30 <<'EOF'
export main = () -> 1 |> { 1 | 2 -> 3, ... -> 0 }
EOF
  refuse 'a narrowing arrow needs a type or choice' wrong.semla:1:28 <<'EOF'
f = n -> n |> { (.value -> x) -> x }
export main = () -> ()
EOF
  refuse 'stands alone in its arm' wrong.semla:1:30 <<'EOF'
export main = () -> 1 |> { { ...x, 2 } -> x }
EOF
  refuse 'this arm takes a value that another arm takes too' wrong.semla:1:39 <<'EOF'
export main = () -> 1 |> { ...x -> x, ... -> 0 }
EOF
  refuse 'this arm takes a value that another arm takes too' wrong.semla:1:36 <<'EOF'
export main = () -> 1 |> { 1 -> 0, x -> x }
EOF
  refuse 'there is nothing called `x`' wrong.semla:1:33 <<'EOF'
export main = () -> 1 |> { 1 -> x, ...x -> x }
EOF
  refuse 'each side of `+` has to be `Number`' wrong.semla:1:47 <<'EOF'
export main = () -> "a" |> { "" -> 0, ...x -> x + 1 }
EOF
  refuse 'no pattern here is for `String`' wrong.semla:1:30 <<'EOF'
export main = () -> "x" |> { (.name = n, ...) -> n, ...v -> v }
EOF
  refuse 'this arm takes a value that another arm takes too' wrong.semla:1:34 <<'EOF'
export main = () -> 1 |> { -> 3, 1 -> 5 }
EOF
  refuse 'two alternatives in this arm take the same value' wrong.semla:2:17 <<'EOF'
Pair: (.left -> Int, .right -> Int)
f = p -> p |> { { Pair(.left = x, ...), Pair(.right = x, ...) } -> x }
export main = () -> f(Pair(.left = 1, .right = 2))
EOF
  # Both callers pass a valid Item. Report the missing case once, at the opening brace.
  refuse 'no arm takes `Item` with `Count` in `value`' wrong.semla:5:27 <<'EOF'
Price: (.amount -> Int)
Note: (.text -> String)
Count: (.twice -> Int)
Item: (.value -> { Price, Note, Count })
measure = item -> item |> {
    Item(.value -> Price) -> item.value.amount
    Item(.value -> Note) -> item.value.text.len
}
export main = () -> measure(Item(.value = Price(.amount = 7)))
test_note = () -> measure(Item(.value = Note(.text = "tea")))
EOF
  test "$(grep -c '^error:' message)" = 1
  refuse 'no arm takes `Count`' wrong.semla:5:33 <<'EOF'
Price: (.amount -> Int)
Note: (.text -> String)
Count: (.twice -> Int)
Item: (.value -> { Price, Note, Count })
measure = item -> item.value |> {
    Price -> item.value.amount
    Note -> item.value.text.len
}
export main = () -> measure(Item(.value = Price(.amount = 7)))
EOF
  # A specific argument outside the function's domain is still a call error.
  refuse '`price` has no arm for `Large`' wrong.semla:3:21 <<'EOF'
Size: { Small, Large }
price = size -> size |> { Small -> 20 }
export main = () -> price(Large)
EOF
  refuse 'has no label `twice`' wrong.semla:4:45 <<'EOF'
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Box: (.value -> { Price, Note })
f = value -> value |> { Price(data) -> data.twice, Note -> 0 }
export main = () -> f(Box(.value = Price(.amount = 7)).value)
EOF
  refuse 'has no label `twice`' wrong.semla:6:40 <<'EOF'
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.value -> { Price, Note })
f = item -> item |> {
    Item(.value -> Price) -> 1
    Item(.value -> Note) -> item.value.twice
}
export main = () -> f(Item(.value = Note(.text = "tea")))
EOF
  refuse 'has no label `twice`' wrong.semla:5:51 <<'EOF'
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.value -> { Price, Note })
f = item -> item |> {
    Item(.value -> { Price, Note }) -> item.value.twice
}
export main = () -> f(Item(.value = Note(.text = "tea")))
EOF
  refuse 'has no label `twice`' wrong.semla:5:25 <<'EOF'
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.stored -> { Price, Note }, .value = .stored)
f = item -> item.value |> {
    Price -> item.value.twice
    Note -> 0
}
export main = () -> f(Item(.stored = Note(.text = "tea")))
EOF
  refuse 'two alternatives in this arm take the same value' wrong.semla:5:5 <<'EOF'
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.value -> { Price, Note })
f = item -> item |> {
    Item(.value -> { Price, Price }) -> 1
    Item(.value -> Note) -> 2
}
export main = () -> f(Item(.value = Note(.text = "tea")))
EOF
  refuse 'has no label `twice`' wrong.semla:9:16 <<'EOF'
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.value -> { Price, Note })
f = item -> [
    n = item |> {
        Item(.value -> Price) -> item.value.twice
        Item(.value -> Note) -> 2
    }
    item.value.twice + n
]
export main = () -> f(Item(.value = Note(.text = "tea")))
EOF
  echo "$compiler refused invalid programs without writing wasm"

  # Check both paths through the arms, including the captured remainder.
  run "$compiler" "$docs/test/wasm/remainder"
  test -s remainder.wasm
  run remainder.wasm '' >result
  diff -u - result <<'EOF'
20
27
2
7
reading <
&lt;
reading x
x
tell tea now
keep this
EOF
  rm remainder.wasm

  run "$compiler" "$docs/test/selfhost/refined_returns"
  test -s refined_returns.wasm
  run refined_returns.wasm '' >result
  diff -u - result <<'EOF'
medium
removed
EOF
  run "$compiler" "$docs/test/selfhost/nested_refinements"
  test -s nested_refinements.wasm
  run nested_refinements.wasm '' >result
  diff -u - result <<'EOF'
medium
removed
removed
EOF
  run "$compiler" "$docs/test/selfhost/choice_payloads"
  test -s choice_payloads.wasm
  run choice_payloads.wasm '' >result
  diff -u - result <<'EOF'
1
2
2
3
4
0
EOF
  refuse 'a union of patterns needs a member' wrong.semla:3:44 <<'EOF'
Size: { Small, Medium, Large }
Order: { Drink(Size), Receipt }
export main = () -> Drink(Small) |> { Drink{} -> 1, ... -> 2 }
EOF
  refuse 'this arm takes a value that another arm takes too' wrong.semla:5:5 <<'EOF'
Size: { Small, Medium, Large }
Order: { Drink(Size), Receipt }
price = {
    Drink{ Medium, Large } -> 27
    Drink(Large) -> 25
    ... -> 20
}
export main = () -> price(Drink(Large))
EOF
  refuse 'no arm takes `Drink` with `Large` in it' wrong.semla:5:74 <<'EOF'
Size: { Small, Medium, Large }
Order: { Drink(Size), Receipt }
Box: (.order -> Order)
remove_small = { Drink(Small) -> ?, ...other -> other }
export main = () -> Box(.order = Drink(Medium)).order |> remove_small |> {
    ? -> "removed"
    Drink(Medium) -> "medium"
    Receipt -> "receipt"
}
EOF
  refuse 'no arm takes `Drink` with `Small` in it' wrong.semla:5:75 <<'EOF'
Size: { Small, Medium, Large }
Order: { Drink(Size), Receipt }
Box: (.order -> Order)
restore_small = { Drink(Small) -> ?, Drink(Medium) -> Drink(Small), ...other -> other }
export main = () -> Box(.order = Drink(Medium)).order |> restore_small |> {
    ? -> "removed"
    Drink(Medium) -> "medium"
    Drink(Large) -> "large"
    Receipt -> "receipt"
}
EOF
  refuse 'no arm takes `Small`' wrong.semla:4:64 <<'EOF'
Size: { Small(Int), Medium }
Box: (.size -> Size)
remove_zero = { Small(0) -> ?, ...other -> other }
export main = () -> Box(.size = Medium).size |> remove_zero |> { ? -> "removed", Medium -> "medium" }
EOF
  refuse 'no arm takes `Small`' wrong.semla:8:66 <<'EOF'
Size: { Small, Medium, Large }
Box: (.size -> Size)
restore_small = size -> size |> {
    Small -> ?
    Medium -> Small
    ...other -> other
}
export main = () -> Box(.size = Medium).size |> restore_small |> { ? -> "removed", Large -> "large" }
EOF

  run "$compiler" "$docs/test/selfhost/plain_patterns"
  test -s plain_patterns.wasm
  run plain_patterns.wasm '' >result
  diff -u - result <<'EOF'
zero
text tea
other
number 5
text cake
bytes 3
a number
a text
whole 4
held 3
word w
nothing
text bun
4
EOF
  run "$compiler" "$docs/test/selfhost/data"
  test -s data.wasm
  run data.wasm '' >result
  diff -u - result <<'EOF'
3 -4
"qu\"o\\te\n\ttab {{x}} å𝄞{{"
Drink(.name = "tea", .size = Cm(4)) Small
No(Drink(.name = "tea", .size = Cm(4))) Lost(.at = 3, .what = "x")
("a" = 1, "b" = 2)
()
Shelf(.place = 4, "a" = 1, "b" = 2)
Title("te")
Named(...Cm(3), .name = "x")
Bytes(104, 195, 169)
(.a = (.b = Drink(.name = "tea", .size = Cm(4))), .c = (0 = ("a" = 1, "b" = 2), 1 = (), 2 = Title("te")))
EOF
  run "$compiler" "$docs/test/selfhost/fractions"
  test -s fractions.wasm
  run fractions.wasm '' >result
  diff -u - result <<'EOF'
1/3 0.3 -2.5 1 1 2.5 2
3 -4 1.5 0.5 15 -1/3
2.5 -3 1 2 0.3 1/3
none two and a half other other
12.5 -0.05 "1." is not a number 7 ".5" is not a number
(0.25 = "quarter", 0.5 = "half", 1 = "one")
EOF
  run "$compiler" "$docs/test/selfhost/spreads"
  test -s spreads.wasm
  run spreads.wasm '' >result
  diff -u - result <<'EOF'
(.count = 5, .name = "bolt")
(.count = 2, .name = "bolt", .price = 3) 3 bolt
(.count = 2, .name = "nut", .price = 3)
(.count = 2, .mark = "x", .name = "bolt") (.mark = "x", .price = 3) (.mark = "x", .price = 3)
(.mark = "x", .name = "b", .size = 3, .style = Style(.fill = "red", .width = 1))
Box(.name = "b", .size = 3, .style = Style(.fill = "blue", .width = 1))
Box(.name = "b", .size = 4, .style = Style(.fill = "blue", .width = 9))
(.name = "b", .size = 3, .style = Style(.fill = "green", .width = 1))
Box(.name = "c", .size = 3, .style = Style(.fill = "red", .width = 1))
2
(1 = "a", 2 = "b") (.count = 2, .name = "bolt")
EOF
  run "$compiler" "$docs/test/selfhost/this_type"
  test -s this_type.wasm
  run this_type.wasm '' >result
  diff -u - result <<'EOF'
Bo, cook, 36
Cia, cook, 36
person Eva
employee cook
not older
2
Old Mio 9
Big Mio 9
20
10
older
213
EOF
  run "$compiler" "$docs/test/selfhost/operators"
  test -s operators.wasm
  run operators.wasm '' >result
  diff -u - result <<'EOF'
110 kr
25 kr
2
7
2
20 kr
5 kr
cheaper
not dearer
same
more
not more
40 kr
2 4
10
4 21 3 9
60 kr
15
20 kr
3
bun
40 kr
both
EOF
  refuse 'only a name can stand in `Int( )`' wrong.semla:1:32 <<'EOF'
export main = () -> 3 |> { Int(3) -> 1, ... -> 2 }
EOF
  refuse 'no arm takes a number that isn'\''t whole' wrong.semla:2:39 <<'EOF'
Held: (.n -> Number)
export main = () -> Held(.n = 3).n |> { Int(n) -> n }
EOF
  refuse 'this arm takes a value that another arm takes too' wrong.semla:2:54 <<'EOF'
Held: (.n -> Number)
export main = () -> Held(.n = 3).n |> { Int(n) -> n, Number(x) -> x }
EOF
  refuse '`This` only has a meaning inside a type' wrong.semla:1:21 <<'EOF'
export main = () -> This(.x = 1)
EOF
  refuse '`This` only has a meaning inside a type' wrong.semla:1:20 <<'EOF'
Tree: { Leaf, Node(This) }
export main = () -> ()
EOF
  refuse '`This` only has a meaning inside a type' wrong.semla:1:8 <<'EOF'
A: (...This, .x -> Int)
export main = () -> ()
EOF
  refuse '`This` takes no types' wrong.semla:1:13 <<'EOF'
A: (.x -> { This(Int), () })
export main = () -> ()
EOF
  refuse '`This` is the type that a row ends up in' wrong.semla:1:1 <<'EOF'
This: (.x -> Int)
export main = () -> ()
EOF
  refuse '`This` has a meaning already' wrong.semla:1:3 <<'EOF'
A(This): (.x -> This)
export main = () -> ()
EOF
  refuse '`Employee` needs `title`' wrong.semla:1:46 <<'EOF'
Person: (.name -> String, .renamed = name -> This(.name = name))
Employee: (...Person, .title -> String)
export main = () -> Employee(.name = "a", .title = "b").renamed("c").name
EOF
  refuse 'each side of `*` has to be `Number`, but this is `Money`' wrong.semla:8:25 <<'EOF'
Money: (
    .kr -> Int
    .+ = (Money(.kr = more)) -> Money(.kr = .kr + more)
    .* = (Int(n)) -> Money(.kr = .kr * n)
    .< = (Money(.kr = limit)) -> .kr < limit?
)
tea = Money(.kr = 20)
export main = () -> 2 * tea
EOF
  refuse 'only numbers can have `-` in front' wrong.semla:8:22 <<'EOF'
Money: (
    .kr -> Int
    .+ = (Money(.kr = more)) -> Money(.kr = .kr + more)
    .* = (Int(n)) -> Money(.kr = .kr * n)
    .< = (Money(.kr = limit)) -> .kr < limit?
)
tea = Money(.kr = 20)
export main = () -> -tea
EOF
  refuse 'each side of `-` has to be `Number`, but this is `Money`' wrong.semla:8:21 <<'EOF'
Money: (
    .kr -> Int
    .+ = (Money(.kr = more)) -> Money(.kr = .kr + more)
    .* = (Int(n)) -> Money(.kr = .kr * n)
    .< = (Money(.kr = limit)) -> .kr < limit?
)
tea = Money(.kr = 20)
export main = () -> tea - tea
EOF
  refuse 'no pattern here is for `Int`' wrong.semla:3:11 <<'EOF'
Money: (
    .kr -> Int
    .+ = (Money(.kr = more)) -> Money(.kr = .kr + more)
    .* = (Int(n)) -> Money(.kr = .kr * n)
    .< = (Money(.kr = limit)) -> .kr < limit?
)
tea = Money(.kr = 20)
export main = () -> tea + 1
EOF
  refuse 'only numbers and texts have an order, and this is `Money`' wrong.semla:8:28 <<'EOF'
Money: (
    .kr -> Int
    .+ = (Money(.kr = more)) -> Money(.kr = .kr + more)
    .* = (Int(n)) -> Money(.kr = .kr * n)
    .< = (Money(.kr = limit)) -> .kr < limit?
)
tea = Money(.kr = 20)
export main = () -> if 3 < tea then 1 else 2
EOF
  refuse 'an operator stands between two values, and is no step' wrong.semla:1:19 <<'EOF'
more = tea -> tea.+(5)
export main = () -> ()
EOF
  refuse '`==` is the same for all values' wrong.semla:1:22 <<'EOF'
Money: (.kr -> Int, .== = other -> .kr == other.kr)
export main = () -> ()
EOF
  refuse '`>` comes from `.<`' wrong.semla:1:22 <<'EOF'
Money: (.kr -> Int, .> = other -> .kr > other.kr?)
export main = () -> ()
EOF
  refuse '`<=` comes from `.<`' wrong.semla:1:22 <<'EOF'
Money: (.kr -> Int, .<= other -> .kr < other.kr?)
export main = () -> ()
EOF
  refuse '`.<` never fails here' wrong.semla:2:24 <<'EOF'
A: (.x -> Int, .< = other -> .x)
export main = () -> if A(.x = 1) < A(.x = 2) then 1 else 2
EOF
  refuse '`.<` fails with a reason' wrong.semla:2:24 <<'EOF'
A: (.x -> Int, .< = other -> if .x < 3 then .x else "no"?)
export main = () -> if A(.x = 1) < A(.x = 2) then 1 else 2
EOF
  refuse '`.+` has `! Print`' wrong.semla:6:21 <<'EOF'
from terminal import Print!
A: (.x -> Int, .+ = other -> [
    Print!("hi")
    3
])
export main = () -> A(.x = 1) + 2
EOF
  refuse 'nothing takes care of `?`' wrong.semla:2:21 <<'EOF'
A: (.x -> Int, ./ = other -> .x // other?)
export main = () -> A(.x = 1) / 2
EOF

  # A request can recur before either terminal outcome.
  run "$compiler" "$docs/test/selfhost/outcomes"
  test -s outcomes.wasm
  run outcomes.wasm '' >result
  diff -u - result <<'EOF'
request
request
result 20
request
failure stopped
EOF

  run "$compiler" "$docs/test/selfhost/syntax"
  test -s syntax.wasm
  run syntax.wasm '' >result
  diff -u - result <<'EOF'
ticket
label 7
7 green-tea
small
large 30
9 with-milk
9
0
unit
read 1
read 2
choose
3
failure stopped
read 2
number 2
5
green_tea
EOF

  cat >labelled_inputs.semla <<'EOF'
from terminal import Print!
sum = (.first = a, .second = b) -> a + b
make = n -> x -> n + x
use = (.value = n, .lookup = f) -> n |> f
export main = () -> [
    sum(.first = 5, .second = 4) |> Print!
    use(.value = 3, .lookup = make(4)) |> Print!
    product = (.lookup = make(6))
    saved = product.lookup
    saved(5) |> Print!
    product.lookup(6) |> Print!
]
EOF
  run "$compiler" labelled_inputs
  test -s labelled_inputs.wasm
  run labelled_inputs.wasm '' >result
  diff -u - result <<'EOF'
9
7
11
12
EOF
  refuse 'both `bolt` and `nut` have `.name`' wrong.semla:4:18 <<'EOF'
export main = () -> [
    bolt = (.name = "bolt", .count = 2)
    nut = (.name = "nut", .size = 4)
    (...bolt, ...nut, .name = "both").name
]
EOF
  refuse 'two values after `...` have the key `"a"`' wrong.semla:2:23 <<'EOF'
export main = () -> [
    (...("a" = 1), ...("a" = 2)).len
]
EOF
  refuse 'both `one` and `more` have `.name`' wrong.semla:1:54 <<'EOF'
together = (.one = one, .more = more) -> (...one, ...more)
export main = () -> [
    together(.one = (.name = "bolt"), .more = (.name = "nut")).name
]
EOF
  refuse '`.price` has to be `Int`, but this is `String`' wrong.semla:2:21 <<'EOF'
Priced: (.price -> Int, .name -> String)
Drink: (...Priced, .price = "ten")
export main = () -> ()
EOF
  refuse '`.less` can fail, and what `Drink` takes in doesn'\''t say so' wrong.semla:2:33 <<'EOF'
Priced: (.less -> Int -> Int)
Drink: (...Priced, .kr -> Int, .less = n -> [n < .kr?, n])
export main = () -> ()
EOF
  refuse '`.find` can have `? String`, and what `Drink` takes in doesn'\''t say so' wrong.semla:2:20 <<'EOF'
Named: (.find -> String -> Int ?)
Drink: (...Named, .find = name -> "no"?)
export main = () -> ()
EOF
  refuse '`.first` has to be `Item`, but this is `Int`' wrong.semla:2:47 <<'EOF'
Generic(Item): (.first -> Item)
Kept(Item): (...Generic(Item), .size -> Int, .first = 3)
export main = () -> ()
EOF
  refuse '`.price` has to be `Int`, but this is `String`' wrong.semla:3:20 <<'EOF'
Priced: (.price -> Int)
Sized: (...Priced, .size -> Int, .price = .size)
Drink: (...Sized, .price = "ten")
export main = () -> ()
EOF
  refuse '`.price` has to be `Int`, but this is `String`' wrong.semla:3:12 <<'EOF'
Priced: (.price -> Int)
Ten: (.price = "ten")
Drink: (...Priced, ...Ten)
export main = () -> ()
EOF
  refuse '`sum` has no arm for `(.first -> 5)`' wrong.semla:2:21 <<'EOF'
sum = (.first = a, .second = b) -> a + b
export main = () -> sum(.first = 5)
EOF
  # A call and a pipe give the same answer with a fallback and another pipe after them.
  cat >fallbacks.semla <<'EOF'
from terminal import Print!
double = n -> n * 2
risky = n -> if n == 0 then "zero"? else n
export main = () -> [
    4 |> risky or 5 |> double |> Print!
    risky(4) or 5 |> double |> Print!
    0 |> risky or 5 |> double |> Print!
    0 |> risky or (5 |> double) |> Print!
    0 |> risky or 5 |> { 5 -> "five", ... -> "other" } |> Print!
]
EOF
  run "$compiler" fallbacks
  test -s fallbacks.wasm
  run fallbacks.wasm '' >result
  diff -u - result <<'EOF'
8
8
10
10
five
EOF
  # The same narrowed field can be sent to a map or a function.
  run "$compiler" "$docs/test/selfhost/subunion"
  test -s subunion.wasm
  run subunion.wasm '' >result
  diff -u - result <<'EOF'
ok
ok
2
created
created
7
missing
missing
404
EOF
  refuse '`names` has no `Created`' wrong.semla:5:42 <<'EOF'
Code: { Ok, Created, Missing }
Response: (.code -> Code)
names = (Ok = "ok")
label = response -> response |> {
    Response(.code = { Ok, Created }) -> response.code |> names
    Response(.code = Missing) -> "missing"
}
export main = () -> Response(.code = Ok) |> label
EOF
  # The number of rows alone cannot establish coverage of Code.
  refuse 'but this can be any `Code`' wrong.semla:5:21 <<'EOF'
Code: { Ok, Created, Missing }
Other: { Start, Stop, Pause }
Response: (.code -> Code)
names = (Ok = "ok", Missing = "missing", Start = "start")
export main = () -> Response(.code = Created).code |> names
EOF
  refuse 'but this can be any `{ Created(Int), Ok }`' wrong.semla:5:42 <<'EOF'
Code: { Ok, Created(Int), Missing }
Response: (.code -> Code)
names = (Ok = "ok")
label = response -> response |> {
    Response(.code = { Ok, Created }) -> response.code |> names
    Response(.code = Missing) -> "missing"
}
export main = () -> Response(.code = Ok) |> label
EOF

  refuse "a pipe can't select a receiver method" wrong.semla:1:30 <<'EOF'
export main = () -> "tea" |> .split(" ")
EOF
  refuse 'the input to a pipe goes on its left' wrong.semla:2:30 <<'EOF'
keep = x -> x
export main = () -> 1 |> keep()
EOF
  refuse 'a `]` is missing before it' wrong.semla:3:1 <<'EOF'
export main = () -> [
    ()
}
EOF
  refuse 'there is nothing called `x`' wrong.semla:4:5 <<'EOF'
export main = () -> [
    n = 1 |> { x -> x }
    n |> { _ -> () }
    x
]
EOF
  refuse 'no arm takes `Count`' wrong.semla:5:33 <<'EOF'
Price: (.amount -> Int)
Note: (.text -> String)
Count: (.twice -> Int)
Item: (.value -> { Price, Note, Count })
measure = item -> item.value |> {
    Price -> item.value.amount
    Note -> item.value.text.len
}
export main = () -> Item(.value = Price(.amount = 7)) |> measure
EOF
}
check_programs
if [ "$#" -eq 2 ]; then exit 0; fi

# Make the tools from source with the self-hosted compiler.
for tool in check graph lint identity codebase places; do
  run "$out/semla.wasm" "$docs/compiler/$tool" &
done
wait
for tool in check graph lint identity codebase places; do test -s "$tool.wasm"; done
(
  export SEMLA_CODEBASE="$work/codebase.wasm"
  "$root/host/codebase" keys.db import keys keys.semla >original
  "$root/host/codebase" keys.db import swapped swapped.semla >reordered
  test "$(cut -d' ' -f3 original)" = "$(cut -d' ' -f3 reordered)"
  "$root/host/codebase" keys.db import moved moved.semla >renamed
  test "$(cut -d' ' -f3 original)" = "$(cut -d' ' -f3 renamed)"
  rm keys.semla swapped.semla moved.semla color.semla size.semla apple.semla zebra.semla
  "$root/host/codebase" keys.db build keys stored.wasm
  run stored.wasm '' >stored.result
  diff -u keys.result stored.result
)
cat >calls.semla <<'EOF'
from terminal import Print!
keep = x -> x
down = n -> if n > 0 then n - 1 |> down else n
test_word = () -> "tea" |> keep
unused = () -> 0
export main = () -> 2 |> down |> keep |> Print!
EOF
run check.wasm calls >result
run graph.wasm calls >calls.dot
nodes=$(grep -c 'shape=' calls.dot)
grep -Fx "calls: nothing wrong, $nodes pieces of work" result
grep -Fq 'calls.main: () -> () ! Print", shape=box' calls.dot
grep -Fq 'calls.test_word: () -> String", shape=box' calls.dot
grep -Fq 'calls.keep: \"tea\" -> String' calls.dot
grep -Fq 'calls.keep: Int -> Int' calls.dot
grep -Eq '^  (n[0-9]+) -> \1;$' calls.dot
if grep -q 'unused' calls.dot; then exit 1; fi
run graph.wasm "$docs/test/selfhost/subunion" >subunion.dot
grep 'subunion.label:' subunion.dot | grep -F '.response -> Response' | grep -Fq '.lookup -> { Created, Ok } -> String'
grep -Fq 'subunion.describe: { Created, Ok } -> String' subunion.dot
run graph.wasm "$docs/test/selfhost/choice_payloads" >payloads.dot
grep -Fq 'choice_payloads.remove_small: Order -> { Drink{ Large, Medium }, Receipt, Special{ Tea, Coffee } } ?' payloads.dot
cat >arm_calls.semla <<'EOF'
Ticket!: () -> Int
work = () -> () |> Ticket!
add = (.fee = fee, .n = n) -> fee + n
with_fee = fee -> { n -> (.fee = fee, .n = n) |> add }
export main = () -> [
    fee = () |> work! |> { Ticket! -> 7 }
    price = fee |> with_fee
    fee |> price
]
EOF
run graph.wasm arm_calls >arm_calls.dot
grep -Fq 'arm_calls.main: () -> Int", shape=box' arm_calls.dot
grep -Fq 'arm_calls.work: () -> Int ! Ticket' arm_calls.dot
grep -Fq 'arm_calls.with_fee: Int -> a function' arm_calls.dot
main=$(sed -n '/arm_calls.main: /s/^  \(n[0-9]*\) .*/\1/p' arm_calls.dot)
work_node=$(sed -n '/arm_calls.work: /s/^  \(n[0-9]*\) .*/\1/p' arm_calls.dot)
applied=$(sed -n '/arm_calls.with_fee: Int -> Int/s/^  \(n[0-9]*\) .*/\1/p' arm_calls.dot)
add_node=$(sed -n '/arm_calls.add: (.fee -> Int, .n -> Int)/s/^  \(n[0-9]*\) .*/\1/p' arm_calls.dot)
grep -Fxq "  $main -> $work_node;" arm_calls.dot
grep -Fxq "  $main -> $applied;" arm_calls.dot
grep -Fxq "  $applied -> $add_node;" arm_calls.dot
if grep -Fxq "  $main -> $add_node;" arm_calls.dot; then exit 1; fi
cat >stopped.semla <<'EOF'
stop = n -> "stopped"?
unreachable = n -> n + 1
export main = () -> 1 |> stop |> unreachable |> { why? -> why }
EOF
run graph.wasm stopped >stopped.dot
grep -Fq 'stopped.main: () -> String' stopped.dot
grep -Fq 'stopped.stop: 1 -> {} ? String' stopped.dot
if grep -q 'unreachable' stopped.dot; then exit 1; fi
for compiler in check.wasm graph.wasm lint.wasm; do
  refuse 'each side of `+` has to be `Number`' wrong.semla:1:21 <<'EOF'
export main = () -> "tea" + 1
EOF
done

echo "The checker and the graph agree on the example"

# A single expression can have several findings, once each across all the calls.
cat >marks.semla <<'EOF_MARKS'
keep = x -> x
twice = n -> keep!(n)?
export main = () -> twice(1) or 0
test_also = () -> twice("tea")
EOF_MARKS
run lint.wasm marks >message
test "$(grep -c '^error:' message)" = 3
grep -Fq 'needs no `?`' message
grep -Fq 'needs no `!`' message
grep -Fq 'the `or` is never used' message
test "$(grep -c 'marks.semla:2:14' message)" = 2
compiler=lint.wasm
refuse 'the other arms leave nothing for `...`' wrong.semla:1:36 <<'EOF'
export main = () -> 1 |> { 1 -> 0, ...x -> x }
EOF
refuse 'this arm is never used' wrong.semla:3:40 <<'EOF_HANDLER'
Ask!: () -> Int
get = () -> 3
export main = () -> get() |> { n -> n, Ask! -> 2 }
EOF_HANDLER

# A test needs the fallback. A second application of use supplies an effectful function.
cat >needed.semla <<'EOF_NEEDED'
from terminal import Print!
try_one = f -> f(1) or 0
always = n -> n
sometimes = n -> if n == 1 then ? else n
use = (.f = f, .key = key) -> f!(key)
say = n -> Print!(n)
export main = () -> [
    use(.f = (1 = ()), .key = 1)
    try_one(always)
]
test_other = () -> [
    use!(.f = say, .key = 1)
    try_one(sometimes)
]
EOF_NEEDED

lint() {
  run lint.wasm "$1" >"${1##*/}.linted"
}
passed() {
  cat "$1.linted"
  grep -Fxq "$1: lint passed" "$1.linted"
}
lint needed
passed needed
for name in test/selfhost/subunion test/selfhost/choice_payloads test/wasm/remainder; do
  lint "$docs/$name"
  passed "${name##*/}"
done
tools="compile check graph identity lint tokens tree codebase places"
for tool in $tools; do lint "$docs/compiler/$tool" & done
wait
for tool in $tools; do passed "$tool"; done
"$root/host/identity.sh" "$work/identity.wasm"
SEMLA_CODEBASE="$work/codebase.wasm" "$root/host/codebase-test.sh"
mv check.wasm graph.wasm lint.wasm identity.wasm codebase.wasm places.wasm "$out/"
"$root/host/program-test.sh" "$out"
"$root/host/graph-program-test.sh" "$out"
"$root/host/migration-test.sh" "$out"
echo "Diagnostics, runtime, call graph, lint and definition identity passed"
