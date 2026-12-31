#!/bin/sh
# Works on a program in a database, with the tools in DIRECTORY: places.wasm, check.wasm and codebase.wasm.
#
#     NODE=node host/program-test.sh DIRECTORY
#
# It needs `npm ci --prefix host --ignore-scripts` once.
#
set -eu
SEMLA_TOOLS=$(realpath "$1")
export SEMLA_TOOLS
project=$(realpath "$(dirname "$0")/project")
semla=$(realpath "$(dirname "$0")/semla")
work=$(mktemp -d)
unset SEMLA_WHO SEMLA_TOKEN
servers=
trap 'kill $servers 2>/dev/null && wait || true; rm -rf "$work"' EXIT
cd "$work"

# Lets others work on a file at once, at $address.
serve() {
  : >address
  "$semla" serve "$1" --port 0 --copies copies >address &
  server=$!
  servers="$servers $server"
  for _ in $(seq 50); do if [ -s address ]; then break; fi; sleep 0.1; done
  address=$(cat address)
}

save() { "$semla" set "$db" "$@" >said 2>&1; }
says() { grep -Fq -- "$1" said || { echo "expected '$1', but it said:" >&2; cat said >&2; exit 1; }; }
refuses() {
  before=$("$semla" history "$db")
  if "$@" >said 2>&1; then echo "$* should have been refused" >&2; cat said >&2; exit 1; fi
  test "$before" = "$("$semla" history "$db")"
}
# The first line of a text of this module, as it is now.
top() { "$semla" show "$db" "$1" | sed 1q; }
prints() { test "$("$semla" run "$db" "$1")" = "$2" || { echo "$1 should print $2" >&2; exit 1; }; }

db=shop.semla
"$semla" new "$db"
refuses "$semla" new "$db"
# The file by itself is the whole program when nobody has it open.
test ! -s "$db-wal"
echo "not a program" >text.semla
refuses "$semla" list text.semla
says "isn't a Semla program"
cat >first <<'EOF'
--- prices
# What the café sells – with å, ä and ö before the names
export Size: { Small, Large }


# in kronor
export price = { Small -> 20, Large -> 27 } # each

double = n -> n + n
export twice = size -> double(price(size))

--- cafe/shop
# The shop
import menu
from menu import Large, Size
from terminal import Print!

Order: (.size -> Size, .count -> Int, .total = menu.cost(.size) * .count)

say = text -> Print!("å {text} {menu.cost(Large)}")
export main = () -> [
    order = Order(.size = Large, .count = 2)
    say!("{order.total} kr")
]
# the end
--- cafe/menu
# the import below isn't used, so it goes away, and this stays
from input import Line!

Ask!: () -> Int
export Size: { Small, Large }
export cost = size -> asked!(size) |> { Ask! -> 7 }
asked = size -> size |> { Small -> 1, ... -> Ask!() }
EOF
save --who ann --why "the first" <first
says 'save 1: '
prints cafe/shop 'å 14 kr 7'
"$semla" check "$db" >said
says 'cafe/shop: nothing wrong'
"$semla" check "$db" >said
says 'no program has changed'

# Everything comes back as it was written.
for module in prices cafe/shop cafe/menu; do "$semla" show "$db" "$module" | sed 's/^\(--- .*\) @1$/\1/'; done >back
sed '/^export twice/{n;d;}' first >expected
sed -i '/^from input/{N;d;}' expected
diff expected back

# The second of two that began at the same place is refused, and sees what the other wrote.
"$semla" show "$db" cafe/menu.cost >read
grep -Eq -- '^--- cafe/menu @1$' read
sed '2,$s/7/8/' read | save --who ann
says 'cafe/menu.cost is used by cafe/shop.Order, cafe/shop.say'
sed '2,$s/7/9/' read >late
refuses "$semla" set "$db" <late
says 'was changed in save 2 by ann, after save 1 that you read'
says 'Ask! -> 8'
prints cafe/shop 'å 16 kr 8'
"$semla" show "$db" cafe/menu.cost@1 >old
diff read old

# Other definitions can be saved from the older one. Its writer hears what has changed below it.
"$semla" show "$db" cafe/shop.say@1 | sed '2,$s/å/ö/' | save
says 'cafe/shop.say uses cafe/menu.cost, which changed in save 2 by ann'
prints cafe/shop 'ö 16 kr 8'

# A name that exists already needs the save at which it was read.
printf '%s\n' '--- prices' 'double = n -> n' >late
refuses "$semla" set "$db" <late
says 'prices.double exists already'

# A new name reaches all that use it, and nothing else is saved.
"$semla" rename "$db" cafe/menu.cost price_of >said
says 'save 4: cafe/menu.price_of'
"$semla" rename "$db" cafe/menu.Size Cup >/dev/null
"$semla" rename "$db" cafe/menu.Ask Wanted >/dev/null
"$semla" show "$db" cafe/shop.Order cafe/menu >said
says '.size -> Cup, .count -> Int, .total = menu.price_of(.size)'
says 'Wanted!: () -> Int'
says '... -> Wanted!()'
"$semla" history "$db" cafe/shop.Order >said
test "$(wc -l <said)" = 1
prints cafe/shop 'ö 16 kr 8'
refuses "$semla" set "$db" <read
says 'cafe/menu.cost is called cafe/menu.price_of since save 4'
refuses "$semla" rename "$db" cafe/menu.price_of asked
says 'there is a cafe/menu.asked already'
refuses "$semla" rename "$db" cafe/menu.price_of Asked
says "can't be called"
# Inside `twice` the new name would be the input.
refuses "$semla" rename "$db" prices.price size

# What others use can't disappear, or lose a choice that they name.
refuses "$semla" remove "$db" cafe/menu.price_of
says 'is used by cafe/shop.Order, cafe/shop.say'
printf '%s\n' "$(top cafe/menu)" 'export Cup: { Small, Huge }' >late
refuses "$semla" set "$db" <late
says 'exports no `Large`'
says '--> an import in cafe/shop'
# Both together are fine.
cat >both <<EOF
$(top cafe/menu)
export Cup: { Small, Huge }
$(top cafe/shop)
from menu import Huge
say = text -> Print!("{text} {menu.price_of(Huge)}")
export main = () -> say!("{Order(.size = Huge, .count = 3).total} kr")
EOF
save <both
prints cafe/shop '24 kr 8'
"$semla" show "$db" cafe/shop | sed 1d >said
cat >expected <<'EOF'
# The shop
import menu
from menu import Cup, Huge
from terminal import Print!

Order: (.size -> Cup, .count -> Int, .total = menu.price_of(.size) * .count)

say = text -> Print!("{text} {menu.price_of(Huge)}")
export main = () -> say!("{Order(.size = Huge, .count = 3).total} kr")
EOF
diff expected said

printf '%s\n' '--- prices' 'broken = (' >late
refuses "$semla" set "$db" <late
says '--> your text for prices, line 1'
printf '%s\n' '--- prices' '' '# more' 'other = () -> [' '    a = 1' '    missing' ']' >late
refuses "$semla" set "$db" <late
says '--> prices.other, line 4, column 5'

# Comments stand above the definition when it is read, and stay out of what is saved.
"$semla" comment "$db" prices.double 'why not "n * 2"?
or a map' --who jim
"$semla" comment "$db" cafe/menu.price_of 'nice' --who jim
"$semla" answer "$db" 1 'it is shorter' --who ann
"$semla" show "$db" prices.double >read
sed 1d read >said
cat >expected <<'EOF'
>> 1, jim: why not "n * 2"?
>> or a map
>>   ann: it is shorter
double = n -> n + n
EOF
diff expected said
sed 's/n + n/n * 2/' read | save
"$semla" comments "$db" >said
says '>> 1, jim, about save '
says 'cafe/menu.price_of'
"$semla" answer "$db" 1 --settled
refuses "$semla" answer "$db" 1 'too late'
"$semla" show "$db" prices.double | sed 1d >said
echo 'double = n -> n * 2' | diff - said

"$semla" remove "$db" prices.twice >said
says 'prices.twice removed'
"$semla" show "$db" prices.twice@1 >late
refuses "$semla" set "$db" <late
says 'prices.twice was removed in save'

# A program with a type error can be saved, and `check` and `run` say so.
printf '%s\n' '--- wrong' 'export main = () -> "tea" + 1' | save
if "$semla" check "$db" >said 2>&1; then exit 1; fi
says '--> wrong.main, line 1, column 21'
if "$semla" run "$db" wrong >said 2>&1; then exit 1; fi
says 'each side of `+` has to be `Number`'

# Several can only work on it through a process that has it open.
serve shop.semla
if "$semla" list shop.semla >said 2>&1; then exit 1; fi
says 'is open in another process'
"$semla" show shop.semla prices >/dev/null 2>&1 && exit 1
db=$address
prints cafe/shop '24 kr 8'
prints cafe/shop@1 'å 14 kr 7'
"$semla" graph "$db" cafe/shop@1 | grep -F 'cafe/shop.main@1 ' >/dev/null
"$semla" calls "$db" cafe/shop@1 | grep -F 'main: () ->' >/dev/null
refuses "$semla" set "$db" <late
says 'prices.twice was removed in save'
"$semla" copy "$db" safe.semla
"$semla" history "$db" >expected
"$semla" history safe.semla | diff expected -

# The project command can only reach an editor, even on a disconnected client.
export SEMLA_EDITOR=$address
"$project" history | diff expected -
"$project" show prices.double | grep -F -- '--- prices @'
refuses "$project" new
refuses "$project" serve
refuses env SEMLA_EDITOR=shop.semla "$project" list
refuses env SEMLA_EDITOR=http://127.0.0.1:1 "$project" list

# Many writers at once: all new definitions get in, and only one version of the same one.
top=$(top prices)
writers=
for i in 1 2 3 4 5 6; do
  printf '%s\n' '--- prices' "extra_$i = $i" "both_$i = extra_$i + $i" | "$project" set --who "new $i" >"new.$i" 2>&1 &
  writers="$writers $!"
  printf '%s\n' "$top" "double = n -> n * 2 + $i" | "$project" set --who "same $i" >"same.$i" 2>&1 &
  writers="$writers $!"
done
wait $writers || true # five of them are refused
test "$(cat new.* | grep -c '^save ')" = 6 || { cat new.* >&2; exit 1; }
test "$(cat same.* | grep -c '^save ')" = 1 || { cat same.* >&2; exit 1; }
test "$(cat same.* | grep -c 'Nothing is saved')" = 5 || { cat same.* >&2; exit 1; }
"$semla" list "$db" prices >said
test "$(grep -c 'extra_\|both_' said)" = 12

# What went in is there when the process is killed in the middle of all this, and nothing is half there.
for i in 1 2 3 4 5 6; do
  for n in 1 2 3 4 5; do
    printf '%s\n' "--- late_$i" "a_$n = $n" "b_$n = a_$n" | "$semla" set "$db" || break
  done >"killed.$i" 2>&1 &
done
sleep 1.5
kill -9 "$server"
sleep 0.2
serve shop.semla
db=$address
"$semla" history "$db" >said
sed -n 's/^\(save .*\)/\1/p' killed.* | while read -r _ number names; do
  grep -Eq "^${number%:}  .*  $names\$" said || { echo "save $number got lost" >&2; exit 1; }
done
for i in 1 2 3 4 5 6; do
  if "$semla" list "$db" "late_$i" >names 2>&1; then
    test "$(grep -c ' a_' names)" = "$(grep -c ' b_' names)"
  fi
done

# Undo a whole save through the shared writer. A stale client cannot undo
# someone else's intervening work, and both old versions are still runnable.
current=$("$semla" history "$db" | awk 'NR == 1 {print $1}')
"$semla" restore "$db" 1 "$current" --who ann >said
says "save $((current + 1)): restored save 1"
prints cafe/shop 'å 14 kr 7'
prints "cafe/shop@$current" '24 kr 8'
refuses "$semla" restore "$db" 1 "$current"
says "changed since you read it"
"$semla" restore "$db" "$current" "$((current + 1))"
prints cafe/shop '24 kr 8'
"$semla" comments "$db" >said
says 'cafe/menu.price_of'

# It makes a copy when it stops.
kill "$server"
wait "$server" || true
copy=$(ls copies | tail -1)
test ! -s shop.semla-wal
"$semla" history "copies/$copy" >expected
"$semla" history shop.semla | diff expected -

# With a token others may ask it, but only with that token.
SEMLA_TOKEN=a-token-of-the-right-length
export SEMLA_TOKEN
serve shop.semla
"$semla" list "$address" >/dev/null
if SEMLA_TOKEN=another-token-of-some-length "$semla" list "$address" >said 2>&1; then exit 1; fi
says '401'
echo "A program in a database can be read, changed and run"
