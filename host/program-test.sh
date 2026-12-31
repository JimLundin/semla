#!/bin/sh
# Works on a program in a database, with the tools in DIRECTORY: places.wasm, check.wasm and semla.wasm.
#
#     NODE=node host/program-test.sh DIRECTORY [ADDRESS]
#
# The program is in a file, or in an empty database at Turso with this address, with its token in SEMLA_TOKEN.
set -eu
SEMLA_TOOLS=$(realpath "$1")
export SEMLA_TOOLS
semla=$(realpath "$(dirname "$0")/semla")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
XDG_CACHE_HOME=$work/cache
export XDG_CACHE_HOME
unset SEMLA_WHO
cd "$work"
db=${2:-shop.semla}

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

"$semla" new "$db"
refuses "$semla" new "$db"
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

# Many writers at once: all new definitions get in, and only one version of the same one.
top=$(top prices)
for i in 1 2 3 4 5 6; do
  printf '%s\n' '--- prices' "extra_$i = $i" "both_$i = extra_$i + $i" | "$semla" set "$db" --who "new $i" >"new.$i" 2>&1 &
  printf '%s\n' "$top" "double = n -> n * 2 + $i" | "$semla" set "$db" --who "same $i" >"same.$i" 2>&1 &
done
wait
test "$(cat new.* | grep -c '^save ')" = 6 || { cat new.* >&2; exit 1; }
test "$(cat same.* | grep -c '^save ')" = 1 || { cat same.* >&2; exit 1; }
test "$(cat same.* | grep -c 'Nothing is saved')" = 5 || { cat same.* >&2; exit 1; }
"$semla" list "$db" prices >said
test "$(grep -c 'extra_\|both_' said)" = 12
echo "A program in a database can be read, changed and run"
