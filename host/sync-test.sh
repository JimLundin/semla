#!/bin/sh
# Joins copies of a program, with the tools in DIRECTORY.
#
#     NODE=node host/sync-test.sh DIRECTORY
#
set -eu
SEMLA_TOOLS=$(realpath "$1")
export SEMLA_TOOLS
semla=$(realpath "$(dirname "$0")/semla")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"

save() { "$semla" set "$1" --who "$1" >/dev/null; }
says() { grep -Fq -- "$1" said || { echo "expected '$1', but it said:" >&2; cat said >&2; exit 1; }; }
prints() { test "$("$semla" run "$1" shop)" = "$2" || { echo "$1 should print $2" >&2; exit 1; }; }
refuses() {
  cp "$2" before
  if "$semla" "$@" >said 2>&1; then echo "$* should have been refused" >&2; exit 1; fi
  "$semla" history "$2" >now; "$semla" history before | diff - now
}
start() {
  rm -f start ann bo
  "$semla" new start
  save start <<'EOF'
--- prices
export Size: { Small, Large }
export price = { Small -> 20, Large -> 27 }
export fee = 1

--- shop
import prices
from prices import Large
from terminal import Print!
total = size -> prices.price(size) + prices.fee
export main = () -> Print!("{total(Large)} kr")
EOF
  cp start ann
  cp start bo
}

# Different definitions, new ones with the same numbers, and imports of the same module.
start
"$semla" show ann prices.price | sed '2,$s/27/30/' | save ann
printf '%s\n' '--- shop' 'from prices import Small' 'small = () -> total(Small)' | save ann
"$semla" show bo prices.fee | sed '2,$s/= 1/= 2/' | save bo
printf '%s\n' '--- shop' 'from prices import Size' 'Order: (.size -> Size)' '--- extra' 'one = 1' | save bo
"$semla" sync ann bo >said
says 'took in 2 saves, and put 2 saves of this copy on top'
prints ann '32 kr'
"$semla" show ann shop >said
says 'from prices import Large, Size, Small'
says 'Order: (.size -> Size)'
says 'small = () -> total(Small)'
"$semla" check ann >/dev/null
"$semla" history ann >said
test "$(wc -l <said)" = 5
"$semla" sync bo ann >said
says 'took in 2 saves'
"$semla" history ann >a
"$semla" history bo >b
diff a b
"$semla" sync bo ann >said
says 'nothing new'
# And on from there.
"$semla" show bo prices.fee | sed '2,$s/= 2/= 3/' | save bo
"$semla" sync ann bo >said
says 'took in 1 save'
prints ann '33 kr'

# A new name in one copy, and a change in the other, both ways around.
for first in ann bo; do
  start
  second=$(if [ "$first" = ann ]; then echo bo; else echo ann; fi)
  "$semla" rename ann prices.price cost >/dev/null
  "$semla" show bo prices.price | sed '2,$s/27/40/' | save bo
  printf '%s\n' '--- shop' 'twice = size -> prices.price(size) * 2' | save bo
  "$semla" sync "$first" "$second" >/dev/null
  prints "$first" '41 kr'
  "$semla" show "$first" shop prices >said
  says 'twice = size -> prices.cost(size) * 2'
  says 'export cost = { Small -> 20, Large -> 40 }'
  "$semla" show "$first" shop.total | sed '2,$s/ + / * 2 + /' | save "$first"
  prints "$first" '81 kr'
done

# The same definition in both.
start
"$semla" show ann prices.price | sed '2,$s/27/30/' | save ann
"$semla" show bo prices.price | sed '2,$s/27/40/' | save bo
"$semla" show ann prices.price | sed '2,$s/30/31/' | save ann
refuses sync ann bo
says '--- prices.price, mine'
says 'Large -> 40'
cp ann ann2
"$semla" sync ann bo --mine prices.price >/dev/null
prints ann '32 kr'
"$semla" sync ann2 bo --theirs prices.price >/dev/null
prints ann2 '41 kr'

# Two new names for the same definition.
start
"$semla" rename ann prices.price cost >/dev/null
"$semla" rename bo prices.price charge >/dev/null
refuses sync ann bo
says '--- prices.price, theirs'
"$semla" sync ann bo --mine prices.price >/dev/null
prints ann '28 kr'
"$semla" show ann prices.cost >/dev/null

# The same change in both is no clash, and neither is the same new definition.
start
for copy in ann bo; do
  "$semla" show "$copy" prices.price | sed '2,$s/27/30/' | save "$copy"
  printf '%s\n' '--- shop' 'new = 1' | save "$copy"
done
"$semla" sync ann bo >/dev/null
prints ann '31 kr'
start
printf '%s\n' '--- shop' 'new = 1' | save ann
printf '%s\n' '--- shop' 'new = 2' | save bo
refuses sync ann bo
says '--- shop.new, theirs'

# A text that was read before the copies were joined can't hide what came in.
start
printf '%s\n' '--- shop' 'new = 1' | save ann
"$semla" show ann prices.price >read
"$semla" show bo prices.price | sed '2,$s/27/40/' | save bo
"$semla" sync ann bo >/dev/null
if "$semla" set ann <read >said 2>&1; then echo "an old text was saved" >&2; exit 1; fi
says 'Read it again'

# One removes what the other changes, or begins to use.
start
"$semla" show ann shop.total | sed '2,$s/ + .*//' | save ann
"$semla" remove ann prices.fee >/dev/null
"$semla" show bo prices.fee | sed '2,$s/= 1/= 2/' | save bo
refuses sync ann bo
says 'it was removed'
refuses sync bo ann
start
printf '%s\n' '--- shop' 'other = () -> prices.fee' | save bo
"$semla" show ann shop.total | sed '2,$s/ + .*//' | save ann
"$semla" remove ann prices.fee >/dev/null
refuses sync ann bo
says 'exports no `fee`'

"$semla" new else
printf "%s\n" "--- a" "b = 1" | save else
refuses sync ann else
says "isn't a copy of the same program"
echo "Copies of a program can be joined"
