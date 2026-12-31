#!/bin/sh
# Runs host/program-test.sh on a program that is far away, with a stand-in for Turso, and what only matters there.
#
#     NODE=node host/turso-test.sh DIRECTORY
#
set -eu
SEMLA_TOOLS=$(realpath "$1")
SEMLA_TOKEN=right
export SEMLA_TOOLS SEMLA_TOKEN
here=$(realpath "$(dirname "$0")")
semla=$here/semla
work=$(mktemp -d)
servers=
trap 'kill $servers 2>/dev/null || true; rm -rf "$work"' EXIT
cd "$work"

# LOSE FILE
serve() {
  : >address
  LOSE=$1 "${NODE:-node}" "$here/turso-test.mjs" "$2" >address &
  servers="$servers $!"
  for _ in 1 2 3 4 5 6 7 8 9 10; do if [ -s address ]; then break; fi; sleep 0.3; done
  shop=$(cat address)
}
says() { grep -Fq -- "$1" said || { echo "expected '$1', but it said:" >&2; cat said >&2; exit 1; }; }
refuses() { if "$semla" "$@" >said 2>&1 </dev/null; then echo "$* should have been refused" >&2; exit 1; fi; }

serve 0 whole
"$here/program-test.sh" "$SEMLA_TOOLS" "$shop"

serve 2 lost
XDG_CACHE_HOME=$work/one
export XDG_CACHE_HOME
refuses list "$shop"
says 'there is no program at'
"$semla" new "$shop"
refuses new "$shop"
says 'already'
SEMLA_TOKEN=wrong refuses list "$shop"
says "doesn't let you in"
refuses list http://example.com
says 'use https'
printf '%s\n' '--- a' 'one = 1' | "$semla" set "$shop" >said
# The answer to this one gets lost, but it went in, and only once.
printf '%s\n' '--- a' 'two = one + 1' | "$semla" set "$shop" >said
says 'save 2: a.two'
"$semla" history "$shop" >said
test "$(wc -l <said)" = 2

# Another machine sees the same, and a copy that isn't of this program any more is made anew.
"$semla" show "$shop" a >here
XDG_CACHE_HOME=$work/two "$semla" show "$shop" a | diff here -
rm lost
"$semla" new "$shop"
printf '%s\n' '--- b' 'three = 3' | XDG_CACHE_HOME=$work/two "$semla" set "$shop" >said 2>&1
says 'save 1: b.three'
"$semla" list "$shop" >said
test "$(cat said)" = 'b  1 definitions'

# A copy in a file is the whole program, and can be put back at a new address.
"$semla" comment "$shop" b.three 'why?' --who jim
"$semla" copy "$shop" safe.semla
refuses copy "$shop" safe.semla
serve 0 back
"$semla" copy safe.semla "$shop"
refuses copy safe.semla "$shop"
says 'already'
"$semla" history safe.semla >here
"$semla" show safe.semla b >>here
{ "$semla" history "$shop"; "$semla" show "$shop" b; } | diff here -
printf '%s\n' '--- b' 'four = three + 1' | "$semla" set "$shop" >said
says 'save 2: b.four'
echo "A program at Turso can be worked on"
