#!/bin/sh
# Pack a closed snapshot, one reader seed and its host for an offline restore.
set -eu
if [ "$#" -ne 3 ]; then
  echo "usage: $0 DATABASE_OR_URL CODEBASE.wasm NEW_DIRECTORY" >&2
  exit 2
fi
umask 077
root=$(cd "$(dirname "$0")" && pwd)
test -s "$2"
mkdir "$3"
out=$(realpath "$3")
mkdir "$out/host"
cp "$2" "$out/seed.wasm"
cp "$root"/*.sql "$root"/reader.html "$root"/semla "$root"/recover.sh "$root"/backup.sh "$root"/rehearse.sh "$out/host/"
for name in codebase commands contracts far graph-edit graph-program incremental library program reading \
    present rebuild recovery-test refused run semla serve signatures store tool; do
  cp "$root/$name.mjs" "$out/host/"
done
mkdir -p "$out/host/node_modules"
cp -R "$root/node_modules/@tursodatabase" "$out/host/node_modules/"
if [ -n "$(find "$out/host/node_modules" -type l -print -quit)" ]; then
  echo "Install the host with npm ci --prefix host --ignore-scripts before making a backup." >&2
  exit 1
fi
cp "$(command -v "${NODE:-node}")" "$out/node"
"$root/semla" copy "$1" "$out/backup.semla"
cd "$out"
# Write the completion marker last. Keep its digest outside the backup.
find backup.semla seed.wasm node host -type f -print0 | LC_ALL=C sort -z | xargs -0 sha256sum >CHECKSUMS.part
mv CHECKSUMS.part CHECKSUMS
sha256sum CHECKSUMS
