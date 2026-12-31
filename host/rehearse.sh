#!/bin/sh
# Exercise a backup on Linux with neither network nor checkout mounted.
# Usage: host/rehearse.sh BACKUP CHECKSUMS_DIGEST EMPTY_SCRATCH_DIRECTORY
set -eu
if [ "$#" -ne 3 ]; then echo "usage: $0 BACKUP DIGEST NEW_DIRECTORY" >&2; exit 2; fi
umask 077
kit=$(realpath -e "$1")
mkdir "$3"
scratch=$(realpath "$3")
offline() {
  bwrap --unshare-all --die-with-parent --clearenv --setenv PATH /usr/bin:/bin \
    --ro-bind /usr /usr --symlink usr/bin /bin --symlink usr/lib /lib --symlink usr/lib64 /lib64 \
    --proc /proc --dev /dev --tmpfs /tmp --ro-bind "$kit" /kit --bind "$scratch" /out --chdir /kit -- "$@"
}
offline host/recover.sh "$2" /out/active
offline ./node --stack-size=30000 --wasm-wasmfx --wasm-stringref host/recovery-test.mjs /out/active
