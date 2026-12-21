#!/bin/sh
set -eu

cg=${1:-chez}
root=$PWD/build
build=$root
case "$cg" in
    chez|chez-sep|--prepare) backend=chez ;;
    node|refc) backend=$cg; build=$root/$cg ;;
    *) echo "Unsupported backend: $cg" >&2; exit 1 ;;
esac

# Refresh only sources, preserving timestamps for incremental compilation.
rm -rf "$build/src"
mkdir -p "$build/src"
cp -Rp [A-Z]*/ *.idr backends/"$backend"/* "$build/src/"
[ "$backend" = node ] || cp -Rp backends/native/* "$build/src/"

[ "$cg" != --prepare ] || exit 0
[ "$#" -gt 0 ] || exec idris2 --build responsible.ipkg
shift
cd "$build/src"
exec idris2 --cg "$cg" --build-dir "$build" --output-dir "$root/exec" -p contrib -p network "$@"
