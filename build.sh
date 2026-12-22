#!/bin/sh
set -eu

cg=${1:-chez}
root=$PWD/build
case "$cg" in
    chez|chez-sep|--prepare) build=$root;      sources="native chez" ;;
    refc)                    build=$root/refc; sources="native refc" ;;
    node)                    build=$root/node; sources=node ;;
    *) echo "Unsupported backend: $cg" >&2; exit 1 ;;
esac

# Refresh only sources, preserving timestamps for incremental compilation.
rm -rf "$build/src"
mkdir -p "$build/src"
cp -Rp [A-Z]*/ *.idr "$build/src/"
for src in $sources; do cp -Rp backends/"$src"/* "$build/src/"; done

[ "$cg" != --prepare ] || exit 0
[ "$#" -gt 0 ] || exec idris2 --build responsible.ipkg
shift
cd "$build/src"
exec idris2 --cg "$cg" --build-dir "$build" --output-dir "$root/exec" -p contrib -p network "$@"
