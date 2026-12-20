#!/bin/sh
set -eu
[ "$#" -gt 0 ] || exec idris2 --build responsible.ipkg

cg=$1
shift
root=$PWD
if [ "$cg" = node ]; then
    mkdir -p build/node/src
    cd build/node/src
    # Link the Node transport first, then fill in the shared modules.
    cp -Rsn "$root"/backends/node/* "$root"/[A-Z]*/ "$root"/*.idr .
fi
exec idris2 --cg "$cg" --build-dir "$root/build/$cg" --output-dir "$root/build/exec" -p contrib -p network "$@"
