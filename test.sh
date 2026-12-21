#!/bin/sh
set -eu
rm -f build/exec/responsible-tests build/exec/responsible-tests-node \
      build/exec/conduit-chez build/exec/conduit-node build/exec/conduit-tests build/exec/conduit-cli

(
    ./build.sh chez -o responsible-tests Tests/Main.idr
    build/exec/responsible-tests
    ./build.sh chez -o conduit-chez Examples/Conduit/Server.idr
    ./build.sh chez -o conduit-tests Examples/Conduit/TestHTTP.idr
    ./build.sh chez -o conduit-cli Examples/Conduit/CLI.idr
) &
native=$!
(
    ./build.sh node -o responsible-tests-node Tests/Main.idr
    node build/exec/responsible-tests-node
    ./build.sh node -o conduit-node Examples/Conduit/Server.idr
) &
js=$!

status=0
wait "$native" || status=$?
wait "$js" || status=$?
[ "$status" -eq 0 ] || exit "$status"
node --test Examples/Conduit/Test.js
