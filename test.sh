#!/bin/sh
set -eu
rm -f build/exec/responsible-tests build/exec/responsible-tests-node build/exec/conduit-node build/exec/conduit-tests
idris2 -p contrib -p network -o responsible-tests Tests/Main.idr
build/exec/responsible-tests
./build.sh node -o responsible-tests-node Tests/Main.idr
node build/exec/responsible-tests-node

./build.sh node -o conduit-node Examples/Conduit/Server.idr
idris2 -p contrib -p network -o conduit-tests Tests/Conduit.idr
node --test Tests/Node.js
