#!/bin/sh
set -eu
rm -f build/exec/responsible-tests
idris2 -p contrib -p network -o responsible-tests Tests/Main.idr
exec build/exec/responsible-tests
