#!/bin/sh
set -eu
idris2 -p contrib -p network -o responsible-tests Tests.idr
exec build/exec/responsible-tests
