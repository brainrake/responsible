#!/bin/sh
set -e
./build.sh
exec build/exec/hello
