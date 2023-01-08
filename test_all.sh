#!/bin/bash

make

./run_good.sh
./run_bad.sh
./run_tests.sh tests/mine/
./run_tests.sh tests/good/
./run_tests.sh tests/extensions/struct

rm diff.output
rm tmp.output
make clean