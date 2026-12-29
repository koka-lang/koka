#!/bin/sh
# Builds every set benchmark in this directory and prints one result line per case, in both modes.
# Usage, from this directory: ./run.sh <koka> [koka flags...]   (for example: ./run.sh koka -O2, or ./run.sh koka -O2 --typedc)
# The Koka binary is built from the repository's own lib; the other compilers come from the PATH.
set -e
KOKA=${1:-koka}
[ $# -gt 0 ] && shift
FLAGS=${*:--O2}
OUT=.bench
mkdir -p $OUT
$KOKA $FLAGS --builddir=$OUT/koka -o $OUT/set-bench set-bench.kk
rustc -C opt-level=3 -o $OUT/bench-rs bench.rs
clang++ -O2 -std=c++20 -o $OUT/bench-cpp bench.cpp
ocamlfind ocamlopt -O3 -package unix -linkpkg -o $OUT/bench-ml bench.ml
# Without these flags GHC floats the timed set operation out of its repetition loop.
ghc -O2 -fno-full-laziness -fno-cse -outputdir $OUT/hs -o $OUT/bench-hs bench.hs
javac -d $OUT Bench.java
for kt in int str pair; do
  for mode in "" consume; do
    $OUT/set-bench mono $kt $mode
    $OUT/bench-rs $kt $mode
    $OUT/bench-cpp $kt $mode
    $OUT/bench-ml $kt $mode
    $OUT/bench-hs $kt $mode
    java -cp $OUT Bench $kt $mode
  done
done
