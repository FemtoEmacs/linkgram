#!/bin/sh
# How much of Link Grammar's C still runs when linkgram parses: the measure
# of the port's progress (README, "Convergence").  Builds a copy of the C
# library with line coverage in build/coverage/, opens the dictionary, then
# opens it and parses the first N sentences of tests/token-sentences.txt,
# and prints, for each C file, the lines run by the parses beyond those run
# by opening the dictionary, and their total; then the number of calls of
# C functions made by the parses (each call of a C function from Lisp is a
# crossing of the boundary), and the functions called most.
# Run from the linkgram folder: sh tools/c-coverage.sh [N]   (default 300)
# Needs gcov (with gcc; on macOS, Xcode's gcov is llvm-cov's).
set -e
N=${1:-300}
ROOT=$(pwd)
W=$ROOT/build/coverage
rm -rf "$W"
mkdir -p "$W"
cp -R c src data vendor Makefile VERSION "$W"/
cd "$W"
make CFLAGS="-O0 --coverage" SHARED="-shared --coverage" build/liblinkgram.so > build-log.txt 2>&1 ||
  make CFLAGS="-O0 --coverage" SHARED="-dynamiclib --coverage" build/liblinkgram.so > build-log.txt 2>&1
cat > open.lisp <<LISP
(load "$W/src/lg.lisp")
(in-package #:linkgram)
(open-dictionary)
LISP
cat > parse.lisp <<LISP
(load "$W/src/lg.lisp")
(in-package #:linkgram)
(open-dictionary)
(with-open-file (in "$ROOT/tests/token-sentences.txt" :external-format :utf-8)
  (loop for line = (read-line in nil) for i below $N while line
        unless (zerop (length line)) do (parse line :partial t)))
LISP
calls () {
  rm -f ./*.gcov
  for f in $(find build/obj -name '*.gcda'); do
    src=c/${f#build/obj/}; src=${src%.gcda}.c
    gcov -b -o "$(dirname "$f")" "$src" > /dev/null 2>&1 || true
  done
  cat ./*.c.gcov 2>/dev/null | awk '/^function /{print $2, $4}' | sort
  rm -f ./*.gcov
}
lines () {
  for f in $(find build/obj -name '*.gcda'); do
    src=c/${f#build/obj/}; src=${src%.gcda}.c
    gcov -n -o "$(dirname "$f")" "$src" 2>/dev/null |
      awk -v s="$src" '$0 ~ "^File .*" s {getline; sub(/Lines executed:/,""); sub(/%/,""); printf "%s %d\n", s, $1*$3/100+0.5; exit}'
  done | sort
}
find build/obj -name '*.gcda' -exec rm {} +
sbcl --dynamic-space-size 4096 --script open.lisp > /dev/null 2>&1
lines > open.txt
calls > open-calls.txt
find build/obj -name '*.gcda' -exec rm {} +
sbcl --dynamic-space-size 4096 --script parse.lisp > /dev/null 2>&1
lines > parse.txt
calls > parse-calls.txt
join -a1 -e0 -o 0,1.2,2.2 parse.txt open.txt |
  awk '{d=$2-$3; if (d>0) print d, $1; t+=d} END{print t, "C lines run by parsing, beyond opening the dictionary"}' |
  sort -n
join -a1 -e0 -o 0,1.2,2.2 parse-calls.txt open-calls.txt |
  awk '{d=$2-$3; if (d>0) print d, $1; t+=d} END{print t, "C function calls made by parsing"}' |
  sort -n | tail -11
