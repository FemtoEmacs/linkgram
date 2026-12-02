#!/bin/sh
# Stage a relocatable LinkGram package: make dist.
set -eu
cd "$(dirname "$0")/.."
stage=build/dist/linkgram
mkdir -p build/dist
[ ! -e "$stage" ] || mv "$stage" "$(mktemp -d build/dist/previous.XXXXXX)/linkgram"
mkdir -p "$stage/build" "$stage/data"
cp COPYING "$stage/"
cp -R data/en "$stage/data/"
find "$stage/data" -type d -name bkp -prune -exec rm -rf {} +
cp INSTALL.md "$stage/INSTALL.md"
case $(uname -s) in
 MINGW*|MSYS*)
  cp build/liblinkgram.dll "$stage/build/"
  program=build/linkgram-rasp
  [ ! -f "$program.exe" ] || program=$program.exe
  cp "$program" "$stage/build/linkgram-rasp.exe"
  ldd "$stage/build/"* | awk '$3 ~ /^\/ucrt64\// {print $3}' | sort -u > build/dist/dlls.txt
  while IFS= read -r dll; do cp "$dll" "$stage/build/"; done < build/dist/dlls.txt
  cp -R /ucrt64/share/licenses "$stage/runtime-licenses"
  ;;
 Darwin) cp build/liblinkgram.dylib build/linkgram-rasp "$stage/build/" ;;
 *) cp build/liblinkgram.so build/linkgram-rasp "$stage/build/" ;;
esac
printf 'Package: %s\n' "$stage"
