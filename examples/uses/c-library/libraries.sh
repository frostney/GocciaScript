#!/bin/sh
# Puts raylib, Box2D and their headers into libraries/, and clang.sh
# notes where clang's library is. It needs clang, which Xcode's command line
# tools, a Linux package or LLVM for Windows bring. On Windows, run it in Git Bash.
set -eu
mkdir -p libraries
cd libraries

get() { curl -fsSL --retry 5 --retry-all-errors -o "$1" "https://github.com/$2"; }
raylib() { get raylib.archive "raysan5/raylib/releases/download/6.2/raylib-6.2_$1"; }

prefix=lib suffix=so flags="-shared -fPIC"
case "$(uname -s) $(uname -m)" in
  "Darwin "*) suffix=dylib; raylib macos.tar.gz; tar xzf raylib.archive ;;
  "Linux x86_64") raylib linux_amd64.tar.gz; tar xzf raylib.archive ;;
  "Linux "*) raylib linux_arm64.tar.gz; tar xzf raylib.archive ;;
  *)
    prefix="" suffix=dll flags="-shared -w"
    raylib win64_msvc16.zip
    "$SYSTEMROOT/System32/tar.exe" -xf raylib.archive
    ;;
esac
cp raylib-6.2_*/include/raylib.h raylib-6.2_*/lib/${prefix}raylib.$suffix .

# Box2D publishes its source, which clang builds here.
get box2d.tar.gz erincatto/box2d/archive/refs/tags/v3.2.0.tar.gz
tar xzf box2d.tar.gz
cp -R box2d-3.2.0/include/box2d .
clang -O2 -ffp-contract=off $flags -Dbox2d_EXPORTS -I box2d-3.2.0/include box2d-3.2.0/src/*.c -o ${prefix}box2d.$suffix

sh ../clang.sh
