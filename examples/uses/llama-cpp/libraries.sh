#!/bin/sh
# Puts llama.cpp, its headers and a model of 1 MB into libraries/, and notes
# where clang's library is. It needs clang, which Xcode's command line tools, a
# Linux package or LLVM for Windows bring. On Windows, run it in Git Bash.
set -eu
mkdir -p libraries
cd libraries

get() { curl -fsSL --retry 5 --retry-all-errors "$1"; }
github=https://github.com/ggml-org/llama.cpp
llama() { get "$github/releases/download/b13844/llama-b13844-bin-$1"; }

suffix=so
case "$(uname -s) $(uname -m)" in
  "Darwin arm64") suffix=dylib; llama macos-arm64.tar.gz | tar xz --strip-components 1 ;;
  "Linux x86_64") llama ubuntu-x64.tar.gz | tar xz --strip-components 1 ;;
  "Linux "*) llama ubuntu-arm64.tar.gz | tar xz --strip-components 1 ;;
  "Darwin "*) echo "llama.cpp has no download for this Mac" >&2; exit 1 ;;
  *) suffix=dll; llama win-cpu-x64.zip > llama.zip; "$SYSTEMROOT/System32/tar.exe" -xf llama.zip ;;
esac
get $github/archive/refs/tags/b13844.tar.gz |
  tar xz --strip-components 1 llama.cpp-b13844/include llama.cpp-b13844/ggml/include
cp include/*.h ggml/include/*.h .
get https://huggingface.co/ggml-org/models/resolve/main/tinyllamas/stories260K.gguf > stories.gguf

clang=$(clang -print-resource-dir | tr '\\' '/')
for library in "$clang"/../../libclang.$suffix* "$clang"/../../../bin/libclang.$suffix; do
  [ -e "$library" ] && break
done
printf '{ "library": "%s" }\n' "$library" > clang.json
