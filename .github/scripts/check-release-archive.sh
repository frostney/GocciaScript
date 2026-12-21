#!/usr/bin/env bash

# Checks a packaged release archive before it is published: every binary
# derived from the source/app/*.dpr entrypoints must sit at the archive's top
# level, <archive-base-name>/<name>, and every one without an .exe suffix must
# carry the executable bit for user, group and other. Windows binaries (.exe)
# are only checked for presence, since Windows ignores Unix file modes. The
# WebAssembly archive (gocciascript-<label>-wasm32-wasip1.tar.gz) holds the
# modules package-release-archive.sh --wasm-modules lists instead, as
# <name>.wasm, checked for presence, with ICU's data under icu/ and its
# license. Every archive must carry the fixtures/ its tests read, and a
# native one the FFI fixture library for its platform (#2874).
#
# Run from the repository root, like stage-build-artifacts.sh, so the
# entrypoint list matches the binaries that script stages.

set -euo pipefail

usage() {
  echo "Usage: $0 <archive.tar.gz|archive.zip>..." >&2
  exit 1
}

if [ "$#" -lt 1 ]; then
  usage
fi

shopt -s nullglob

entrypoints=(./source/app/*.dpr)
if [ "${#entrypoints[@]}" -eq 0 ]; then
  echo "::error::No .dpr entrypoints found in source/app/"
  exit 1
fi

# the applications the wasm32-wasip1 build ships, as package-release-archive.sh lists them
wasm_modules_list="$(bash "$(dirname "${BASH_SOURCE[0]}")/package-release-archive.sh" --wasm-modules)"
# a read loop rather than mapfile, which macOS's bash 3.2 lacks
wasm_modules=()
while IFS= read -r module; do
  wasm_modules+=("$module")
done <<< "$wasm_modules_list"

status=0

# Reports the first entry of the listing whose path matches an extended
# regular expression, or fails the archive when there is none.
require_entry() {
  local regex="$1" entry
  entry="$(awk -v regex="$regex" '$2 ~ regex { print $2; exit }' <<< "$listing")"
  if [ -z "$entry" ]; then
    echo "::error::$archive has no entry matching $regex"
    status=1
  else
    echo "  $entry"
  fi
}

for archive in "$@"; do
  if [ ! -f "$archive" ]; then
    echo "::error::Archive not found: $archive"
    status=1
    continue
  fi

  base="$(basename "$archive")"
  # GNU tar, bsdtar and zipinfo all print the mode first and the path last;
  # zipinfo's header and trailer lines never match a binary path below.
  case "$base" in
    *.tar.gz)
      root="${base%.tar.gz}"
      list_command=(tar -tvzf "$archive")
      ;;
    *.zip)
      root="${base%.zip}"
      list_command=(zipinfo "$archive")
      ;;
    *)
      echo "::error::Unsupported archive type: $archive"
      status=1
      continue
      ;;
  esac

  if ! listing="$("${list_command[@]}" | awk '{ print $1, $NF }')"; then
    echo "::error::Could not list $archive"
    status=1
    continue
  fi

  echo "Checking $archive"
  case "$root" in
    *-wasm32-wasip1)
      for module in "${wasm_modules[@]}"; do
        entry="$root/$module.wasm"
        mode="$(awk -v path="$entry" '$2 == path { print $1; exit }' <<< "$listing")"
        if [ -z "$mode" ]; then
          echo "::error::$archive does not contain $entry"
          status=1
        else
          echo "  $mode $entry (WebAssembly module, mode not checked)"
        fi
      done
      # ICU's data, which the modules read from the directory a host offers them at /.goccia/icu, and its license
      require_entry "^$root/icu/icudt[0-9]+l[.]dat\$"
      require_entry "^$root/ICU-LICENSE[.]txt\$"
      require_entry "^$root/fixtures/modules/[^/]+[.]js\$"
      continue
      ;;
  esac
  # the fixtures the tests read, and the library the FFI tests open
  require_entry "^$root/fixtures/modules/[^/]+[.]js\$"
  case "$root" in
    *-macos-*)   require_entry "^$root/fixtures/ffi/libfixture[.]dylib\$" ;;
    *-linux-*)   require_entry "^$root/fixtures/ffi/libfixture[.]so\$" ;;
    *-windows-*) require_entry "^$root/fixtures/ffi/libfixture[.]dll\$" ;;
  esac

  for src in "${entrypoints[@]}"; do
    name="$(basename "${src%.dpr}")"
    mode=""
    entry=""
    for candidate in "$root/$name" "$root/$name.exe"; do
      mode="$(awk -v path="$candidate" '$2 == path { print $1; exit }' <<< "$listing")"
      if [ -n "$mode" ]; then
        entry="$candidate"
        break
      fi
    done

    if [ -z "$entry" ]; then
      echo "::error::$archive does not contain $root/$name"
      status=1
      continue
    fi

    case "$entry" in
      *.exe)
        echo "  $mode $entry (Windows binary, mode not checked)"
        ;;
      *)
        if [[ "$mode" =~ ^-..x..x..x ]]; then
          echo "  $mode $entry"
        else
          echo "::error::$entry in $archive has mode $mode; release binaries must be executable (-rwxr-xr-x)"
          status=1
        fi
        ;;
    esac
  done
done

exit "$status"
