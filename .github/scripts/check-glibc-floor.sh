#!/usr/bin/env bash

# Fails when a Linux binary needs a newer glibc than its target allows.
# glibc_limit below is the one place that sets each target's limit, with the
# reason next to it. A binary needs the newest symbol version it references
# from glibc's libraries (its ELF version needs, .gnu.version_r): a system
# whose glibc is older refuses to start it ("version `GLIBC_2.35' not found").
#
# Usage: check-glibc-floor.sh <target> <file-or-directory>...
#
# Checks every ELF file given, and every ELF file below a directory given;
# other files are skipped, and finding no ELF file at all is an error.
# readelf reads the ELF files of any architecture, so the aarch64 binaries
# check on the x86-64 runner that cross-compiles them.

set -euo pipefail

# The newest glibc version a target's binaries may need, and why.
glibc_limit() {
  case "$1" in
    # The website's build runs the linux-x64 binaries of every version it
    # vendors (website/scripts/fetch-binaries.ts) to learn what each supports,
    # and offers a version in the playground only when they answer. It builds
    # on Vercel's build image, Amazon Linux 2023, whose glibc is 2.34
    # (https://vercel.com/docs/builds/build-image). A binary that needs a newer
    # glibc cannot start there, and the playground loses that version (#2574).
    x86_64-linux) echo 2.34 ;;
    # docs/build-system.md promises linux-arm64 users glibc 2.17, the first
    # aarch64 glibc, which the Ubuntu 18.04 link libraries the build links
    # against meet.
    aarch64-linux) echo 2.17 ;;
    *) return 1 ;;
  esac
}

usage() {
  echo "Usage: $0 <x86_64-linux|aarch64-linux> <file-or-directory>..." >&2
  exit 2
}

[ "$#" -ge 2 ] || usage
target="$1"
shift
limit="$(glibc_limit "$target")" || usage

# true when version $1 is newer than version $2 (both numeric, as 2.2.5)
newer_than() {
  [ "$1" != "$2" ] && [ "$(printf '%s\n%s\n' "$1" "$2" | sort -V | tail -n 1)" = "$1" ]
}

is_elf() {
  [ "$(od -An -tx1 -N4 "$1" 2>/dev/null | tr -d ' \n')" = "7f454c46" ]
}

# The GLIBC_* versions in a file's version needs, one per line.
needed_glibc_versions() {
  readelf -V -W "$1" | awk '
    /^Version needs section/ { needs = 1; next }
    /^Version (symbols|definition) section/ { needs = 0 }
    needs && match($0, /Name: GLIBC_[^ ]+/) { print substr($0, RSTART + 12, RLENGTH - 12) }
  ' | sort -u -V
}

listing="$(mktemp)"
trap 'rm -f "$listing"' EXIT

files=()
for path in "$@"; do
  if [ -d "$path" ]; then
    # listed in the foreground, so that a directory find cannot read fails the
    # check instead of leaving the files below it unchecked
    if ! find "$path" -type f -print0 | sort -z > "$listing"; then
      echo "::error::Could not list every file below $path"
      exit 1
    fi
    while IFS= read -r -d '' file; do
      files+=("$file")
    done < "$listing"
  elif [ -f "$path" ]; then
    files+=("$path")
  else
    echo "::error::No such file or directory: $path"
    exit 1
  fi
done

checked=0
status=0
for file in ${files[@]+"${files[@]}"}; do
  is_elf "$file" || continue
  checked=$((checked + 1))
  # an assignment, not a process substitution, so that readelf failing fails
  # the check instead of reading as a binary that needs nothing
  if ! versions="$(needed_glibc_versions "$file")"; then
    echo "::error file=$file::readelf could not read the version needs of $file"
    status=1
    continue
  fi
  newest=""
  over=()
  while IFS= read -r version; do
    [ -n "$version" ] || continue
    newest="$version"
    # GLIBC_PRIVATE and any other non-numeric version is never portable.
    if ! printf '%s\n' "$version" | grep -Eq '^[0-9]+(\.[0-9]+)*$' || newer_than "$version" "$limit"; then
      over+=("$version")
    fi
  done <<< "$versions"

  if [ "${#over[@]}" -eq 0 ]; then
    echo "$file: needs glibc ${newest:-(none)}; the limit for $target is $limit"
    continue
  fi

  status=1
  # the dynamic symbols bound to those versions, such as hypot@GLIBC_2.35
  symbols="$(readelf --dyn-syms -W "$file" | awk -v over=" ${over[*]} " '
    { for (i = 1; i <= NF; i++) {
        at = index($i, "@GLIBC_")
        if (at && index(over, " " substr($i, at + 7) " ")) print $i
    } }' | sort -u | tr '\n' ' ')"
  echo "::error file=$file::$file needs glibc ${over[*]}, newer than $target's limit of $limit (.github/scripts/check-glibc-floor.sh): ${symbols% }"
done

if [ "$checked" -eq 0 ]; then
  echo "::error::No ELF file found in: $*"
  exit 1
fi

if [ "$status" -ne 0 ]; then
  echo "::error::$target binaries must start on glibc $limit; link them against an older glibc's libraries or stop using the symbols above."
fi
exit "$status"
