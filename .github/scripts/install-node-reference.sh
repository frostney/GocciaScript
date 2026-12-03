#!/usr/bin/env bash

# The Node.js build the JetStream barometer measures as its reference.
#
#   install-node-reference.sh resolve
#     Prints the newest version nodejs.org lists (what actions/setup-node
#     calls `current`), such as v27.0.0. jetstream-plan resolves it once, so
#     every shard of a run measures the same build.
#   install-node-reference.sh install <version>
#     Downloads that exact linux-x64 build, checks it against Node's
#     SHASUMS256.txt, puts it first on the job's PATH and checks that `node`
#     is that version. Any failure fails the step. actions/setup-node was used
#     before and has reported success while leaving a shard on the runner's
#     own Node.js, which the jetstream job's merge then refused (#2580).

set -euo pipefail

dist="https://nodejs.org/dist"

usage() {
  echo "Usage: $0 resolve | install <version>" >&2
  exit 2
}

valid_version() {
  [[ "$1" =~ ^v[0-9]+\.[0-9]+\.[0-9]+(-[0-9A-Za-z.]+)?$ ]]
}

case "${1:-}" in
  resolve)
    [ "$#" -eq 1 ] || usage
    version="$(curl -fsSL --retry 3 "$dist/index.json" | jq -r '.[0].version')"
    if ! valid_version "$version"; then
      echo "::error::nodejs.org listed an unexpected newest version: '$version'" >&2
      exit 1
    fi
    echo "$version"
    ;;
  install)
    [ "$#" -eq 2 ] || usage
    version="$2"
    if ! valid_version "$version"; then
      echo "::error::Not a Node.js version: '$version'" >&2
      exit 1
    fi
    name="node-$version-linux-x64"
    work="$RUNNER_TEMP/node-reference"
    rm -rf "$work"
    mkdir -p "$work"
    curl -fsSL --retry 3 -o "$work/$name.tar.xz" "$dist/$version/$name.tar.xz"
    curl -fsSL --retry 3 -o "$work/SHASUMS256.txt" "$dist/$version/SHASUMS256.txt"
    sha256="$(awk -v f="$name.tar.xz" '$2 == f { print $1 }' "$work/SHASUMS256.txt")"
    if [ -z "$sha256" ]; then
      echo "::error::$version's SHASUMS256.txt lists no $name.tar.xz" >&2
      exit 1
    fi
    echo "$sha256  $work/$name.tar.xz" | shasum -a 256 --check
    tar -C "$work" -xJf "$work/$name.tar.xz"
    echo "$work/$name/bin" >> "$GITHUB_PATH"
    actual="$("$work/$name/bin/node" --version)"
    if [ "$actual" != "$version" ]; then
      echo "::error::The Node.js reference is $actual, not $version" >&2
      exit 1
    fi
    echo "Node.js reference: $actual"
    ;;
  *)
    usage
    ;;
esac
