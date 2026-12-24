#!/usr/bin/env sh
# GocciaScript installer — macOS & Linux.
#
# Usage:
#   curl -fsSL https://gocciascript.dev/install.sh | sh
#
# Honors the following environment variables:
#   INSTALL_DIR  — where to drop the binaries (default: /usr/local/bin);
#                  created when it does not exist
#   GOCCIA_VERSION — tag to install (default: latest release)
#   GOCCIA_REPO  — GitHub owner/repo (default: frostney/GocciaScript)
#
# The release ships a single archive per OS / arch; we extract it
# under a temp dir, then move the three executables (GocciaRunner,
# GocciaTestRunner, GocciaREPL) into INSTALL_DIR. Releases before 0.14 ship
# GocciaScriptLoader instead of GocciaRunner; a pinned GOCCIA_VERSION installs
# whichever runner its archive carries.

set -e

REPO="${GOCCIA_REPO:-frostney/GocciaScript}"
INSTALL_DIR="${INSTALL_DIR:-/usr/local/bin}"

# Trim every trailing slash, not just one: "/usr/local/bin//" must match the
# PATH entry "/usr/local/bin" or the installer prints a false "add it to your
# PATH" hint. A bare "/" is left intact — reducing it to "" would report an
# empty install location and probe PATH for "".
while [ "$INSTALL_DIR" != "/" ] && [ "$INSTALL_DIR" != "${INSTALL_DIR%/}" ]; do
  INSTALL_DIR="${INSTALL_DIR%/}"
done

# The script changes into a temp dir before it installs, so a relative path is
# read from the directory it was started in. The shell leaves a quoted "~" as
# it is.
case "$INSTALL_DIR" in
  /*) ;;
  \~ | \~/*) INSTALL_DIR="${HOME}${INSTALL_DIR#?}" ;;
  .) INSTALL_DIR="$PWD" ;;
  *) INSTALL_DIR="${PWD}/${INSTALL_DIR#./}" ;;
esac

err() { printf 'install.sh: %s\n' "$*" >&2; exit 1; }

# --- detect OS -------------------------------------------------------
case "$(uname -s)" in
  Darwin) OS="macos"; EXT="zip" ;;
  Linux)  OS="linux"; EXT="tar.gz" ;;
  *) err "unsupported OS: $(uname -s) — try the Windows installer (install.ps1)" ;;
esac

# --- detect arch -----------------------------------------------------
case "$(uname -m)" in
  arm64|aarch64) ARCH="arm64" ;;
  x86_64|amd64)  ARCH="x64"   ;;
  *) err "unsupported arch: $(uname -m)" ;;
esac

# --- resolve version -------------------------------------------------
if [ -n "$GOCCIA_VERSION" ]; then
  TAG="$GOCCIA_VERSION"
else
  command -v curl >/dev/null 2>&1 || err "curl is required"
  TAG="$(curl -fsSL "https://api.github.com/repos/${REPO}/releases/latest" \
    | grep -E '"tag_name":' | head -n1 | sed -E 's/.*"([^"]+)".*/\1/')"
  [ -n "$TAG" ] || err "could not resolve latest release"
fi
VERSION="${TAG#v}"

ASSET="gocciascript-${VERSION}-${OS}-${ARCH}.${EXT}"
URL="https://github.com/${REPO}/releases/download/${TAG}/${ASSET}"

# --- download + extract ---------------------------------------------
TMPDIR="$(mktemp -d 2>/dev/null || mktemp -d -t goccia-install)"
trap 'rm -rf "$TMPDIR"' EXIT INT TERM

printf 'Downloading %s\n' "$ASSET"
curl -fsSL -o "${TMPDIR}/${ASSET}" "$URL"

cd "$TMPDIR"
case "$EXT" in
  zip)    command -v unzip >/dev/null 2>&1 || err "unzip is required"; unzip -q "$ASSET" ;;
  tar.gz) tar xzf "$ASSET" ;;
esac

# --- install ---------------------------------------------------------
# The directory may not exist yet, as on a Mac where nothing has created
# /usr/local/bin.
mkdir -p "$INSTALL_DIR" 2>/dev/null || true
SUDO=""
if [ ! -w "$INSTALL_DIR" ]; then
  if command -v sudo >/dev/null 2>&1; then
    SUDO="sudo"
  else
    err "cannot write to $INSTALL_DIR, or cannot create it, and sudo is not available — set INSTALL_DIR to a writable location"
  fi
  $SUDO mkdir -p "$INSTALL_DIR"
fi

# The archive expands into a single top-level directory named after the
# release (gocciascript-<version>-<os>-<arch>) with the executables sitting
# at its root. Resolve it by glob rather than by exact name, and keep the
# legacy build/ and flat layouts as fallbacks.
#
# A candidate qualifies only when it holds all three executables. Matching on
# the runner alone would commit to the first directory that happens to have
# it and then hard-fail on the missing sibling, even when a later candidate
# is complete. The runner is GocciaRunner from 0.14 on and GocciaScriptLoader
# before that; prefer the new name.
SRC_DIR=""
RUNNER_BIN=""
PARTIAL_DIR=""
PARTIAL_MISSING=""
for candidate in "gocciascript-${VERSION}-${OS}-${ARCH}" gocciascript-*/ build .; do
  candidate="${candidate%/}"
  [ -d "$candidate" ] || continue
  runner=""
  for name in GocciaRunner GocciaScriptLoader; do
    if [ -f "${candidate}/${name}" ]; then
      runner="$name"
      break
    fi
  done
  missing=""
  [ -n "$runner" ] || missing=" GocciaRunner"
  for bin in GocciaTestRunner GocciaREPL; do
    [ -f "${candidate}/${bin}" ] || missing="${missing} ${bin}"
  done
  if [ -z "$missing" ]; then
    SRC_DIR="$candidate"
    RUNNER_BIN="$runner"
    break
  fi
  # Keep the first runner-bearing candidate for diagnostics: it is the one
  # that looked like a GocciaScript layout, so its missing files are what
  # the user needs to hear about if nothing else qualifies.
  if [ -z "$PARTIAL_DIR" ] && [ -n "$runner" ]; then
    PARTIAL_DIR="$candidate"
    PARTIAL_MISSING="${missing# }"
  fi
done

if [ -z "$SRC_DIR" ]; then
  # Every release archive carries all three; a missing one means a broken
  # download or a layout change, so fail rather than report a partial
  # install as success.
  [ -z "$PARTIAL_DIR" ] || err "incomplete archive ${ASSET}: ${PARTIAL_DIR} is missing ${PARTIAL_MISSING}"
  err "could not find GocciaRunner, GocciaTestRunner and GocciaREPL in $ASSET"
fi

for bin in "$RUNNER_BIN" GocciaTestRunner GocciaREPL; do
  src="${SRC_DIR}/${bin}"
  chmod +x "$src"
  $SUDO mv "$src" "${INSTALL_DIR}/${bin}"
done

printf '\nGocciaScript %s installed to %s\n' "$VERSION" "$INSTALL_DIR"

# 0.14 renamed GocciaScriptLoader to GocciaRunner and merged
# GocciaSandboxRunner into it. The version just installed wins: the other
# generation's runner binaries in this same directory are removed, so a
# pinned downgrade does not leave a newer GocciaRunner first on PATH, and an
# upgrade does not leave the retired names behind. Nothing outside
# INSTALL_DIR is touched.
if [ "$RUNNER_BIN" = "GocciaRunner" ]; then
  OTHER_GENERATION="GocciaScriptLoader GocciaSandboxRunner"
else
  OTHER_GENERATION="GocciaRunner"
fi
for stale in $OTHER_GENERATION; do
  if [ -e "${INSTALL_DIR}/${stale}" ] || [ -L "${INSTALL_DIR}/${stale}" ]; then
    $SUDO rm -f "${INSTALL_DIR}/${stale}"
    printf 'Removed %s/%s, which belongs to a different GocciaScript release than %s.\n' "$INSTALL_DIR" "$stale" "$VERSION"
  fi
done
case ":${PATH}:" in
  *":${INSTALL_DIR}:"*) ;;
  *) printf 'Add %s to your PATH if it is not already there.\n' "$INSTALL_DIR" ;;
esac
