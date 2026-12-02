#!/usr/bin/env bash
# Installs the JavaScriptCore shell (`jsc`) from the Ubuntu archive for the
# AWFY and JetStream lanes, which run it with its JIT off (ADR 0178) and on
# (ADR 0234). The
# archive replaces superseded package versions, so the version is recorded
# rather than pinned: the driver writes it into each report's engine metadata,
# and this script prints it with the install time.
#
# apt reads only a sources list of its own here, holding the Ubuntu archive
# for the runner's release, with its own package lists. A runner image's
# third-party sources (packages.microsoft.com answering 403 "no longer
# signed") or a sources list missing the Ubuntu archive line ("Unable to
# locate package") then cannot fail the install. The runner's configured
# sources and package indexes are neither read nor changed; the package
# itself is installed into the system as before.
#
# The archive is reached through apt's mirror method, from a list of Ubuntu
# mirrors that apt tries in order. On x86 that list is the Ubuntu hosts of the
# runner image's own mirror list (/etc/apt/apt-mirrors.txt: its cloud's
# in-region mirror, which is several times faster than the archive itself),
# followed always by archive.ubuntu.com and security.ubuntu.com. Elsewhere it is ports.ubuntu.com, then the archive, which
# carries arm64 from Ubuntu 26.04 on.
#
# When the download fails on every mirror, the refresh and install run again
# after 30 s, then every 60 s, until an attempt would start more than 12
# minutes after the first; an attempt that has started runs to its end. On AWS
# runners the EC2 mirror and the archive have refused the download for 20
# minutes and more while some attempts still got through, and one failed
# attempt takes about 3 minutes, so the bound allows several. Only a failure in
# which every apt error is a failed download is retried; any other error, such
# as an unknown package or a bad signature, fails at once.
set -euo pipefail

package="libjavascriptcoregtk-bin"
started="$(date +%s)"

# shellcheck source=/dev/null
. /etc/os-release
codename="${VERSION_CODENAME:?/etc/os-release names no VERSION_CODENAME}"
architecture="$(dpkg --print-architecture)"
keyring=""
for candidate in /usr/share/keyrings/ubuntu-archive-keyring.gpg /usr/share/keyrings/ubuntu-archive-keyring.pgp; do
  if [ -f "$candidate" ]; then
    keyring="$candidate"
    break
  fi
done
if [ -z "$keyring" ]; then
  echo "install-jsc.sh: no Ubuntu archive keyring in /usr/share/keyrings" >&2
  exit 1
fi

state="$(mktemp -d)"
trap 'sudo rm -rf "$state"' EXIT
# apt downloads as its unprivileged _apt user, which must reach the lists
chmod 0755 "$state"
mkdir -p "$state/sources.list.d" "$state/lists/partial"
mirrors="$state/mirrors.txt"
case "$architecture" in
  amd64 | i386)
    if [ -r /etc/apt/apt-mirrors.txt ]; then
      grep -E '^https?://([a-z0-9-]+\.)*ubuntu\.com/ubuntu/?([[:space:]]|$)' /etc/apt/apt-mirrors.txt >"$mirrors" || true
    fi
    # The archive always follows, so an image list without it still fails over
    printf '%s\n' "http://archive.ubuntu.com/ubuntu/" "http://security.ubuntu.com/ubuntu/" >>"$mirrors"
    ;;
  *)
    printf '%s\n' "http://ports.ubuntu.com/ubuntu-ports/" "http://archive.ubuntu.com/ubuntu/" >"$mirrors"
    ;;
esac
cat >"$state/sources.list.d/ubuntu.sources" <<EOF
Types: deb
URIs: mirror+file:$mirrors
Suites: $codename $codename-updates $codename-security
Components: main universe
Signed-By: $keyring
EOF

# Only the package indexes: no translations, command-not-found or AppStream
# metadata, which the install never reads
apt_options=(
  -o "Dir::Etc::SourceList=/dev/null"
  -o "Dir::Etc::SourceParts=$state/sources.list.d"
  -o "Dir::State::Lists=$state/lists"
  -o "Dir::Cache::pkgcache="
  -o "Dir::Cache::srcpkgcache="
  -o "Acquire::Languages=none"
  -o "Acquire::IndexTargets::deb::CNF::DefaultEnabled=false"
  -o "Acquire::IndexTargets::deb::DEP-11::DefaultEnabled=false"
  # A failed index download is an error, not a warning, so that it is retried
  # rather than leaving install to report "Unable to locate package"
  -o "APT::Update::Error-Mode=any"
  # Error lines start "E: ", which a newer output version writes as "Error: "
  -o "APT::Output-Version=0"
)
# The runner image's Acquire::Retries (1) stays: apt spends each retry on the
# same mirror before it tries the next, so more would slow the failover

# Runs apt-get with its output shown and kept in $apt_log, in English so that
# its errors can be read
apt_log="$state/apt.log"
run_apt() {
  sudo DEBIAN_FRONTEND=noninteractive LC_ALL=C apt-get "${apt_options[@]}" "$@" 2>&1 | tee "$apt_log"
}

# True when apt reported errors and each was a download that failed
download_failed() {
  local errors
  errors="$(grep '^E: ' "$apt_log" || true)"
  [ -n "$errors" ] &&
    ! grep -v -E '^E: (Failed to fetch |Unable to fetch some archives|Some index files failed to download)' <<<"$errors" >/dev/null
}

deadline=$((started + 720))
waits=(30)
attempt=1
# The index is refreshed first, so that the parallel JetStream shards, whose
# reports the merge requires to name one JSC version, install the archive's
# current package rather than whatever each runner image cached.
until run_apt update && run_apt install -y --no-install-recommends "$package"; do
  if ! download_failed; then
    echo "install-jsc.sh: attempt $attempt failed with an error other than a failed download; not retrying" >&2
    exit 1
  fi
  wait_seconds="${waits[$((attempt - 1))]:-60}"
  if [ $(($(date +%s) + wait_seconds)) -gt "$deadline" ]; then
    echo "install-jsc.sh: attempt $attempt could not download from any mirror; giving up after $(($(date +%s) - started)) s" >&2
    exit 1
  fi
  echo "install-jsc.sh: attempt $attempt could not download from any mirror; retrying in $wait_seconds s" >&2
  sleep "$wait_seconds"
  attempt=$((attempt + 1))
done
finished="$(date +%s)"

version="$(dpkg-query -W -f='${Version}' "$package")"
echo "Installed $package $version for $codename ($architecture) in $((finished - started)) s (attempt $attempt), from the mirrors:"
sed 's/^/  /' "$mirrors"
jsc --useJIT=false -e 'print("JavaScriptCore " + (1 + 2))'
