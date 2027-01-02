#!/usr/bin/env bash
# Vercel "Ignored Build Step" (wired from website/vercel.json → ignoreCommand).
#   exit 0 → skip the build
#   exit 1 → build
#
# Two reasons to build:
#   1. A file the site is built from changed between a base commit and this
#      one: one of `site_paths` below, which says why each is there.
#      Checking website/ alone left docs-only merges off the live site.
#      website/scripts/check-site-paths.ts, part of the website's
#      `bun run test`, fails when the site is built from a file outside them.
#      Which commit is the base (the branch's last successful deployment, a
#      production commit's parent, or where a branch with no deployment yet
#      left the production branch) is described in website/README.md, "Which
#      commits are built".
#   2. The newest published stable release is not among the tags the *live*
#      site vendored. Release commits touch only CHANGELOG.md, so reason 1
#      never fires for them, and the playground kept serving whatever engine
#      set the last website commit happened to vendor (that is how 0.11.0
#      shipped without ever reaching the site). The release workflow POSTs a
#      Vercel deploy hook once the release assets exist; this check is what
#      lets that deployment through, and it self-corrects any other way the
#      site falls behind a release.
#
# Reason 2 compares two public sources and needs no credentials:
#   - GitHub's `releases/latest`, which excludes drafts and prereleases, so
#     the rolling `nightly` never counts as the newest stable.
#   - This project's own `/api/versions`, which reports what the deployed
#     build actually staged under vendor/.
# Comparing against the live site rather than against git history is what
# makes it idempotent: once a deployment has vendored the tag the check goes
# quiet, however many deployments the release triggered on the way.
#
# The GitHub token is GITHUB_TOKEN, or GITHUB_ARTIFACT_TOKEN when that is
# unset or empty (the order website/scripts/lib/github-token.ts keeps), and
# goes to https://api.github.com/ only. A request GitHub refuses with it (401,
# 403 or 429: a token it no longer accepts, or its limit) is sent once more
# without it, and the log names the variable and the status the token got.
# Unauthenticated GitHub API access is 60 requests/hour per IP; on exhaustion
# this script fails toward building, and the build then vendors what the live
# site serves (website/scripts/lib/release-lookup.ts).
set -u

target="${VERCEL_GIT_COMMIT_SHA:-HEAD}"
production_branch="${GOCCIA_PRODUCTION_BRANCH:-main}"
# Pathspecs relative to the repository root, so they hold whether Vercel runs
# this from website/ (its Root Directory) or from the root. Each names a whole
# file or directory: git matches the files under a directory, never a longer
# name that starts with an entry. Outside website/ and docs/ (whose every
# Markdown file the docs build compiles) they name files, as a directory such
# as scripts/lib would also rebuild the site for the files in it that the site
# never reads. website/scripts/check-site-paths.ts reads this list.
site_paths=(
  ":(top)website"
  # The repository Markdown that website/source.config.ts compiles into the
  # docs, and the image README.md shows, which the docs build bundles.
  ":(top)README.md"
  ":(top)docs"
  ":(top)logo.svg"
  # Generates the ADR index page's list.
  ":(top)scripts/lib/adr-index.ts"
  # The Examples page shows these programs, which this file reads.
  ":(top)examples"
  ":(top)scripts/lib/example-commands.ts"
  ":(top)scripts/lib/examples.ts"
  # What the programs print whose steps the home page shows.
  ":(top)scripts/library/languages/steps.txt"
  # The WebAssembly host the playground's browser runner shares with the npm
  # package.
  ":(top)packages/gocciascript/src"
  # The nearest TypeScript settings to those files, which the bundler reads.
  ":(top)packages/gocciascript/tsconfig.json"
  # packages/gocciascript/src/fetch-device.ts bundles both.
  ":(top)scripts/lib/fetch-device-codec.mjs"
  ":(top)scripts/lib/fetch-device-net.mjs"
  # Tailwind's source scan reads it to choose the files under website/ that
  # it scans for class names.
  ":(top).gitignore"
)

repo="${GOCCIA_REPO:-frostney/GocciaScript}"
# Where git fetches the repository from in a clone with no `origin`.
repo_url="${GOCCIA_REPO_URL:-https://github.com/${repo}.git}"
latest_release_url="${GOCCIA_LATEST_RELEASE_URL:-https://api.github.com/repos/${repo}/releases/latest}"
site_versions_url="${GOCCIA_SITE_VERSIONS_URL:-https://www.gocciascript.dev/api/versions}"

github_token_variable=""
if [ -n "${GITHUB_TOKEN:-}" ]; then
  github_token_variable="GITHUB_TOKEN"
elif [ -n "${GITHUB_ARTIFACT_TOKEN:-}" ]; then
  github_token_variable="GITHUB_ARTIFACT_TOKEN"
fi

# Echo a URL's body, or nothing on any failure. The GitHub token goes to the
# GitHub API only, never to the site. Status lines go to stderr, since the
# body is captured.
fetch_url() {
  case "$1" in
    https://api.github.com/*)
      if [ -n "$github_token_variable" ]; then
        # The body, then the status on a line of its own. No --retry here:
        # curl would send the token again by itself after a 408, 429, 500,
        # 502, 503 or 504, and wait out a Retry-After first.
        answer="$(curl -sS --max-time 10 -w '\n%{http_code}' \
          -H "Accept: application/vnd.github+json" \
          -H "Authorization: Bearer ${!github_token_variable}" "$1" 2>/dev/null)"
        status="${answer##*$'\n'}"
        echo "GitHub answered HTTP ${status} with ${github_token_variable}." >&2
        case "$status" in
          2??)
            printf '%s' "${answer%$'\n'*}"
            return 0
            ;;
          401 | 403 | 429)
            echo "Retrying without a token." >&2
            ;;
          *)
            return 1
            ;;
        esac
      fi
      curl -fsS --max-time 10 --retry 1 \
        -H "Accept: application/vnd.github+json" "$1" 2>/dev/null
      ;;
    *)
      curl -fsS --max-time 10 --retry 1 "$1" 2>/dev/null
      ;;
  esac
}

# First `"tag_name": "..."` value in a GitHub release payload, `v` stripped.
extract_tag_name() {
  grep -o '"tag_name"[[:space:]]*:[[:space:]]*"[^"]*"' |
    head -n 1 |
    sed -e 's/.*:[[:space:]]*"//' -e 's/"$//' -e 's/^v//'
}

# 0 = the live site is missing the newest stable release (build), 1 = current.
release_is_missing_from_site() {
  if [ "${GOCCIA_SKIP_RELEASE_CHECK:-}" = "1" ]; then
    echo "GOCCIA_SKIP_RELEASE_CHECK=1; not checking release freshness."
    return 1
  fi

  latest_body="$(fetch_url "$latest_release_url")"
  latest_tag="$(printf '%s' "$latest_body" | extract_tag_name)"
  if [ -z "$latest_tag" ]; then
    echo "Could not read the newest stable release from ${latest_release_url}; building."
    return 0
  fi

  site_body="$(fetch_url "$site_versions_url")"
  if [ -z "$site_body" ]; then
    echo "Could not read vendored versions from ${site_versions_url}; building."
    return 0
  fi

  # Fixed-string, both quoted forms. A regex would let `.` match anything, so
  # a live `0x11y0` would satisfy a search for `0.11.0` and skip a build the
  # site actually needs.
  if printf '%s' "$site_body" |
    grep -qF -e "\"${latest_tag}\"" -e "\"v${latest_tag}\""; then
    echo "Live site already vendors release ${latest_tag}."
    return 1
  fi

  echo "Release ${latest_tag} is not vendored by the live site; building."
  return 0
}

# `git fetch` with the given arguments. Git's own terminal prompt for
# credentials is off (a configured askpass program still runs), and the fetch
# prints nothing, not even its remote's address. Automatic maintenance stays
# off: with it on, a fetch starts `git maintenance run --auto` detached, which
# replaces .git/shallow just after the fetch has returned, and a second fetch
# that read the old file fails with "shallow file has changed since we read
# it".
fetch_quietly() {
  GIT_TERMINAL_PROMPT=0 git -c gc.auto=0 -c maintenance.auto=false \
    fetch --quiet --no-tags "$@" >/dev/null 2>&1
}

is_shallow() {
  [ "$(git rev-parse --is-shallow-repository 2>/dev/null)" = "true" ]
}

# Set `remote` to where git fetches the repository from and `remote_name` to
# what the log calls it. A clone with an `origin` fetches from it. Vercel's
# clone has no remote, so there commits come from the repository's own
# address, which needs no credentials while the repository is public. The log
# names that address only when it is the default: one a variable gives may
# hold credentials.
choose_remote() {
  if git config --get remote.origin.url >/dev/null 2>&1; then
    remote="origin" remote_name="origin"
  else
    remote="$repo_url" remote_name="github.com/${repo}"
    if [ -n "${GOCCIA_REPO_URL:-}" ]; then
      remote_name="the address in GOCCIA_REPO_URL"
    fi
  fi
}

# 0 when the commit is in the clone, after fetching it when it was not: the
# commit alone, and when that fails in a shallow clone, the history the clone
# lacks. `origin` gives the history of the branches the clone tracks, without
# their tags, as every fetch here. An address tracks none, so there the
# history asked for is that of the commit to deploy, which holds this
# branch's earlier deployments and a production commit's parent.
ensure_commit() {
  git cat-file -e "$1^{commit}" 2>/dev/null && return 0
  choose_remote
  echo "Commit $1 is not in this clone; fetching it from ${remote_name}."
  fetch_quietly --depth=1 "$remote" "$1" &&
    git cat-file -e "$1^{commit}" 2>/dev/null &&
    return 0

  if is_shallow; then
    if [ "$remote" = "origin" ]; then
      fetch_quietly --unshallow origin
    else
      deploy_sha="$(git rev-parse --verify --quiet "${target}^{commit}")" &&
        fetch_quietly --unshallow "$remote" "$deploy_sha"
    fi &&
      git cat-file -e "$1^{commit}" 2>/dev/null &&
      return 0
  fi

  return 1
}

# Set `base` to where this branch left the production branch and
# `base_reason` to say so; on failure, `base_reason` says why.
find_branch_base() {
  base="" base_reason=""
  if ! ensure_commit "$target"; then
    base_reason="target commit $target is not available"
    return 1
  fi
  target_sha="$(git rev-parse --verify --quiet "${target}^{commit}")"

  choose_remote
  if [ "$remote" != "origin" ]; then
    echo "This clone has no remote named origin; fetching ${production_branch} from ${remote_name}."
  fi

  oldest=""
  if is_shallow; then
    oldest="$(git log --format=%ct "$target_sha" 2>/dev/null | sort -n | head -n 1)"
  fi
  # In a shallow clone, the production branch's commits since a day before
  # the oldest commit of this branch the clone holds; the day covers
  # committers' clock skew. git refuses a window that holds no commit ("no
  # commits selected for shallow requests"), which is a production branch
  # that has not moved since then, so a refused window is followed by a fetch
  # of both histories whole. A full clone fetches the branch as it is.
  if [ -n "$oldest" ] &&
    fetch_quietly --shallow-since="@$((oldest - 86400))" "$remote" \
      "refs/heads/${production_branch}"; then
    :
  elif [ -n "$oldest" ]; then
    fetch_quietly --unshallow "$remote" "refs/heads/${production_branch}"
  else
    fetch_quietly "$remote" "refs/heads/${production_branch}"
  fi || {
    base_reason="fetching ${production_branch} from ${remote_name} failed"
    return 1
  }
  production_tip="$(git rev-parse --verify --quiet 'FETCH_HEAD^{commit}')"

  if ! base="$(git merge-base "$production_tip" "$target_sha" 2>/dev/null)" &&
    is_shallow; then
    # Not reached within that window: fetch both histories whole.
    fetch_quietly --unshallow "$remote" "$production_tip" "$target_sha" || {
      base_reason="fetching the whole history of this branch and ${production_branch} failed"
      return 1
    }
    base="$(git merge-base "$production_tip" "$target_sha" 2>/dev/null)"
  fi
  if [ -z "$base" ]; then
    base_reason="this branch shares no history with ${production_branch}"
    return 1
  fi

  if [ "$base" = "$target_sha" ]; then
    # The production branch that was fetched already holds this commit, so
    # nothing tells the branch's own changes from the production branch's. A
    # fork's pull request from its own production branch looks like this in
    # a clone whose origin is the fork, and its last commit alone says too
    # little: build.
    base=""
    base_reason="this commit is already on ${production_branch}, so the branch's own changes cannot be told from ${production_branch}'s"
    return 1
  fi
  base_reason="where this branch left ${production_branch}, whose tip is ${production_tip}, as VERCEL_GIT_PREVIOUS_SHA is not set"
  return 0
}

if [ -n "${VERCEL_GIT_PREVIOUS_SHA:-}" ]; then
  base="$VERCEL_GIT_PREVIOUS_SHA"
  base_reason="the last successful deployment of this branch (VERCEL_GIT_PREVIOUS_SHA)"
elif [ "${VERCEL_ENV:-}" = "production" ] ||
  { [ -z "${VERCEL_ENV:-}" ] &&
    [ "${VERCEL_GIT_COMMIT_REF:-}" = "$production_branch" ]; }; then
  # Vercel sets VERCEL_ENV on every deployment. The branch name decides only
  # without it: a preview can be of a fork's branch of the same name.
  base="HEAD^"
  base_reason="the commit before this one (HEAD^), on a production deployment with no VERCEL_GIT_PREVIOUS_SHA"
elif ! find_branch_base; then
  echo "Could not work out what this branch changed against ${production_branch}: ${base_reason}; building."
  exit 1
fi

if ! ensure_commit "$base"; then
  echo "Previous commit $base is not available; building."
  exit 1
fi

if ! ensure_commit "$target"; then
  echo "Target commit $target is not available; building."
  exit 1
fi

echo "Comparing with $(git rev-parse --verify --quiet "${base}^{commit}"): ${base_reason}."

if ! git diff --quiet "$base" "$target" -- "${site_paths[@]}"; then
  echo "Website or docs changes detected; building."
  exit 1
fi

echo "No website or docs changes detected; checking release freshness."
if release_is_missing_from_site; then
  exit 1
fi

echo "Skipping build."
exit 0
