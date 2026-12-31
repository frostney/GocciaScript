# Runs the Engine workflow's tests one after another; the scripts beside this one source it. They hold the tests, except
# test262, not .github/workflows/engine.yml. You can also run them by hand on your own machine, with
# `bash scripts/engine/ci/engine.sh` on Linux x86-64, and a pull request that changes a test runs only the jobs that
# read the test's script (docs/contributing/workflow.md, "Adding an engine test").
#
# A test is one block. Its body runs in a bash of its own that stops at the first command that fails (-e, pipefail), so
# it shares no variable with the others. Keep the quotes around 'STEP', or this shell expands the body first:
#
#   step "What holds when it passes" <<'STEP'
#   scripts/engine/unit-fpc.sh engine -obuild/some-test scripts/engine/some-test.pas
#   timeout 60 build/some-test
#   STEP
#
# A script ends with `finished=1`. Without it the run fails, since bash 3.2, macOS's, gives an exit trap the status 0
# when an unset variable ends the script. A trap that cleans up belongs in a test's body: one in the script would
# replace the trap below, which fails the run.
#
# The log has one group per test and the seconds it took. A failure is an error that names the test, and the tests
# after it are left out, except those with --always. --timeout 30m ends a test that runs longer.

# A run by hand gets what GitHub's runner sets, or a test would fail, leave out what it runs on one system only, or
# write a missing snapshot (CI) instead of failing.
if [[ -z "${RUNNER_OS:-}" ]]; then
  case $(uname -s) in Linux) RUNNER_OS=Linux ;; Darwin) RUNNER_OS=macOS ;; *) RUNNER_OS=Windows ;; esac
fi
own_temp=
if [[ -z "${RUNNER_TEMP:-}" ]]; then
  own_temp=$(mktemp -d "${TMPDIR:-/tmp}/goccia-engine-tests.XXXXXX")
  RUNNER_TEMP=$own_temp
fi
export RUNNER_OS RUNNER_TEMP GITHUB_RUN_ID="${GITHUB_RUN_ID:-$(date +%s)}" CI="${CI:-true}"

failed=
finished=
trap 'status=$?; [[ -z "$own_temp" ]] || rm -rf "$own_temp"; if [[ $status == 0 && ( -n "$failed" || -z "$finished" ) ]]; then status=1; fi; exit "$status"' EXIT

step() {
  local always='' limit='' name body status=0 start=$SECONDS
  while [[ "$1" == --* ]]; do
    case "$1" in
      --always) always=1; shift ;;
      --timeout) limit=$2; shift 2 ;;
      *) echo "step.sh: unknown option $1" >&2; exit 2 ;;
    esac
  done
  if [[ $# != 1 ]]; then echo "step.sh: expected the options and then one name, got: $*" >&2; exit 2; fi
  name=$1
  # there `failed` would be lost, and bash 3.2 goes on after a subshell that fails, so this ends the whole script
  if [[ $BASH_SUBSHELL != 0 ]]; then
    echo "step.sh: a step cannot stand in a pipe or a subshell: $name" >&2
    # not left to the trap: with -e it does nothing when the signal comes before the rest of the pipe has started
    [[ -z "$own_temp" ]] || rm -rf "$own_temp"
    kill "$$"
    exit 2
  fi
  body=$(cat)
  if grep -q "<<'STEP'\$" <<< "$body"; then
    echo "step.sh: the STEP line that ends this test is missing: $name" >&2
    exit 2
  fi
  if [[ -n "$failed" && -z "$always" ]]; then
    echo "Left out: $name"
    return
  fi
  echo "::group::$name"
  printf '%s\n' "$body" '---'
  if [[ -z "$body" ]]; then
    echo "The step has no commands"
    status=2
  else
    ${limit:+timeout --kill-after=30s "$limit"} bash --noprofile --norc -eo pipefail -c "$body" < /dev/null || status=$?
  fi
  echo '::endgroup::'
  if [[ $status == 0 ]]; then
    echo "Passed in $((SECONDS - start)) s: $name"
    return
  fi
  failed=1
  echo "::error::Failed after $((SECONDS - start)) s (exit status $status${limit:+, limit $limit}): $name"
}
