# Definition of Done

Use this gate before handoff, review, or PR creation. A change is not done until every applicable item is satisfied or explicitly marked out of scope by the user.

## Implementation

- The delivered behavior matches the issue, confirmed mini-spec, or requested documentation change without hidden scope changes.
- The change satisfies [CONTRIBUTING.md](CONTRIBUTING.md), including [Implementation principles](CONTRIBUTING.md#implementation-principles) and [Critical rules](CONTRIBUTING.md#critical-rules).
- The change follows applicable project skills under `.agents/skills/`, not only implementation workflow skills.
- Architecture and terminology match [Architecture](docs/architecture.md), [Core patterns](docs/core-patterns.md), [Code Style](docs/contributing/code-style.md), and [CONTEXT.md](CONTEXT.md).

## Tests and Verification

- Test coverage follows [Testing](docs/testing.md) and the public-surface testing strategy identified during readiness.
- **JavaScript suite gate** — Always run `lwpt build testrunner` and `./build/GocciaTestRunner -P tests`, after `bash fixtures/ffi/build.sh` in a new checkout. [Testing requirements](CONTRIBUTING.md#3-testing-requirements) explains `-P` and the `--trust` alternative.
- **Format gate** — Run `lwpt format --check` before push or PR.
- **Platform gate** — A platform-sensitive change has a green `ci.yml` run dispatched for its current head (see [Workflow — Full CI](docs/contributing/workflow.md#full-ci)); `pr.yml` tests on Linux x64 (its `wasm` job runs the WebAssembly build there, and `win32-link` compiles the production programs for `i386-win32` without running them; `win32-tests` runs the Pascal tests of that target), and the Engine workflow runs the JavaScript suite on the other platforms.

## Documentation and Decisions

- Documentation updates follow [CONTRIBUTING.md#documentation](CONTRIBUTING.md#documentation).
- Durable architecture or design decisions are recorded as ADRs under `docs/adr/`.
- Existing ADRs remain immutable except for link maintenance.

## Live Verifier

Every applicable change is exercised as a user would—through the compiled CLI programs, the engine, or the live website and playground—before handoff and, for a `merged` delivery, again on the delivered result after the merge.

### Before Handoff

- **CLI and application changes** — Build the affected target(s) and run the matching `scripts/test-cli-apps.ts` sections (`bun run scripts/test-cli-apps.ts --section=<text>`) or named CLI check (`bun run scripts/run-cli-checks.ts <name>`) exercising the shipped binaries on real inputs; for an unfiltered full CLI run, build all required targets and prerequisites per [CLI Behavior Tests](docs/testing.md#cli-behavior-tests-ci-integration), alongside `lwpt build testrunner && ./build/GocciaTestRunner -P tests`.
- **Website, playground, and published docs changes** (files matched by `website/scripts/vercel-ignore.sh`) — Open the changed page(s) on the Vercel preview deployment in a real browser; for playground or browser-runtime changes, execute a real script on `/playground` and verify output and console cleanliness.

### After Merge (`merged` Delivery)

Verify the merged revision against every applicable destination in [Workflow — After a merge](docs/contributing/workflow.md#after-a-merge):

- **CI on `main`** — Confirm `docs.yml`, and `ci.yml` and `engine.yml` when the merge started them, succeed on the merge commit (or a later `main` commit containing it if superseded). A merge that changes only the website or documentation [starts neither of the two](docs/build-system.md#which-merges-start-ci-and-engine).
- **Website and playground** — For changes matched by `website/scripts/vercel-ignore.sh`, wait for Vercel production deployment to finish, then open the changed page(s) on `https://www.gocciascript.dev` in a real browser (and run a real script on `https://www.gocciascript.dev/playground` for playground changes).
- **Nightly prerelease** — For changes shipped in the nightly archives (`source/`, `tests/`, `fixtures/`, `benchmarks/`, `examples/`, `LICENSE`, `packaging/THIRD-PARTY-LICENSES.txt`), confirm the `nightly` release includes the merge commit and passes its archive check.
- **Governance- or CI-only changes outside `site_paths` and nightly archives** — Confirm the merged files and passing `main` CI runs.
