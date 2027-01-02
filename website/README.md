# GocciaScript website

The marketing/docs site for GocciaScript — a Next.js 16 app under `website/`. Fumadocs reads `../README.md` and `../docs/**/*.md` directly, while Astryx provides the shared shell and generic controls. The warm-paper GocciaScript theme remains project-owned.

Bootstrapped with [`create-next-app`](https://nextjs.org/docs/app/api-reference/cli/create-next-app).

## Getting Started

First, run the development server:

```bash
bun install --frozen-lockfile
bun run dev
```

Open [http://localhost:3000](http://localhost:3000) with your browser to see the result.

Edit route UI under `src/app/` and `src/components/`. Edit documentation in the repository root; `source.config.ts` defines the collection and generated routes update automatically.

The collection's directory is `../docs`, and the repository's `README.md`, the page `/docs/overview`, is named from there as `../README.md`; `src/lib/docs-source.ts` gives every page its path from the repository root again. The directory decides what the dev server watches: to notice a page that is added or removed, Fumadocs watches every file below a collection's directory, whatever its `files` patterns say. With the repository root as that directory it watched every file in the repository, `node_modules` included, and on macOS the dev server answered no docs page (#3055). An edit to `README.md` or to a page under `docs/` shows without a restart, and so does a page added under `docs/`. The repository's `README.md` is outside the watched directory, so restart the dev server after adding or removing it. `scripts/check-docs-watch.ts`, which `bun run test` runs, fails when that watcher is asked for anything but `source.config.ts`, `README.md` and `docs/`; its header says what it cannot see.

Fonts (Instrument Serif, IBM Plex Sans, and JetBrains Mono) are self-hosted: the font files live in `src/fonts` and are loaded through `next/font/local` in `src/lib/fonts.ts`, so builds make no requests to Google Fonts. The OG image generator (`src/app/opengraph-image.tsx`) reads the matching display and body fonts from `src/fonts/og`. See `src/fonts/README.md`.

Each card of the home page's "What you can build with it" (`USE_GROUPS` in `src/lib/home.ts`) has a clip and its picture, `public/home/<id>.mp4` and `.webp`, 16:10, silent and made to loop. `src/components/use-card.tsx` plays it. The drawn clips come from `clips/clips.html`: after a change there, run `bun scripts/build-home-clips.ts`, with the names of the changed clips or for all of them, which needs Chrome and ffmpeg. The clip `doom` is drawn over pictures of the running game, which are not in the repository: without the folder that `DOOM_FRAMES` names, it is left as it is. `scripts/record-battle.ts` records the battle of the clip `lockstep` anew from `examples/uses/lockstep`.

The logo's sources are SVG: `logo.svg` and `logo-dark.svg` in the repository root, which the README shows, and `src/app/icon.svg`, the tab icon drawn for small sizes. The header, `/docs/overview`, share image and `src/app/apple-icon.tsx` draw it with `src/components/logo-mark.tsx`. After changing a source, run `bun scripts/build-logo.ts` from the repository root to redraw `public/logo.png` and `src/app/favicon.ico`.

The colours, fonts and radii are an Astryx theme, `src/themes/goccia/gocciaTheme.ts`: each colour is a light and a dark value, amber marks the main action, links in text and the focus ring, green is what passed, and navigation and choices are in the text colour. Text needs 4.5:1 against its ground: amber has it on `paper`, `amber-2` on the darker grounds, and `theme.test.ts` checks both. Grey text on a code panel is `code-dim`. The logo's drop has a colour of its own. After a change, run `bunx astryx theme build src/themes/goccia/gocciaTheme.ts`, which writes the `goccia.*` files beside it (`src/__tests__/theme.test.ts` fails when they are stale). `globals.css` uses the same colours by name. Code is on a dark panel in both themes: a panel sets `color-scheme: dark`, which picks the dark value of every colour inside it.

`data-theme="light"` or `"dark"` on `<html>` says which theme is on show. A script in `<head>` sets it before the first paint, and `src/components/site-theme.tsx` from then on. The site has no Astryx `<Theme>` around it: that brings 35 KB of code for themes written in the browser, and this one is a stylesheet. Only readers who chose their own text size on a phone load one, which gives the page that size. `src/lib/theme.ts` owns the choice: the visitor's own is kept in `localStorage` (`goccia.theme.v1`), and without one the site follows the system. The first line of `globals.css` names every cascade layer, with `reset` first: a layer missing from that list loads last and overrides the components (`theme.test.ts` checks it).

`AGENTS.md` carries Astryx's own guide for coding agents. After an upgrade, run `bunx astryx upgrade --from <old version> --apply` for its codemods and `bunx astryx init --features agents --agent codex` to renew the guide. `patches/` holds our change to its `CodeBlock`, which draws a blank line with a character that readers copied with the code. Bun applies it to the version in its name only: if `code-block.test.tsx` fails after an upgrade, make it again with `bun patch @astryxdesign/core`, unless the new version no longer needs it. Either way, delete the old patch and its entry in `package.json`. `scripts/check-astryx.ts`, which `bun run test` runs, fails when a file gains code Astryx has a component, a prop or a token for (the findings of `bunx astryx doctor --built src`). What the site already had is recorded in `astryx-baseline.json`. When the check says there are fewer findings than recorded, run `bun scripts/check-astryx.ts --update`; when a finding only moved, with a renamed file for example, move its entry by hand. CI fails a pull request whose baseline holds more findings of any kind than the source has on its base branch, so it can only shrink.

A build **fails** when a page loads over 5% more JavaScript or CSS at first than `page-weight.json` records for it, in KB as Brotli sends it (`scripts/check-page-weight.ts`, part of `build`). Vercel builds every pull request that changes the site, and `main`, so the deployment fails with it. `bunx next experimental-analyze` shows what a page is made of. Four things keep the pages light, and each is easy to undo by accident:

- Astryx's `AppShell`, `SideNav` and `SegmentedControl` bring code for gestures and animated panels, 15 to 46 KB each. Use a `TopNav` for the header, a `TabList` for tabs and a `RadioList` for a choice between settings. The rows of Home's "Make it yours" are a `SelectableCardGroup`, because each choice is a row with its flag and a sentence. `Selector`, for a choice with more options than fit side by side, is 40 KB: Performance chooses its CPU with one, and Compatibility its area.
- What only some visitors need is loaded with `import()`: the phone menu, the docs search, PostHog, and the tools for an agent in the browser. So is Zod, which only those tools need in the browser.
- `Section`, `VStack`, `Grid`, `Card` and `Badge` cost no JavaScript when a server component renders them.
- Astryx has one stylesheet for all of its components. `scripts/lib/used-astryx-styles.mjs`, a PostCSS step of production builds, leaves out the rules for classes that no Astryx module the site can load names. It needs each component imported from its own path (`@astryxdesign/core/Card`), and stops the build otherwise. `scripts/check-component-styles.ts`, part of `build` too, fails when a class in the built code has lost its rule.

An external image in the Markdown, such as the README's badges, is sized at build time so that the page can give its `<img>` a `width` and `height`: the build requests it from its host. An image in the repository is bundled by the build and needs no request. External images are sized by `remarkExternalImages` in `src/lib/docs-image-options.ts`, not by Fumadocs' image plugin (`external: false`), whose bundled reader never returns on some crafted answers (#2905). Unlike the requests of `scripts/fetch-binaries.ts` below, an image is requested once and not asked again. The step gives each such request 10 seconds, its body included, reads at most 512 KiB of the answer (4 KiB of an error page), and reads the size of an SVG, PNG, JPEG, GIF or WebP image with `src/lib/image-size.ts`, in time that grows in step with the bytes read. An image of another type (such as AVIF, BMP, ICO or TIFF), one whose size is not in its first 512 KiB (such as a JPEG with large metadata before its frame header), or one whose host refuses, fails, answers with an error, does not answer in time or sends bytes whose size cannot be read, is rendered without a size, and the build log names it in a one-line warning (`[Remark Image] Failed obtain image size for <url>`), so an image host cannot fail or stall the build (#2807). `src/__tests__/docs-images.test.ts` runs the build's image plugins against such answers and against crafted answers that held the build before.

## The examples

`/examples` shows the folders directly in [`examples/`](../examples/README.md) that have an `example.json`. `scripts/test-examples.ts` at the root runs each one and compares what it prints with that file. `scripts/build-examples.ts` here, part of `postinstall`, `dev`, `build`, `test` and `typecheck`, writes three things that are never committed: `src/generated/example-folders.json`, every example with the text of its files; `public/examples/<folder>.tgz`, such as `public/examples/web-server.tgz`, the folder to download; and `public/examples/<folder>.page.json`, the files an example needs in the browser and the page does not show. A page and its Markdown both read them through `examplesOf()` in `src/lib/example-folders.ts`; given the name of a folder of `examples/`, it returns the examples in that one instead. A new example needs a place in the order of `src/lib/examples-page.ts`; the build fails until it has one. While the dev server runs, run `bun scripts/build-examples.ts` after a change to an example.

A visitor can change an example's files and run its commands in the page. `src/lib/example-run.ts` runs them one after another, on the engine the Sandbox page uses, and runs a server again on every event so far; `src/lib/example-connections.ts` makes those events of requests and WebSockets. What a program shows is in a frame with `sandbox` and without `allow-same-origin` (`src/lib/example-documents.ts`), so a visitor's own code reaches nothing of this site. A run is stopped after 30 seconds, and what it downloads does not count. The `page` key of an `example.json` says what differs in the browser; [`examples/README.md`](../examples/README.md#in-the-page) describes it, and the version from which an example runs there. The npm packages of an example are dependencies here, `@examples/<package>`, in the version its `package.json` has: the build fails when they differ.

## The docs menu

`src/lib/docs-groups.ts` says where each page belongs: the groups of the menu beside a page, of `/docs` and of `llms.txt`, by what the reader wants to do and in the order they need it. The pages before and after a page follow it too. A new page under `docs/` needs an entry there, with a line that says what the reader finds; `src/__tests__/docs-groups.test.ts` fails and names the page while it has none, and so does the page itself: run `bun run test`, which reads the list of pages again first. An ADR needs no entry: the page that lists them all is its place. An entry with a `section` is a link to a part of a page that has its own entry elsewhere.

`/docs` was the README until December 2026. A link to one of its headings, such as `/docs#getting-started`, goes on to `/docs/overview` in the browser (`src/components/docs-moved-anchors.tsx`).

Where the text of a link is the name of a file of the docs, such as `testing.md`, the site shows the title of the page it leads to (`src/lib/remark-doc-links.ts`). `README.md` keeps its name.

## The docs search

"Search the docs", ⌘K, Ctrl+K and `/` open the search on every docs page and on `/docs`. A page only has the button: the dialog, about 35 KB, is loaded when the search is opened, and an answer is about 3 KB.

- **The index.** `scripts/build-docs-search.ts` cuts every page at its headings (`src/lib/docs-sections.ts`) and writes the sections and their index to `src/generated/docs-search.json`. `dev` and `build` run it first, so while the dev server runs, restart it to find what you just wrote.
- **The answers.** `/api/docs-search?q=` reads that file once and answers from memory (`src/lib/docs-search.ts`, [MiniSearch](https://github.com/lucaong/minisearch)). The CDN keeps each answer until the next deployment. The index, 6 MB, never goes to the browser.
- **The order.** A word in a heading, or in the name or line `docs-groups.ts` gives a page, counts more than one in the text. A match on a page for users counts more than one on a page for contributors, and one in a decision record least. `src/__tests__/docs-search.test.ts` lists queries and the place that has to be among the first three for each: add one there when you change the order. A section that lacks some of the asked words counts less, and is not left out.
- **The reader's words.** Someone looks for "expose a function" where the page says "inject". Put such words in a comment right under the heading, `<!-- search: expose, register -->`: they are indexed for that section, and the page does not show them. Give a section only what a reader calls the thing it explains, and a phrase to a second section only where that explains it too. `src/__tests__/docs-search-queries.ts` has what people who embed the engine may type; no word or weight may be fitted to its held-out queries.

[ADR 0320](../docs/adr/0320-the-docs-search-answers-from-an-index-on-the-server.md) records why the index stays on the server, and what it was compared with.

## Playground engines

The playground runs real engine binaries, vendored at build time by
`scripts/fetch-binaries.ts` (`prebuild`): the rolling `nightly` plus the top
three stable precedence picks. Each run produces two descriptions of the same
set.

| Artifact | Reached by | Why |
| --- | --- | --- |
| `vendor/manifest.json` + the binaries | `/api/execute`, `/api/test` | `next.config.mjs` traces `vendor/**` into those two route bundles, which spawn the binaries. |
| `src/generated/vendor-manifest.json` | every bundle | A **static import** (`src/lib/vendor-manifest-server.ts`). The playground page renders in its own bundle, which does not trace `vendor/**`, so a `process.cwd()` read there finds nothing. |
| `public/engines/<tag>/<sha256 prefix>/*.{wasm,dat}` (+ `.br`) | the visitor's browser | The version's WebAssembly modules and ICU data as static files, each alongside a precompressed brotli quality-11 `.br` sibling; both manifests name their URLs as the entry's `wasm`. |

Both are generated, never committed. `postinstall` creates the second one
empty (`scripts/ensure-generated-manifest.ts`) so a fresh checkout typechecks
and builds; `prebuild` fills it in. `/api/versions` reports what a deployment
actually vendored.

A version gets `wasm` when its release has a
`gocciascript-<tag>-wasm32-wasip1.tar.gz`; releases from before the
WebAssembly build have none, which is normal, and a failed wasm download is a
warning. Each URL carries a prefix of the archive's SHA-256, so
`next.config.mjs` serves `/engines/**` as `immutable` with `Vary: Accept-Encoding`.
At staging time, `scripts/lib/wasm-modules.ts` also writes a brotli quality-11
`.br` sibling beside each `.wasm` module and ICU `.dat` file; `next.config.mjs`
rewrites requests whose `Accept-Encoding` allows `br` to the `.br` sibling with
`Content-Encoding: br` (and `application/wasm` for `.wasm`,
`application/octet-stream` for `.dat`), while clients without `br` receive the
uncompressed file with normal host gzip or identity delivery. The entry records
each file's own size (`bytes`) and its precompressed `brotliBytes` (and
`gzipBytes` fallback), which the pages that run a module show before the first
download. Staging refuses a module that
imports a function the browser's WASI host lacks (`WASI_IMPORTS`), leaving
that version without `wasm`.

A build also **fails** after `next build` when an API route's function is not
fit to deploy (`scripts/check-function-traces.ts`, part of `build`): its trace
(`.next/server/app/api/**/*.nft.json`) lists a file outside `.next/`,
`node_modules/` and `vendor/` that is not the index of the docs search, a
traced file is missing, its files add up to more than 200 MB (Vercel refuses a
function over 250 MB), or no API route was traced at all. Any other file is the mark of Turbopack
tracing the whole project into the function (#2661): find the file-system or
`child_process` call whose path it cannot bound rather than widening the
check. A route handler that needs a project file names it in
`outputFileTracingIncludes`, and the check's list follows.

A build **fails** when the vendored set has no stable release, or none that
advertises `--deny-read` (or, before 0.14.0, `--no-host-filesystem`) on both
binaries — a playground offering only `nightly` is a broken playground, not a
degraded one. Individual tag failures stay warnings. Override with `ALLOW_NIGHTLY_ONLY_PLAYGROUND=1` only
when shipping without a stable engine is intended.

Every request `scripts/fetch-binaries.ts` makes (the release lookups, the live
site's version list on fallback, and every archive download) retries server
errors (`500`, `502`, `503`, `504`), `429`, timeouts, and network errors up to
4 attempts with growing pauses (`1s`, `2s`, `4s`, or a longer `Retry-After`),
and starts no attempt or pause once 60 seconds have passed since the request
began (#2972). An attempt waits at most 30 seconds for an answer and then for
each next part of its body, so a slow download that keeps arriving is not cut.
Client errors are not retried by this rule. A token GitHub refuses (`401`,
`403`, or `429`) is not sent again: the request is made again at once without
it. A request without a token that GitHub refuses, also after retrying a `429`,
falls back to the live site's list (for the nightly's lookup, to its download
address), and missing assets keep their existing behavior. The exception is a
`404` for the nightly: the nightly workflow deletes its release and creates it
again, so the nightly's release lookup and archives are asked again every 5
seconds for up to 60 seconds (#3134). Each request of that wait follows the
rule above, so a nightly request that keeps failing gives up after at most
about two and a half minutes, or twice that when GitHub refuses the token
partway through. A nightly archive whose digest no longer matches the record
read earlier sends the nightly through again when a fresh record's digests
differ, at most twice. A released version's `404` is asked once. So is the
nightly's WebAssembly archive when its record carries no digest (a build that
fell back to the release download addresses): nothing would tie an archive
that came back to the native binaries fetched before it, so its modules are
skipped. The native binaries of a second pass replace the first pass's only
once both are copied.

The flags come from running each version's two binaries with `--help` and with
no arguments, on every build, cached or not. A binary that does neither cleanly
and advertises no flag did not start, as one that needs a newer glibc than the
build image's does not, and the build warns with the binary and the loader's
message; the playground leaves its version out. CI fails a release or nightly
whose `linux-x64` binaries need more than the build image's glibc
([ADR 0248](../docs/adr/0248-linux-release-binaries-start-on-the-website-build-image-glibc.md)).

### Running in the browser

The [Sandbox page](https://www.gocciascript.dev/sandbox) and the
[Examples page](https://www.gocciascript.dev/examples) run their scripts in the
browser only, with the module of the release the playground starts with
(`src/lib/sandbox-engine.ts`). Without a module, they show the recorded output
and no **Run** button. Their runs use the same worker, WASI host, ICU data and
fetch device as the playground's, which the rest of this section describes. They have
no server to fall back to.

The [WebAssembly page](https://www.gocciascript.dev/webassembly) runs its
scripts with the npm package's own code (`src/lib/package-engine.ts`,
`packages/gocciascript/src/browser-runner.ts`), on the newest vendored version
that the package can start (`packageModules` in `src/lib/vendor-manifest.ts`).
It takes the sizes it shows from the manifest and the package's version from
npm, and leaves out what it cannot read.

For a version with `wasm`, the playground runs scripts in the browser by
default and shows **Run in browser**, ticked
([ADR 0236](../docs/adr/0236-playground-runs-webassembly-modules-in-the-browser.md),
[ADR 0247](../docs/adr/0247-playground-runs-in-the-browser-by-default.md)).
`src/lib/playground-engine.ts` decides where each run goes:

- A version without `wasm`, or a browser without WebAssembly native exceptions
  (`exnref` / `try_table`: Chrome/Edge 137+, Firefox 131+, Safari 18.4+) or
  `Worker`, runs on the server, with no checkbox and a note stating the
  minimum browser versions when a version offers modules.
- Ticking or unticking the checkbox stores the visitor's choice in
  `localStorage` (`goccia.playground.engine.v1`), and a stored choice wins
  over the default for every version.
- A default run whose module does not start (the worker cannot be created,
  the module does not compile, its download breaks or brings nothing for 20
  seconds, the worker says nothing for 30 seconds, or a redeploy removed the
  module; [ADR 0322](../docs/adr/0322-a-browser-stops-an-engine-download-that-has-gone-silent.md)) goes to the server instead, with a line above the
  output saying so, and that version runs on the server for the rest of the
  page's life. A run the visitor sent to the browser explicitly shows the
  error and how to untick the checkbox instead, and a run that failed after
  its module started is never repeated.
- The WebMCP tools (`src/lib/webmcp.ts`) always use the API, as ADR 0247
  explains.

A browser run never reaches the API:

- `src/workers/wasm-runner.worker.ts` fetches and compiles the module, caching
  it for the worker's life, and runs it in a fresh instance each time
  (`src/lib/wasm-runner.ts`). It passes stdout and stderr on to the page as
  the module writes them.
- `packages/gocciascript/src/wasi-shim.ts` is the WASI preview 1 host, which
  the site shares with the npm package: only the imports the
  modules use (`WASI_IMPORTS`), stdin and stdout/stderr buffers with the
  server's caps (`MAX_OUTPUT_BYTES`), and one in-memory directory. Without
  cross-origin isolation, which the site does not set up, a sleep in
  `poll_oneoff` spins the worker's thread.
- A version whose archive carries ICU's data file (`icu/icudt<major>l.dat`)
  has it staged beside its modules, and each run is offered it at
  `/.goccia/icu` ([WebAssembly — ICU](../docs/webassembly.md#icu)). The
  module opens it on its first use of ICU (Intl, or a Temporal calendar
  other than ISO 8601), and only then does `packages/gocciascript/src/icu-data.ts` read it,
  with a synchronous `XMLHttpRequest` in the worker, and keeps it for the
  worker's life. The run's time stands still while it does: the module's clock and
  the page's kill timer pause. A run that never uses ICU never downloads it;
  one whose read fails, or takes more than 120 s, runs without locale data,
  and the next run reads the file again.
- A run that allows the network (the server's `--allow-net=`
  `ALLOWED_HOSTS`) is also offered the fetch device, `/.goccia/fetch`
  ([WebAssembly — Fetch through the host](../docs/webassembly.md#fetch-through-the-host),
  [ADR 0237](../docs/adr/0237-webassembly-fetch-goes-through-a-host-device-file.md)).
  `packages/gocciascript/src/fetch-device.ts`, shared with the npm package,
  performs each request the module writes there
  with a synchronous `XMLHttpRequest` in the worker, within the request's
  timeout and the response ceiling, for the allowed hosts only, using the
  contract's codec it shares with the Node test host
  (`scripts/lib/fetch-device-codec.mjs`). The engine checks `--allow-net`
  before the device sees a request and the final URL after it.
- `src/lib/runner-protocol.ts` builds the arguments and the response body for
  both the API routes and the worker, so a browser run reads like a server
  run. The banner names the `.wasm` module and says it ran in the browser.
- `src/lib/browser-engine.ts`, on the page, holds the limits: how long the
  worker may be silent while it loads the module (`SILENCE_LIMIT_MS`), and the
  server's kill timer (`WALL_CLOCK_LIMIT_MS`) once it runs. A download may
  take as long as it needs while it brings something; one that brings nothing
  for 20 s ends the run with an error, here and on the WebAssembly page
  (`packages/gocciascript/src/load-module.ts`), and the next run starts it
  again. Past the kill timer the page terminates the worker and answers as the
  server does for a killed process, with the output passed on so far; the next
  run gets a new worker. A module the server no longer has (HTTP 404 past the
  browser's cache, after a redeploy) is looked up again in `/api/versions` and
  tried once more; failing that, a default run goes to the server, and one the
  visitor sent to the browser asks for a reload.
- Each browser run sends one `browser_execute_completed` or
  `browser_test_completed` event with its outcome (`ok`, `trap`, `killed`,
  `loadFailed` before the module started, or `failed` after), the time it
  took, `choice` (`default`, or `explicit` when the visitor ticked the
  checkbox), `fallback: "server"` when a `loadFailed` run went to the server,
  and the same run settings as the API's `api_execute_*` and `api_test_*`
  events (`src/lib/run-telemetry.ts`). A run stopped because the page went
  away sends none.

What still differs from a server run: a version without ICU's data has no
Intl locale data, and one with it has the 22 locales the file holds; a run
that overflows the host's stack reports the trap as its error
([WebAssembly](../docs/webassembly.md)); and `fetch` is the browser's, with
the limits
[WebAssembly — In a browser](../docs/webassembly.md#in-a-browser) lists.

`src/__tests__/wasi-shim.test.ts` calls the host's imports directly against a
`WebAssembly.Memory`, the fetch device included, `src/__tests__/fetch-device.test.ts`
runs the device against a stand-in `XMLHttpRequest`, and
`src/__tests__/guest-run.test.ts` runs hand-built modules, in every `bun test`.
`src/__tests__/wasm-runner.test.ts`, `src/__tests__/examples.test.ts`,
`src/__tests__/sandbox-samples.test.ts`,
`src/__tests__/webassembly-samples.test.ts` and
`src/__tests__/example-run.test.ts` run the
real modules end to end when `GOCCIA_WASM_MODULES` names a directory holding
`GocciaRunner.wasm` and `GocciaTestRunner.wasm`, which the `wasm` job of
`pr.yml` does with the modules it builds; elsewhere those real-module tests are
skipped. They also run
scripts' `fetch` through the device, with the stand-in answering, and
Intl with ICU's data when `GOCCIA_WASM_ICU_DATA` names the file. The samples
of the WebAssembly page need both variables, and are all skipped without
either.

### Which commits are built

Vercel runs `scripts/vercel-ignore.sh` before every build, production and
pull request previews alike. It builds when a file the site is built from
differs between a base commit and the deployed one, or when a release is
missing from the site (below). `site_paths` in the script lists those files,
each with why it is there: `website/`, and the files outside it that the build
reads. `scripts/check-site-paths.ts`, which `bun run test` runs, fails when
the site is built from a file outside `website/` that the list does not cover,
or from a reference it cannot follow; its header says what it follows and what
it cannot see. The base:

- `VERCEL_GIT_PREVIOUS_SHA`, the last successful deployment of the branch,
  whenever Vercel sets it.
- Without it, on a production deployment (`VERCEL_ENV=production`, or a
  deployment of the production branch when `VERCEL_ENV` is not set), the
  commit's parent. The production branch is `main`, or the one
  `GOCCIA_PRODUCTION_BRANCH` names; it takes squash merges, so each change
  arrives as one commit, whose parent is the state before it.
- Otherwise, the commit where the branch left `main`. On Vercel this is a
  branch's first deployment (its documentation says the variable is "empty
  on a branch's first deployment"), so a pull request's first preview is
  built when the branch changed a site file, whichever of its commits did,
  and not only when its last commit did. The two commits' files are
  compared, so a change the branch made and took back does not count.

Vercel's clone is ten commits deep, holds one branch and has no remote, so to
find where a branch left `main` the step fetches `main` from the repository's
address on GitHub (`GOCCIA_REPO` names the repository, `GOCCIA_REPO_URL`
another address), and from `origin` in a clone that has one: its commits
since a day before the oldest commit in the clone, and both histories whole
when those do not reach the branch point. A base commit that is not in the
clone, such as a last successful deployment more than ten commits back, is
fetched from the same place. The comments on `fetch_quietly`, `ensure_commit`
and `find_branch_base` in the script say how these fetches are made and why.

When the step can compare, its log names the base commit and why it was
chosen, in a line starting `Comparing with`, before the line with its
decision. When it cannot, it builds, and the log says why: `main` or the
branch's whole history cannot be fetched, the branch shares no history with
`main`, a commit is neither in the clone nor fetchable, or the commit is
already on the `main` that was fetched. In the last case nothing tells the
branch's changes from `main`'s: a branch pushed with no commit of its own
looks like this, and so does a fork's `main` in a clone whose `origin` is the
fork.

### Releases reach the site

A release commit touches only `CHANGELOG.md`, so `scripts/vercel-ignore.sh`
sees no website change and Vercel skips the build — the site keeps serving the
previously vendored engines. Two pieces close that loop:

1. The `release` job in `.github/workflows/ci.yml` POSTs a Vercel deploy hook
   once the release archives exist.
2. `scripts/vercel-ignore.sh` also builds when GitHub's newest stable release
   is missing from the live site's `/api/versions`, which is what lets that
   deployment through — and self-corrects if the site falls behind any other
   way.

Two settings live outside this repo:

- **Vercel → project → Environment Variables → `GITHUB_TOKEN` or
  `GITHUB_ARTIFACT_TOKEN`** (optional but recommended): the token for GitHub
  API calls while vendoring and in the ignore step. `GITHUB_TOKEN` is read
  first, and `GITHUB_ARTIFACT_TOKEN` when it is unset or empty. The token goes
  to `api.github.com` only. A request GitHub refuses with it (401, 403 or 429,
  as for an expired token) is sent again without it. Both steps log the
  variable's name and the status GitHub answered the token with, so a build
  shows whether the stored token still works. The deployed pages' own
  lookups (`src/lib/github.ts`: the release, kept for 30 minutes, and the runs
  that `/results` shows) read `GITHUB_TOKEN` only. Home, like the other pages with
  results, is rendered per request from data that is cached for 15 minutes. Without a usable token the build's calls
  share a limit of 60/hour per IP with every other caller on the build host:
  - the ignore step fails toward building, which costs build minutes;
  - the vendoring step (`scripts/fetch-binaries.ts`) does not fail when GitHub
    refuses its release list. It vendors the plain version tags the live
    site's `/api/versions` lists, picked by the same precedence rule, and
    `nightly`, from their release download addresses, which that limit does
    not count, and logs one warning that it did. Those archives are not
    checked against GitHub's digests, and such a build cannot pick up a
    release newer than the live site serves; the ignore step builds again
    once GitHub's newest stable release is missing from the site. Only when
    the site's list cannot be read either does the build fail, naming both
    refusals.
- **GitHub → repository → Secrets → `VERCEL_DEPLOY_HOOK_URL`**: a Vercel deploy
  hook for the production branch (Vercel → project → Settings → Git → Deploy
  Hooks). Treat the URL as a credential. Without the secret the workflow step
  logs that it skipped, and the release reaches the site on its next
  deployment instead.

## Report publication

CI publisher commands under `scripts/publish-*.ts` normalize report files and
compute report-specific summaries before uploading them. `scripts/lib/report-publishing.ts` supplies the
shared GitHub run metadata, timestamp parsing, and profile file arguments.
`src/lib/report-blob.ts` owns byte reads, compression, upload options, and
profile attachments; each `*-blob-store.ts` adapter owns its schema, environment
settings, and storage paths. Requests continue reading published Blob data;
publisher metadata and file processing remain in CI scripts.

Web Tooling overwrites one pointer per UTC day. AWFY and JetStream retain a
pointer per run within each day. Test262 keeps its distinct report path and
profile namespace, with profile access controlled by `TEST262_BLOB_ACCESS`;
benchmark profiles use `BENCHMARK_PROFILE_BLOB_ACCESS`. See the
[benchmark guide](../docs/benchmarks.md) and [test262 guide](../docs/test262.md)
for the report and publication contracts.

## Dashboard history snapshots

AWFY, JetStream, and test262 history reads use optional monthly Blob snapshots
and at most eight simultaneous reads per report family. Raw daily pointers
remain authoritative; missing or invalid snapshots fall back to those pointers.
CI publishers populate snapshots after uploading reports and daily pointers.
Request handling only reads Blob storage.

To populate snapshots for existing history, run this from `website/` with
`BLOB_READ_WRITE_TOKEN` configured:

```bash
bun run rebuild-history
```

The token is stored only as a GitHub Actions secret, so the
[rebuild-history workflow](../.github/workflows/rebuild-history.yml) runs the
same command in CI. Start it from the Actions tab on `main`; it runs only for
the repository owner.

The command uses the same `AWFY_BLOB_PREFIX` / `AWFY_BLOB_ACCESS`,
`JETSTREAM_BLOB_PREFIX` / `JETSTREAM_BLOB_ACCESS`, and
`TEST262_BLOB_PREFIX` / `TEST262_BLOB_ACCESS` settings as publication. It writes
only missing or invalid snapshot generations, never raw reports or pointers.
An unchanged rebuild reuses existing snapshots. Stale pointer reads, missing
strong ETags, and oversized generations are skipped; retry after the underlying
pointers become readable. Transport or upload failures exit nonzero.

Snapshot generations are retained, with no automatic deletion or retention cap.
Each stores at most 128 pointer records and 1 MiB of uncompressed JSON. Storage
grows with publication frequency and with late arrivals that change sorted
monthly partitions. Monitor the `history/v1/` prefixes alongside raw report
storage. [ADR 0115](../docs/adr/0115-immutable-blob-history-snapshots.md) records
the concurrency contract, fallback behavior, and storage tradeoff.

## Learn More

To learn more about Next.js, take a look at the following resources:

- [Next.js Documentation](https://nextjs.org/docs) - learn about Next.js features and API.
- [Learn Next.js](https://nextjs.org/learn) - an interactive Next.js tutorial.

You can check out [the Next.js GitHub repository](https://github.com/vercel/next.js) - your feedback and contributions are welcome!

## Deploy on Vercel

The easiest way to deploy your Next.js app is to use the [Vercel Platform](https://vercel.com/new?utm_medium=default-template&filter=next.js&utm_source=create-next-app&utm_campaign=create-next-app-readme) from the creators of Next.js.

Check out our [Next.js deployment documentation](https://nextjs.org/docs/app/building-your-application/deploying) for more details.
