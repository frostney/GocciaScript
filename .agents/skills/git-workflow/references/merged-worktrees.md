# Merged worktrees

Remove every merged worktree that is safe to remove, whichever run created it,
and keep everything else. The rules below decide each worktree separately;
[scripts/merged_worktrees.py](../scripts/merged_worktrees.py) applies them.

## Run the helper

Run it with Python 3.11 or newer from this installed skill, using its actual
installed path, from a directory outside every worktree it should remove,
such as the main worktree:

```sh
python3 /path/to/git-workflow/scripts/merged_worktrees.py --remove [--just-merged WORKTREE] PATH...
```

- Each PATH is the top of a checkout or a bare repository's directory. A
  linked worktree judges that worktree alone; a main worktree or a bare
  repository judges every linked worktree of the repository. Pass the
  repository's main worktree to cover them all.
- A PATH whose `.git` is a symlink or gitfile to another clone's `.git`
  directory, which makes git list that clone as its main worktree, is kept
  with the reason that its repository's main checkout is elsewhere, and
  nothing else is judged. A PATH whose `.git` names a worktree entry that
  git lists for another checkout is kept too, with the reason that its `.git`
  names that checkout's entry. A separate Git directory (`git clone
  --separate-git-dir`) is listed by its own path, or by its parent folder
  when it is named `.git`, and git and the helper cannot tell a folder that
  links to it from its checkout: with any other name, every such folder is
  judged as the repository's checkout; named `.git`, every such folder is
  kept as one whose main checkout is elsewhere, and its worktrees are not
  judged.
- Without `--remove` it is a dry run that changes no worktree, branch or
  lock; it saves GitHub's answers as [GitHub's budget](#githubs-budget) says.
- `--just-merged WORKTREE` names a worktree this run merged, which is exempt
  from the no-change-in-a-day rule below and is always asked about afresh.
- `--checkout-deleted WORKTREE` names a registered worktree whose checkout is
  missing and that you have positive evidence was deleted, as
  [Remove, lock and report](#remove-lock-and-report) defines it.
- `--include-clone` also judges a main worktree PATH as a standalone clone
  and deletes it whole, under the same rules and only when no other worktree
  hangs off it, it has no submodule repositories, every commit of its local
  refs, stash included, is on a remote branch or in the merged pull request's
  head, and no checkout beside it uses it as a remote, push URL or object
  alternate.
- `--json` prints one document: `worktrees`, one object per worktree with its
  `path`, `outcome` (`removed`, `would-remove` or `kept`), `reasons`,
  `merged` (`null` when it was kept before GitHub answered: for a local
  reason, for a low budget, after an error, or as a checkout or clone it
  cannot judge),
  `pullRequest`, `landed`, `branchOutcome` and `lock`; `errors`; and
  `budgetLow`, why GitHub was not asked about some worktrees, or `null`.

It exits 0 after it ran, whatever it kept, and 2 on an error, such as a PATH
that is not a checkout's top or a question Git or GitHub could not answer; it
still judges every other worktree and keeps each one it could not judge. Fix
the cause each error names and run it again. It exits 3, with no error, when
[GitHub's budget](#githubs-budget) ran low before it checked every worktree:
each one it did not check is kept with that reason. Nothing needs fixing;
carry on, and a later run, after the time the reason names, removes them.
Report every worktree it kept with its reasons, and every branch it kept. It
keeps the worktree it runs in and any a running process uses, such as one a
host was started in; a worktree a session only changed into is removed, so
run it from the main worktree and carry on from there.

## Merged

- A detached worktree is merged when the remote default branch contains its
  HEAD. The helper asks GitHub when the local remote-tracking branch does not
  show it, so it needs no fetch.
- A worktree on a branch is merged when a pull request from that branch was
  merged and its head contains the worktree's HEAD, so the worktree has no
  commit the pull request lacks. A squash merge leaves the branch's own commits
  out of the default branch, so find the pull request by branch or head commit;
  default-branch containment alone does not make a branch merged. The helper
  looks for pull requests from the branch's own name, then, when there are
  none, from the upstream it pushes to unless that is the default branch, and
  then for a pull request whose head contains the worktree's HEAD, merged or
  closed.
- A worktree on a branch whose pull request was closed without a merge,
  whose head contains the worktree's HEAD, is merged when its change is
  already on the default branch, as after a `landed` result: merging HEAD
  into the local remote-tracking default branch changes nothing, and GitHub's
  default branch contains that tip. A fetch from before a force-push proves
  nothing, and a clone that has not fetched the commit since keeps the
  worktree until a run after its next fetch. The merge ignores merge
  attributes, whose drivers can resolve a conflict to the default branch's
  version, and merge attributes in the Git directory's `info/attributes` or a
  `merge.default` driver keep the worktree. This holds even on a branch name an earlier merged pull
  request used. Answers that rest on the local
  remote-tracking branch are not saved. In a fork this reads the fork's own
  default branch, not its parent's, so a pull request that landed in the
  parent keeps the worktree until the fork's default branch carries it.
- A worktree on the remote default branch, or on any branch with an open pull
  request, is never merged.

## GitHub's budget

The helper asks GitHub only about a worktree that no local reason below
keeps, such as changes, untracked or unrecognised ignored files, a lock or a
process using it. The no-change-in-a-day rule and a standalone clone's checks
apply once GitHub calls a worktree merged, so such a worktree costs its
requests. It shares the account's REST core budget with `delivery-wait`'s
waits and spends like one more wait, keeping its reserve and spending no
more than one wait's share of the window, as delivery-wait's
[GitHub budget](../../delivery-wait/SKILL.md#github-budget) sets them. A
rate-limit refusal stops every request after it until the time GitHub
gives, or for a minute. It judges a `--just-merged` worktree first, so the
budget left reaches it. A worktree it could not ask about is kept with the
time to run it again.

It saves GitHub's answer for each repository, branch and HEAD in
`known-good-route/merged-worktrees.json` in the user's cache directory
(`$XDG_CACHE_HOME`, by default `~/.cache`). A later run reuses an answer that
keeps a worktree for an hour, and asks again before removing a worktree on an
earlier run's answer. A `--just-merged` worktree is always asked afresh.

## Safe to remove

A merged worktree is safe to remove only when all of these hold:

- `git status --porcelain --untracked-files=all` is empty: no tracked
  changes and no untracked files. Name `--untracked-files=all`: a
  `status.showUntrackedFiles=no` setting otherwise hides untracked files.
- No tracked file is hidden from status (`git ls-files -v` tags it with a
  lowercase letter for assume-unchanged or `S` for skip-worktree), it has no
  refs of its own (`refs/worktree/*`, `refs/bisect/*`), no submodule
  repositories, no files in a submodule's path, which status does not show
  while the submodule is not initialised, and no unfinished am, rebase,
  merge, cherry-pick, revert or bisect in its Git admin directory: removal
  deletes all of them unseen.
- Every ignored file, listed one by one with
  `git status --porcelain --ignored --untracked-files=all`, is one whose loss
  loses nothing. Without `--untracked-files=all` an ignored directory shows as
  one line, so a new `.env` inside `build/` does not show.
  `git worktree remove` deletes ignored files without asking, so any other
  ignored file, such as an `.env` file, local database, credential or
  `.agent/` note, keeps the worktree. An ignored file loses nothing when it is:
  - inside a dependency directory (`node_modules`, `bower_components`,
    `.venv`, `venv`, `.tox` or `dbt_packages`), or inside a directory the
    repository declares as one in `.github/merged-worktrees.json` at the
    worktree's HEAD, as `{"dependencies": ["dir/"]}`, relative to the
    repository's top: a package manager reinstalls the whole tree;
  - inside a build output or tool cache directory (`build`, `dist`, `out`,
    `target`, `coverage`, `.nyc_output`, `.next`, `.nuxt`, `.svelte-kit`,
    `.turbo`, `.parcel-cache`, `.vite`, `.angular`, `.expo`, `.dart_tool`,
    `__pycache__`, `.pytest_cache`, `.mypy_cache`, `.ruff_cache` or
    `.hypothesis`), or a generated file (`*.tsbuildinfo`, `next-env.d.ts`,
    `*.pyc`, `*.pyo`, `.DS_Store` or `.eslintcache`), unless a part of its
    path marks a secret or local data. These kinds of file mark one in any
    part: `.env*`, `.npmrc`, `.netrc`, `.pgpass`, `.htpasswd`, `.pypirc`, an
    `id_rsa`-style key, a key, certificate or keystore (`*.pem`, `*.key`,
    `*.crt`, `*.cer`, `*.der`, `*.p8`, `*.p12`, `*.pfx`, `*.jks`,
    `*.keystore`, `*.kdbx`, `*.keytab`, `*.gpg`, `*.asc`), `*.ovpn`,
    `*.token`, Terraform state, or a `*.db`, `*.sqlite` or `*.sqlite3`
    database and its journal files. A name containing `secret` or
    `credential` does too, except on generated code in build output or a
    declared path: `*.js`, `*.mjs`, `*.cjs`, `*.d.ts`, `*.d.mts`, `*.d.cts`
    and `*.map`, which bundlers and compilers name after the module they
    hold, such as a chunk of a credential provider;
  - a path the repository declares regenerable in
    `.github/merged-worktrees.json` at the worktree's HEAD, as
    `{"regenerable": ["dir/", "file"]}`: an entry ending in `/` covers what
    is inside that directory, any other entry that one file, both relative
    to the repository's top. The same secret names keep it. A declaration
    that is not a JSON object, has neither a `regenerable` nor a
    `dependencies` list, names `.agent/`, an absolute path, `.` or `..`, or
    names a `dependencies` entry without a trailing `/` keeps the worktree;
  - `delivery-wait`'s own state in an `.agent/waits/` directory
    (`<kind>-<digest>.json`, its `.lock` and its `wait.*.tmp`), which says
    nothing once the pull request merged: at the worktree's top, where
    `delivery-wait` writes it, or below another directory, where earlier
    versions wrote it when a wait ran there. Every other path with an
    `.agent` part, at any depth, keeps the worktree;
  - outside `.agent/`, a regular file byte for byte the same as the regular
    file at the same path in the repository's main worktree, such as an
    `.env.local` copied into each new worktree: the main worktree keeps those
    bytes.

  An entry that still ends in `/` is a nested repository, which hides its
  contents and keeps the worktree wherever it is, a dependency directory or
  build output included: package managers install packages without their
  history, so one there was cloned or made by hand and can hold unpushed
  commits.
- It is not locked, and it is neither the main worktree nor the one the
  helper runs in.
- Its `.git` file names a worktree entry of the repository whose `gitdir`
  file names this worktree back. Git lists a linked worktree by that `gitdir`
  file, so a checkout copied, or moved with its drive, can name an entry git
  lists for another checkout, and removing it would take that entry.
  Git keeps one `gitdir` file per entry, so a second checkout whose `.git`
  names the same entry is invisible to git, and to the helper when it judges
  the repository from its main checkout or the checkout git lists: removing
  that checkout takes the entry the other one needs. A caller that finds
  checkouts by scanning folders keeps every checkout whose `.git` names the
  same Git directory or worktree entry as another one it found.
- No running process uses it as its working directory, runs an executable from
  it, maps a file from it, or holds a file in it open. The helper sees only the
  processes it may inspect, normally the user's own.
- No file or directory in it, and none of the `HEAD`, `index`, `ORIG_HEAD` and
  `logs/HEAD` files in its Git admin directory, changed in the last day, unless
  this run just merged it: another session may have created it for new work
  and be between commands.

## Remove, lock and report

The helper does each of these; the caller supplies only `--remove`,
`--just-merged` and `--checkout-deleted`.

- It keeps the status listings, hidden work, HEAD and branch from its check,
  and takes them again just before removing, keeping the worktree when
  anything differs or a condition above no longer holds. Then it runs
  `git -c status.showUntrackedFiles=all worktree remove <path>`, never
  `--force`: the removal refuses only the changes its own status shows, and
  deletes ignored files and a clean worktree whose HEAD moved, which is why
  the second check comes first. It cannot stop a writer between that check
  and the removal.
- After the removal it deletes the local branch only while it still points
  at the HEAD the pull request check proved merged and no worktree has it
  checked out, with `git update-ref -d` and that commit as the expected
  value, then drops the branch's settings. A branch that moved or is in use
  is kept and reported.
- A registered worktree whose checkout is missing keeps its recorded HEAD and
  its index, which may hold staged work, in the repository's
  `worktrees/<name>/`. A missing checkout is not a deleted one: a checkout on
  an unmounted, removable or network drive comes back with its files, and a
  moved one can be reconnected with `git worktree repair`. Pass it as
  `--checkout-deleted` only with positive evidence its checkout was deleted,
  such as a record of the run that deleted it, a temporary filesystem
  cleared since it was created, or the person saying so. The helper then
  removes the entry by its path when it is merged, its saved index exists and
  holds nothing staged against its recorded HEAD, its admin directory holds no
  refs of its own, submodule repositories or unfinished Git operation, and it is still missing
  just before removal. It never runs `git worktree prune`, which drops every
  missing entry, including one that went missing after a check.
- Every other missing entry it locks with its own reason under `--remove`.
  Run it before the first fetch, pull or fast-forward of a run: automatic
  maintenance any of them can start runs `git gc`, which prunes unlocked
  missing entries older than `gc.worktreePruneExpire` (three months by
  default). It lifts only a lock with its own reason, once the checkout is
  back; every other lock stays.
- A clone is deleted whole: moved aside in one rename, then removed. It is
  kept when its Git directory is outside it, and a remote that resolves to
  the clone itself vouches for none of its commits.
- Every other worktree is kept and reported with its reason. A checkout that
  must stay, such as a build tree that scripts run from, is locked with
  `git worktree lock --reason`.
