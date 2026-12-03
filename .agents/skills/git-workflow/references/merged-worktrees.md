# Merged worktrees

Remove every merged worktree that is safe to remove, whichever run created it,
and keep everything else. List the repository's worktrees with
`git worktree list --porcelain` and decide each one separately.

## Merged

- A detached worktree is merged when the remote default branch contains its
  HEAD.
- A worktree on a branch is merged when a pull request from that branch was
  merged and its head contains the worktree's HEAD, so the worktree has no
  commit the pull request lacks. A squash merge leaves the branch's own commits
  out of the default branch, so find the pull request by branch or head commit;
  default-branch containment alone does not make a branch merged.
- A worktree on the remote default branch, or on any branch with an open pull
  request, is never merged.

## Safe to remove

A merged worktree is safe to remove only when all of these hold:

- `git status --porcelain --untracked-files=all` is empty: no tracked
  changes and no untracked files. Name `--untracked-files=all`: a
  `status.showUntrackedFiles=no` setting otherwise hides untracked files.
- Every ignored file, listed one by one with
  `git status --porcelain --ignored --untracked-files=all`, is dependency or
  build output the project regenerates. Without `--untracked-files=all` an
  ignored directory shows as one line, so a new `.env` inside `build/` does
  not show. `git worktree remove` deletes ignored files without asking, so an
  ignored `.env` file, local database, credential or `.agent/` note keeps the
  worktree. An entry that still ends in `/`, such as a nested repository,
  hides its contents: look inside it, and keep the worktree unless it is
  build output too.
- It is not locked, and it is neither the main worktree nor the one this
  session is in.
- No running process uses it as its working directory, runs an executable from
  it, or holds a file in it open.
- No file in it changed in the last day, unless this run just merged it:
  another session may have created it for new work and be between commands.

## Remove, lock and report

- Keep the two status listings and the HEAD of each safe worktree from your
  check. Just before removing it, take them again; when anything differs or a
  condition above no longer holds, keep it. Then remove it with
  `git -c status.showUntrackedFiles=all worktree remove <path>`, without
  `--force`. The removal refuses tracked changes and untracked files only,
  and only those its status shows: it deletes ignored files and removes a
  clean worktree whose HEAD moved, which is why the second check comes first.
  The check cannot stop a writer between it and the removal, so keep a
  worktree another session may still be writing to.
- Delete its local branch, if it has one, only after the removal succeeded:
  check that the branch still points at the commit the pull request check
  proved merged, then at once run `git branch -D <branch>`. `git branch -D`
  refuses a branch that a worktree has checked out or is rebasing or
  bisecting, and removes its `branch.<name>` settings; `git branch -d` refuses
  a squash-merged branch. A branch that moved or is in use keeps its commits;
  report it.
- A registered worktree whose checkout is missing keeps its recorded HEAD and
  its index, which may hold staged work, in the repository's
  `worktrees/<name>/`. A missing checkout is not a deleted one: a checkout on
  an unmounted, removable or network drive comes back with its files, and a
  moved one can be reconnected with `git worktree repair`. Remove such an
  entry only when it is merged by the rules above and you have positive
  evidence its checkout was deleted, such as a record of the run that deleted
  it, a temporary filesystem cleared since it was created, or the person
  saying so, and only when its saved index holds nothing staged: the index
  file `worktrees/<name>/index` exists and
  `GIT_INDEX_FILE=<that file> git diff-index --cached --quiet <recorded HEAD>`
  exits 0. `git worktree remove` skips its cleanliness check for a missing
  checkout and deletes that index. Then remove it only by its path:
  `git worktree remove <path>`. Never run
  `git worktree prune`, which drops every missing entry, including one that
  went missing after your check. Lock every other missing entry with
  `git worktree lock --reason`, and do it before the first fetch, pull or
  fast-forward of the run: automatic maintenance any of them can start runs
  `git gc`, which prunes unlocked missing entries older than
  `gc.worktreePruneExpire` (three months by default).
- Keep every other worktree and report each with its reason: an open or
  unmerged pull request, commits no merged pull request contains, changes,
  ignored files that are not build output, a lock, a running process, recent
  changes, a moved HEAD or branch, or a missing checkout with no evidence that
  it was deleted.
- A checkout that must stay, such as a build tree that scripts run from, is
  locked with `git worktree lock --reason`.
