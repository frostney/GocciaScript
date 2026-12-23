# Architecture Decision Records

Durable architecture and implementation decisions for GocciaScript. Each ADR has a short title and enough context to explain what changed and why: a date, its areas, related links, and Context, Decision and Consequences sections.

## Executive Summary

- **One decision per file** — Each ADR captures the original decision context, date, area, and supporting links.
- **Append-only history** — Do not rewrite existing ADRs to match later implementation; add a new ADR that supersedes or refines the old one.
- **Historical migration** — The former single-file decision entries were moved here without changing their decision text.

## Numbering

Take a new ADR's number with:

```bash
npx tsx scripts/adr.ts new "<title>"   # --slug <slug> sets the file name
```

It reserves the next free number by creating the ref `refs/adr/<NNNN>` on `origin`, then writes
`docs/adr/<NNNN>-<slug>.md` from the template. The remote creates a ref only once, so two
branches never hold the same number and an ADR is never renumbered ([ADR 0203](0203-adr-numbers-are-reserved-on-the-remote.md)).
Do not take the highest number in your checkout plus one: another open branch may already hold it.

- **Renaming an ADR** — a reservation names the file, not the title: change the title (its first heading) freely, and
  keep the file name. Another file name takes a new number.
- **Without push access** — write the ADR and ask a maintainer to reserve its number.
- **The check** — `npx tsx scripts/adr.ts check` runs in CI and fails when two ADRs share a number, and when an ADR
  after 0202 has no reservation or its reservation names another file.

## Records

The list of ADRs is generated from the files in this directory, not written here, so a new ADR needs no entry of its
own and two branches that each add one never conflict ([ADR 0220](0220-the-adr-index-is-generated-not-committed.md)).
Each ADR is listed by number with its first heading as its title:

- **On the docs site** — the [Architecture Decision Records page](https://www.gocciascript.dev/docs/adr#records) lists
  every ADR under this heading.
- **In a checkout** — `npx tsx scripts/adr.ts index` prints the same list.

0121 is unused: it was reserved for the capability-gated provider imports proposal in
[#1054](https://github.com/frostney/GocciaScript/pull/1054), which was withdrawn unmerged and superseded by
[0122](0122-unified-capability-model.md). 0176 was deleted: it set performance
targets, which are not an architecture decision.
