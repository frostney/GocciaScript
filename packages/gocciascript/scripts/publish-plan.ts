#!/usr/bin/env bun
/**
 * What `.github/workflows/npm-publish.yml` is to do, from its inputs and from
 * what npm has already: the version, the tag npm gives it, and whether it is
 * there already. Reads RELEASE, VERSION and GITHUB_REF; writes `version`,
 * `tag` and `published` to GITHUB_OUTPUT.
 */

import { appendFileSync } from "node:fs";

const PACKAGE_URL = "https://registry.npmjs.org/gocciascript";
// semver's: a number has no zero in front
const NUMBERS = String.raw`(?:0|[1-9]\d*)(?:\.(?:0|[1-9]\d*)){2}`;
const NAME = String.raw`(?:0|[1-9]\d*|\d*[A-Za-z-][0-9A-Za-z-]*)`;
const STABLE = new RegExp(`^${NUMBERS}$`);
const PRERELEASE = new RegExp(`^${NUMBERS}-${NAME}(?:\\.${NAME})*$`);

export type Plan = { version: string; tag: string; published: boolean };

function isNewer(a: string, b: string): boolean {
  const [left, right] = [a, b].map((version) => version.split(".").map(Number));
  const at = left.findIndex((number, i) => number !== right[i]);
  return at >= 0 && left[at] > right[at];
}

/** `published` has every version npm has, prereleases too. */
export function planPublish(
  inputs: { release: string; version: string; ref: string },
  published: readonly string[],
): Plan {
  const version = inputs.version || inputs.release;
  const stable = STABLE.test(version);
  if (!stable && !PRERELEASE.test(version))
    throw new Error(
      `"${version}" is not a package version; name one, such as 0.22.0-pre.1`,
    );
  // A release's package is the release: its module and its host code.
  if (
    stable &&
    (inputs.release !== version || inputs.ref !== `refs/tags/${version}`)
  )
    throw new Error(
      `${version} is published from the release and the tag ${version} only (gh workflow run npm-publish.yml --ref ${version} -f release=${version}); a trial needs a version such as ${version}-pre.1`,
    );
  const releases = published.filter((other) => STABLE.test(other));
  // npm gives a package's first version `latest` whatever its tag, and that
  // stays until a release takes it.
  let tag = releases.length === 0 ? "latest" : "next";
  if (stable)
    tag = releases.some((other) => isNewer(other, version))
      ? "previous"
      : "latest";
  return { version, tag, published: published.includes(version) };
}

if (import.meta.main) {
  const response = await fetch(PACKAGE_URL, {
    headers: { "cache-control": "no-cache" },
  });
  if (!response.ok && response.status !== 404)
    throw new Error(`${PACKAGE_URL}: HTTP ${response.status}`);
  const { versions = {} } = response.ok
    ? ((await response.json()) as { versions?: Record<string, unknown> })
    : {};
  const plan = planPublish(
    {
      release: process.env.RELEASE ?? "",
      version: process.env.VERSION ?? "",
      ref: process.env.GITHUB_REF ?? "",
    },
    Object.keys(versions),
  );
  console.log(
    plan.published
      ? `::notice::gocciascript ${plan.version} is on npm already; nothing to publish`
      : `gocciascript ${plan.version} gets the npm tag ${plan.tag}`,
  );
  const lines = Object.entries(plan).map(([name, value]) => `${name}=${value}`);
  if (process.env.GITHUB_OUTPUT)
    appendFileSync(process.env.GITHUB_OUTPUT, `${lines.join("\n")}\n`);
}
