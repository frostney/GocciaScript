import { expect, test } from "bun:test";
import { planPublish } from "../scripts/publish-plan";

const release = (version: string) => ({
  release: version,
  version: "",
  ref: `refs/tags/${version}`,
});
const trial = (version: string) => ({
  release: "nightly",
  version,
  ref: "refs/heads/main",
});

test("a release takes latest from trials and older releases", () => {
  for (const published of [
    [],
    ["0.22.0-pre.1"],
    ["0.9.0", "0.21.0", "0.23.0-pre.1"],
  ])
    expect(planPublish(release("0.22.0"), published)).toEqual({
      version: "0.22.0",
      tag: "latest",
      published: false,
    });
});

test("a release older than another does not take latest from it", () => {
  expect(planPublish(release("0.22.1"), ["0.22.0", "0.100.0"]).tag).toBe(
    "previous",
  );
});

test("a trial takes latest only while there is no release", () => {
  expect(planPublish(trial("0.22.0-pre.1"), []).tag).toBe("latest");
  expect(planPublish(trial("0.22.0-pre.2"), ["0.22.0-pre.1"]).tag).toBe(
    "latest",
  );
  for (const version of ["0.23.0-pre.1", "0.23.0-0", "0.23.0-0a.10"])
    expect(planPublish(trial(version), ["0.22.0"]).tag).toBe("next");
});

test("a version that is on npm is not published again", () => {
  expect(planPublish(release("0.22.0"), ["0.22.0"]).published).toBe(true);
  expect(planPublish(trial("0.22.0-pre.1"), ["0.22.0-pre.1"]).published).toBe(
    true,
  );
});

test("a release's version comes from its release and tag only", () => {
  for (const inputs of [
    trial("0.22.0"),
    { ...release("0.22.0"), ref: "refs/heads/main" },
    { ...release("0.21.0"), version: "0.22.0" },
  ])
    expect(() => planPublish(inputs, [])).toThrow(/tag 0\.22\.0 only/);
});

test("anything else is not a version", () => {
  for (const version of [
    ...["", "nightly", "v0.22.0", "0.22", "0.22.0-pre 1"],
    ...["01.2.3-a", "1.2.3-01", "1.2.3-pre.01", "1.2.3-pre."],
  ])
    expect(() => planPublish({ ...trial(version) }, [])).toThrow(
      /not a package version/,
    );
});
