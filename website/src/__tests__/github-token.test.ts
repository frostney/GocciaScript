import { describe, expect, test } from "bun:test";

import { githubToken } from "../../scripts/lib/github-token";

/** Which variable the build's scripts read a GitHub API token from (#2877):
 *  `GITHUB_TOKEN`, else `GITHUB_ARTIFACT_TOKEN`, the one the hosting project
 *  sets. The values are made up. */

describe("githubToken", () => {
  test("reads GITHUB_TOKEN", () => {
    expect(githubToken({ GITHUB_TOKEN: "token-a" })).toEqual({
      variable: "GITHUB_TOKEN",
      value: "token-a",
    });
  });

  test("reads GITHUB_ARTIFACT_TOKEN when it is the only one set", () => {
    expect(githubToken({ GITHUB_ARTIFACT_TOKEN: "token-b" })).toEqual({
      variable: "GITHUB_ARTIFACT_TOKEN",
      value: "token-b",
    });
  });

  test("prefers GITHUB_TOKEN when both are set", () => {
    expect(
      githubToken({
        GITHUB_TOKEN: "token-a",
        GITHUB_ARTIFACT_TOKEN: "token-b",
      }),
    ).toEqual({ variable: "GITHUB_TOKEN", value: "token-a" });
  });

  test("passes over an empty GITHUB_TOKEN", () => {
    expect(
      githubToken({ GITHUB_TOKEN: "", GITHUB_ARTIFACT_TOKEN: "token-b" }),
    ).toEqual({ variable: "GITHUB_ARTIFACT_TOKEN", value: "token-b" });
  });

  test("is null when neither is set", () => {
    expect(githubToken({})).toBeNull();
  });
});
