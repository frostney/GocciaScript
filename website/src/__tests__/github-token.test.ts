import { afterEach, describe, expect, mock, test } from "bun:test";

import {
  fetchLatestRelease,
  fetchRecentStableTags,
  githubToken,
} from "@/lib/github";

/** Which variable a GitHub API token is read from (#2877): `GITHUB_TOKEN`,
 *  else `GITHUB_ARTIFACT_TOKEN`, the one the hosting project sets. The
 *  values are made up. */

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

describe("the request-time readers send GITHUB_ARTIFACT_TOKEN", () => {
  const saved = {
    fetch: globalThis.fetch,
    GITHUB_TOKEN: process.env.GITHUB_TOKEN,
    GITHUB_ARTIFACT_TOKEN: process.env.GITHUB_ARTIFACT_TOKEN,
  };

  afterEach(() => {
    globalThis.fetch = saved.fetch;
    for (const name of ["GITHUB_TOKEN", "GITHUB_ARTIFACT_TOKEN"] as const) {
      if (saved[name] === undefined) delete process.env[name];
      else process.env[name] = saved[name];
    }
  });

  /** Stand in for GitHub's API and return the Authorization headers sent. */
  function recordAuthorization(body: unknown): (string | null)[] {
    delete process.env.GITHUB_TOKEN;
    process.env.GITHUB_ARTIFACT_TOKEN = "token-b";
    const sent: (string | null)[] = [];
    globalThis.fetch = mock(async (_url: unknown, init?: RequestInit) => {
      sent.push(new Headers(init?.headers).get("authorization"));
      return Response.json(body);
    }) as unknown as typeof fetch;
    return sent;
  }

  test("fetchLatestRelease", async () => {
    const sent = recordAuthorization({
      tag_name: "0.20.0",
      html_url: "https://github.com/frostney/GocciaScript/releases/tag/0.20.0",
    });
    await fetchLatestRelease();
    expect(sent).toEqual(["Bearer token-b"]);
  });

  test("fetchRecentStableTags", async () => {
    const sent = recordAuthorization([{ tag_name: "0.20.0" }]);
    await fetchRecentStableTags();
    expect(sent).toEqual(["Bearer token-b"]);
  });
});
