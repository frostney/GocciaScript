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

describe("a request-time reader whose token GitHub refuses", () => {
  const saved = {
    fetch: globalThis.fetch,
    warn: console.warn,
    GITHUB_TOKEN: process.env.GITHUB_TOKEN,
    GITHUB_ARTIFACT_TOKEN: process.env.GITHUB_ARTIFACT_TOKEN,
  };

  afterEach(() => {
    globalThis.fetch = saved.fetch;
    console.warn = saved.warn;
    for (const name of ["GITHUB_TOKEN", "GITHUB_ARTIFACT_TOKEN"] as const) {
      if (saved[name] === undefined) delete process.env[name];
      else process.env[name] = saved[name];
    }
  });

  const RELEASE = {
    tag_name: "0.20.0",
    html_url: "https://github.com/frostney/GocciaScript/releases/tag/0.20.0",
  };

  /** Stand in for GitHub's API: `withToken` answers a request that carries a
   *  token, `body` with 200 one that carries none. Returns the Authorization
   *  headers sent and the warnings logged. */
  function standIn(
    token: string | null,
    withToken: number,
    body: unknown,
  ): { sent: (string | null)[]; warnings: string[] } {
    delete process.env.GITHUB_TOKEN;
    if (token === null) delete process.env.GITHUB_ARTIFACT_TOKEN;
    else process.env.GITHUB_ARTIFACT_TOKEN = token;
    const sent: (string | null)[] = [];
    const warnings: string[] = [];
    console.warn = (...args: unknown[]) => {
      warnings.push(args.join(" "));
    };
    globalThis.fetch = mock(async (_url: unknown, init?: RequestInit) => {
      const authorization = new Headers(init?.headers).get("authorization");
      sent.push(authorization);
      return authorization
        ? Response.json({ message: "refused" }, { status: withToken })
        : Response.json(body);
    }) as unknown as typeof fetch;
    return { sent, warnings };
  }

  for (const status of [401, 403, 429]) {
    test(`fetchLatestRelease asks again without it after HTTP ${status}`, async () => {
      const { sent } = standIn("token-b", status, RELEASE);
      const release = await fetchLatestRelease();
      expect(sent).toEqual(["Bearer token-b", null]);
      expect(release?.tagName).toBe("0.20.0");
    });
  }

  test("fetchRecentStableTags asks again without it", async () => {
    const { sent } = standIn("token-b", 401, [{ tag_name: "0.20.0" }]);
    const tags = await fetchRecentStableTags();
    expect(sent).toEqual(["Bearer token-b", null]);
    expect(tags).toEqual(["0.20.0"]);
  });

  test("logs the status and the variable, never the token", async () => {
    const { warnings } = standIn("token-b", 401, RELEASE);
    await fetchLatestRelease();
    expect(warnings).toEqual([
      "[github] HTTP 401 with GITHUB_ARTIFACT_TOKEN; asking again without a token",
    ]);
  });

  test("is not asked again after a failure that is not a refusal", async () => {
    const { sent, warnings } = standIn("token-b", 500, RELEASE);
    const release = await fetchLatestRelease();
    expect(sent).toEqual(["Bearer token-b"]);
    expect(release).toBeNull();
    expect(warnings).toEqual([]);
  });
});
