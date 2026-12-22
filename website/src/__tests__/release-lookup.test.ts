import { afterEach, describe, expect, test } from "bun:test";
import path from "node:path";

import { BinaryPairChangedError } from "../../scripts/lib/archive-binaries";
import {
  DEFAULT_SITE_VERSIONS_URL,
  downloadReleaseAsset,
  type GhRelease,
  GithubRefusalError,
  isGithubApiUrl,
  isNightlyTag,
  type LookupContext,
  NIGHTLY_NOT_FOUND_WAIT_MS,
  planReleases,
  vendorReplaceableRelease,
} from "../../scripts/lib/release-lookup";
import {
  DEFAULT_MAX_ATTEMPTS,
  type RetryOptions,
} from "../../scripts/lib/retry-fetch";
import { DigestMismatchError } from "../../scripts/lib/wasm-modules";

/** The release lookups of `scripts/fetch-binaries.ts` (#2877), against
 *  stand-ins for GitHub's API and for the live site: a `fetch` that answers
 *  from a table, or a local server. Nothing here reaches the network. The
 *  token values are made up. */

const REPO = "frostney/GocciaScript";
const API = `https://api.github.com/repos/${REPO}`;
const LIST_URL = `${API}/releases?per_page=30`;
const FAKE_TOKEN = "made-up-token-for-tests";

/** What GitHub answers an unauthenticated caller over its hourly limit. */
function rateLimited(): Response {
  return new Response(
    JSON.stringify({
      message:
        "API rate limit exceeded for 203.0.113.7. (But here's the good news: Authenticated requests get a higher rate limit. Check out the documentation for more details.)",
      documentation_url:
        "https://docs.github.com/rest/overview/resources-in-the-rest-api#rate-limiting",
    }),
    {
      status: 403,
      statusText: "rate limit exceeded",
      headers: { "x-ratelimit-remaining": "0" },
    },
  );
}

function badCredentials(): Response {
  return new Response(JSON.stringify({ message: "Bad credentials" }), {
    status: 401,
    statusText: "Unauthorized",
  });
}

function json(body: unknown): Response {
  return new Response(JSON.stringify(body), {
    status: 200,
    statusText: "OK",
  });
}

function release(tag: string, prerelease = false): GhRelease {
  return {
    tag_name: tag,
    prerelease,
    published_at: "2026-12-01T00:00:00Z",
    assets: [
      {
        name: `gocciascript-${tag}-linux-x64.tar.gz`,
        browser_download_url: `https://github.com/${REPO}/releases/download/${tag}/gocciascript-${tag}-linux-x64.tar.gz`,
        digest: `sha256:${tag.replace(/\W/g, "").padEnd(64, "0")}`,
      },
    ],
  };
}

const LIST = [
  release("nightly", true),
  release("0.20.0"),
  release("0.19.0"),
  release("0.18.0"),
  release("0.17.0"),
];

const SITE_VERSIONS = {
  defaultVersion: "0.20.0",
  vendored: ["0.20.0", "0.19.0", "0.18.0", "nightly"],
  playground: ["0.20.0", "0.19.0", "nightly"],
};

type Call = { url: string; authorization: string | null };

/** A clock that moves only when the code under test pauses. */
function counterClock(): RetryOptions {
  let time = 0;
  return {
    now: () => time,
    sleep: async (ms) => {
      time += ms;
    },
  };
}

/** A stand-in `fetch` answering from `answer`, recording every request. */
function standIn(
  answer: (url: string, authorization: string | null) => Response,
  env: Record<string, string | undefined> = {},
  retry: RetryOptions = counterClock(),
): { ctx: LookupContext; calls: Call[]; logs: string[]; warnings: string[] } {
  const calls: Call[] = [];
  const logs: string[] = [];
  const warnings: string[] = [];
  const ctx: LookupContext = {
    fetch: async (url, init) => {
      const authorization =
        new Headers(init.headers).get("authorization") ?? null;
      calls.push({ url, authorization });
      return answer(url, authorization);
    },
    env,
    log: (line) => logs.push(line),
    warn: (line) => warnings.push(line),
    retry,
  };
  return { ctx, calls, logs, warnings };
}

const OPTIONS = {
  repo: REPO,
  nightlyTag: "nightly",
  explicitTags: null,
  assetNames: (tag: string) => [
    `gocciascript-${tag}-linux-x64.tar.gz`,
    `gocciascript-${tag}-wasm32-wasip1.tar.gz`,
  ],
};

describe("a refused releases list without a token (the issue's case)", () => {
  const run = async () => {
    const stand = standIn((url) =>
      url === DEFAULT_SITE_VERSIONS_URL ? json(SITE_VERSIONS) : rateLimited(),
    );
    const plan = await planReleases(OPTIONS, stand.ctx);
    return { plan, ...stand };
  };

  test("vendors the stable tags the live site lists", async () => {
    const { plan } = await run();
    expect(plan.source).toBe("site");
    expect(plan.stableTags).toEqual(["0.20.0", "0.19.0", "0.18.0"]);
  });

  test("downloads a stable tag from its release download address", async () => {
    const { plan } = await run();
    const record = await plan.release("0.19.0");
    expect(record.prerelease).toBe(false);
    expect(record.assets.map((a) => a.browser_download_url)).toEqual([
      `https://github.com/${REPO}/releases/download/0.19.0/gocciascript-0.19.0-linux-x64.tar.gz`,
      `https://github.com/${REPO}/releases/download/0.19.0/gocciascript-0.19.0-wasm32-wasip1.tar.gz`,
    ]);
  });

  test("downloads nightly from its release download address as a prerelease", async () => {
    const { plan } = await run();
    const record = await plan.release("nightly");
    expect(record.prerelease).toBe(true);
    expect(record.assets[0].browser_download_url).toBe(
      `https://github.com/${REPO}/releases/download/nightly/gocciascript-nightly-linux-x64.tar.gz`,
    );
  });

  test("asks GitHub's API nothing more once the list is refused", async () => {
    const { plan, calls } = await run();
    await plan.release("0.20.0");
    await plan.release("nightly");
    expect(calls.map((c) => c.url)).toEqual([
      LIST_URL,
      DEFAULT_SITE_VERSIONS_URL,
    ]);
  });

  test("says in one warning line that it fell back, and why", async () => {
    const { warnings } = await run();
    expect(warnings).toEqual([
      `GitHub refused the releases list: HTTP 403 rate limit exceeded without a token; vendoring what the live site serves instead (0.20.0, 0.19.0, 0.18.0, nightly, from ${DEFAULT_SITE_VERSIONS_URL}) through the release download addresses, without GitHub's digests`,
    ]);
  });
});

test("never vendors a tag the live site does not list", async () => {
  const { ctx } = standIn((url) =>
    url === DEFAULT_SITE_VERSIONS_URL
      ? json({ vendored: ["0.19.0", "nightly"] })
      : rateLimited(),
  );
  const plan = await planReleases(OPTIONS, ctx);
  expect(plan.stableTags).toEqual(["0.19.0"]);
});

test("picks the site's tags by the precedence rule", async () => {
  const { ctx } = standIn((url) =>
    url === DEFAULT_SITE_VERSIONS_URL
      ? json({
          vendored: [
            "0.20.1",
            "0.20.0",
            "0.19.0",
            "0.18.0",
            "0.17.0",
            "nightly",
          ],
        })
      : rateLimited(),
  );
  const plan = await planReleases(OPTIONS, ctx);
  expect(plan.stableTags).toEqual(["0.20.1", "0.19.0", "0.18.0"]);
});

test("leaves out a site tag that is not a plain version", async () => {
  const { ctx } = standIn((url) =>
    url === DEFAULT_SITE_VERSIONS_URL
      ? json({
          vendored: [
            "0.21.0/../../outside",
            "0.20.0-rc.1",
            "0.19.0",
            "nightly",
          ],
        })
      : rateLimited(),
  );
  const plan = await planReleases(OPTIONS, ctx);
  expect(plan.stableTags).toEqual(["0.19.0"]);
});

test("keeps a site tag with a `v` before its version", async () => {
  const { ctx } = standIn((url) =>
    url === DEFAULT_SITE_VERSIONS_URL
      ? json({ vendored: ["v0.20.0", "v0.19.1", "nightly"] })
      : rateLimited(),
  );
  const plan = await planReleases(OPTIONS, ctx);
  expect(plan.stableTags).toEqual(["v0.20.0", "v0.19.1"]);
});

test("reads the live site's list from GOCCIA_SITE_VERSIONS_URL", async () => {
  const siteUrl = "https://preview.example/api/versions";
  const { ctx, calls } = standIn(
    (url) => (url === siteUrl ? json(SITE_VERSIONS) : rateLimited()),
    { GOCCIA_SITE_VERSIONS_URL: siteUrl },
  );
  await planReleases(OPTIONS, ctx);
  expect(calls[1].url).toBe(siteUrl);
});

describe("a token GitHub refuses", () => {
  for (const status of [401, 403, 429]) {
    test(`is not sent again after HTTP ${status}: the list is asked once more without it`, async () => {
      const { ctx, calls } = standIn(
        (_url, authorization) =>
          authorization
            ? new Response(JSON.stringify({ message: "refused" }), { status })
            : json(LIST),
        { GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN },
      );
      const plan = await planReleases(OPTIONS, ctx);
      expect(calls.map((c) => c.authorization)).toEqual([
        `Bearer ${FAKE_TOKEN}`,
        null,
      ]);
      expect(plan.source).toBe("github");
    });
  }

  test("does not fail the lookup when GitHub answers without it", async () => {
    const { ctx } = standIn(
      (_url, authorization) => (authorization ? badCredentials() : json(LIST)),
      { GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN },
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("github");
    expect(plan.stableTags).toEqual(["0.20.0", "0.19.0", "0.18.0"]);
  });

  test("is named by its variable and status in one warning line", async () => {
    const { ctx, logs, warnings } = standIn(
      (_url, authorization) => (authorization ? badCredentials() : json(LIST)),
      { GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN },
    );
    await planReleases(OPTIONS, ctx);
    expect(warnings).toEqual([
      "releases list: HTTP 401 Unauthorized with GITHUB_ARTIFACT_TOKEN; asking again without a token",
    ]);
    expect(logs).toEqual(["releases list: HTTP 200 OK without a token"]);
  });

  test("never appears in the log or a warning", async () => {
    const { ctx, logs, warnings } = standIn(
      (url, authorization) =>
        url === DEFAULT_SITE_VERSIONS_URL
          ? json(SITE_VERSIONS)
          : authorization
            ? badCredentials()
            : rateLimited(),
      { GITHUB_TOKEN: FAKE_TOKEN },
    );
    const plan = await planReleases(OPTIONS, ctx);
    await plan.release("nightly");
    expect([...logs, ...warnings].join("\n")).not.toContain(FAKE_TOKEN);
  });

  test("and a refusal without it fall back to the live site's list", async () => {
    const { ctx, warnings } = standIn(
      (url) =>
        url === DEFAULT_SITE_VERSIONS_URL ? json(SITE_VERSIONS) : rateLimited(),
      { GITHUB_TOKEN: FAKE_TOKEN },
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("site");
    expect(warnings).toHaveLength(2);
    expect(warnings[1]).toStartWith(
      "GitHub refused the releases list: HTTP 403 rate limit exceeded with GITHUB_TOKEN, then HTTP 403 rate limit exceeded without a token;",
    );
  });
});

describe("a token GitHub accepts", () => {
  test("is named by its variable in the log, with the status", async () => {
    const { ctx, logs, warnings } = standIn(() => json(LIST), {
      GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN,
    });
    await planReleases(OPTIONS, ctx);
    expect(logs).toEqual([
      "releases list: HTTP 200 OK with GITHUB_ARTIFACT_TOKEN",
    ]);
    expect(warnings).toEqual([]);
  });
});

describe("a refused list when the live site's list cannot be read", () => {
  const attempt = (env: Record<string, string>) => {
    const { ctx } = standIn(
      (url) =>
        url === DEFAULT_SITE_VERSIONS_URL
          ? new Response("unavailable", {
              status: 503,
              statusText: "Service Unavailable",
            })
          : rateLimited(),
      env,
    );
    return planReleases(OPTIONS, ctx);
  };

  test("fails naming both refusals", async () => {
    await expect(attempt({ GITHUB_TOKEN: FAKE_TOKEN })).rejects.toThrow(
      new Error(
        `GitHub refused the releases list: HTTP 403 rate limit exceeded with GITHUB_TOKEN, then HTTP 403 rate limit exceeded without a token; and the live site's version list at ${DEFAULT_SITE_VERSIONS_URL} could not be read either: HTTP 503 Service Unavailable (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
      ),
    );
  });

  test("fails when the site answers without a vendored list", async () => {
    const { ctx } = standIn((url) =>
      url === DEFAULT_SITE_VERSIONS_URL ? json({ ok: true }) : rateLimited(),
    );
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(
      "could not be read either: its answer has no `vendored` list of tags",
    );
  });

  test("fails when the site's vendored list holds something that is not a tag", async () => {
    const { ctx } = standIn((url) =>
      url === DEFAULT_SITE_VERSIONS_URL
        ? json({ vendored: ["0.19.0", 20] })
        : rateLimited(),
    );
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(
      "could not be read either: its answer has no `vendored` list of tags",
    );
  });
});

describe("the release record of a tag", () => {
  for (const tag of ["0.20.0", "0.19.0", "0.18.0", "nightly"]) {
    test(`${tag} is its record from the releases list, with no request of its own`, async () => {
      const { ctx, calls } = standIn((url) =>
        url === LIST_URL ? json(LIST) : rateLimited(),
      );
      const plan = await planReleases(OPTIONS, ctx);
      const record = await plan.release(tag);
      expect(record).toEqual(LIST.find((r) => r.tag_name === tag) as GhRelease);
      expect(calls.map((c) => c.url)).toEqual([LIST_URL]);
    });
  }

  test("a draft carrying a release's tag is not that release's record", async () => {
    const draft = { ...release("0.20.0"), draft: true, assets: [] };
    const { ctx } = standIn((url) =>
      url === LIST_URL ? json([...LIST, draft]) : rateLimited(),
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect((await plan.release("0.20.0")).assets).toHaveLength(1);
  });

  const withoutNightly = LIST.filter((r) => r.tag_name !== "nightly");

  test("nightly missing from the list is asked for by itself", async () => {
    const { ctx, calls } = standIn((url) =>
      url === LIST_URL ? json(withoutNightly) : json(release("nightly", true)),
    );
    const plan = await planReleases(OPTIONS, ctx);
    const record = await plan.release("nightly");
    expect(record).toEqual(release("nightly", true));
    expect(calls.map((c) => c.url)).toEqual([
      LIST_URL,
      `${API}/releases/tags/nightly`,
    ]);
  });

  test("nightly missing from the list and refused uses its download address", async () => {
    const { ctx, warnings } = standIn((url) =>
      url === LIST_URL ? json(withoutNightly) : rateLimited(),
    );
    const plan = await planReleases(OPTIONS, ctx);
    const record = await plan.release("nightly");
    expect(record.prerelease).toBe(true);
    expect(record.assets[0].digest).toBeNull();
    expect(warnings).toEqual([
      "GitHub refused the release nightly: HTTP 403 rate limit exceeded without a token; using its release download address",
    ]);
  });

  test("an explicit stable tag no list holds is still skipped", async () => {
    // Guard: GOCCIA_PLAYGROUND_TAGS reads no list, and the download
    // addresses serve only nightly and the tags the site lists.
    const { ctx } = standIn(() => rateLimited());
    const plan = await planReleases(
      { ...OPTIONS, explicitTags: ["0.17.0"] },
      ctx,
    );
    await expect(plan.release("0.17.0")).rejects.toThrow(GithubRefusalError);
  });
});

describe("failures that are not a refusal keep today's result", () => {
  test("a releases list answered 404 fails without asking the site", async () => {
    // Guard: a repository that does not exist is not rescued by the
    // fallback; this is what origin/main also does.
    const { ctx, calls } = standIn(
      () => new Response("{}", { status: 404, statusText: "Not Found" }),
    );
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(
      new Error("releases list HTTP 404 Not Found"),
    );
    expect(calls).toHaveLength(1);
  });

  test("a releases list answered 500 retries and still fails without asking the site", async () => {
    const { ctx, calls } = standIn(
      () =>
        new Response("{}", {
          status: 500,
          statusText: "Internal Server Error",
        }),
      { GITHUB_TOKEN: FAKE_TOKEN },
    );
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(
      new Error(
        `releases list HTTP 500 Internal Server Error (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
      ),
    );
    expect(calls).toHaveLength(DEFAULT_MAX_ATTEMPTS);
    expect(calls.every((c) => c.url === LIST_URL)).toBe(true);
  });

  test("a 404 with a token is not asked again without it", async () => {
    const { ctx, calls } = standIn(
      () => new Response("{}", { status: 404, statusText: "Not Found" }),
      { GITHUB_TOKEN: FAKE_TOKEN },
    );
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(Error);
    expect(calls).toHaveLength(1);
  });

  test("a network failure retries and still fails without asking the site", async () => {
    const { ctx, calls } = standIn(() => {
      throw new TypeError("fetch failed");
    });
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(
      new Error(
        `releases list: fetch failed (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
      ),
    );
    expect(calls).toHaveLength(DEFAULT_MAX_ATTEMPTS);
    expect(calls.every((c) => c.url === LIST_URL)).toBe(true);
  });
});

describe("transient server errors and 429 on release lookups (#2972)", () => {
  test("a 401 with a token followed by 502 then 200 without a token succeeds", async () => {
    let unauthenticated = 0;
    const { ctx, calls, warnings } = standIn(
      (_url, authorization) => {
        if (authorization) return badCredentials();
        unauthenticated++;
        if (unauthenticated === 1) {
          return new Response("Bad Gateway", {
            status: 502,
            statusText: "Bad Gateway",
          });
        }
        return json(LIST);
      },
      { GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN },
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("github");
    expect(plan.stableTags).toEqual(["0.20.0", "0.19.0", "0.18.0"]);
    expect(calls.map((c) => c.authorization)).toEqual([
      `Bearer ${FAKE_TOKEN}`,
      null,
      null,
    ]);
    expect(warnings).toEqual([
      "releases list: HTTP 401 Unauthorized with GITHUB_ARTIFACT_TOKEN; asking again without a token",
      `releases list: HTTP 502 Bad Gateway without a token (attempt 1 of ${DEFAULT_MAX_ATTEMPTS}); retrying in 1s`,
    ]);
  });

  test("a 502 with a token retries with the token and succeeds on 200", async () => {
    let seen = 0;
    const { ctx, calls } = standIn(
      () => {
        seen++;
        return seen === 1
          ? new Response("Bad Gateway", {
              status: 502,
              statusText: "Bad Gateway",
            })
          : json(LIST);
      },
      { GITHUB_TOKEN: FAKE_TOKEN },
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("github");
    expect(calls.map((c) => c.authorization)).toEqual([
      `Bearer ${FAKE_TOKEN}`,
      `Bearer ${FAKE_TOKEN}`,
    ]);
  });

  test("a 502 then 401 with a token falls back to unauthenticated", async () => {
    let authed = 0;
    const { ctx, calls } = standIn(
      (_url, authorization) => {
        if (authorization) {
          authed++;
          return authed === 1
            ? new Response("Bad Gateway", {
                status: 502,
                statusText: "Bad Gateway",
              })
            : badCredentials();
        }
        return json(LIST);
      },
      { GITHUB_TOKEN: FAKE_TOKEN },
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("github");
    expect(calls.map((c) => c.authorization)).toEqual([
      `Bearer ${FAKE_TOKEN}`,
      `Bearer ${FAKE_TOKEN}`,
      null,
    ]);
  });

  test("an unauthenticated 429 retries and succeeds on 200 without asking the site", async () => {
    let seen = 0;
    const { ctx, calls } = standIn(() => {
      seen++;
      return seen === 1
        ? new Response("Too Many Requests", {
            status: 429,
            statusText: "Too Many Requests",
          })
        : json(LIST);
    });
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("github");
    expect(calls.map((c) => c.url)).toEqual([LIST_URL, LIST_URL]);
  });

  test("an unauthenticated 429 on every attempt still falls back to the live site naming the attempts", async () => {
    const { ctx, calls, warnings } = standIn((url) =>
      url === DEFAULT_SITE_VERSIONS_URL
        ? json(SITE_VERSIONS)
        : new Response("Too Many Requests", {
            status: 429,
            statusText: "Too Many Requests",
          }),
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("site");
    expect(calls.filter((c) => c.url === LIST_URL)).toHaveLength(
      DEFAULT_MAX_ATTEMPTS,
    );
    expect(
      warnings.some((w) =>
        w.includes(
          `GitHub refused the releases list: HTTP 429 Too Many Requests without a token (after ${DEFAULT_MAX_ATTEMPTS} attempts);`,
        ),
      ),
    ).toBe(true);
  });

  test("an unauthenticated 429 retried into 502s still falls back to the live site, as on main", async () => {
    let listCalls = 0;
    const { ctx, warnings } = standIn((url) => {
      if (url === DEFAULT_SITE_VERSIONS_URL) return json(SITE_VERSIONS);
      listCalls++;
      return listCalls === 1
        ? new Response("Too Many Requests", {
            status: 429,
            statusText: "Too Many Requests",
          })
        : new Response("Bad Gateway", {
            status: 502,
            statusText: "Bad Gateway",
          });
    });
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("site");
    expect(listCalls).toBe(DEFAULT_MAX_ATTEMPTS);
    expect(
      warnings.some((w) =>
        w.includes(
          `GitHub refused the releases list: HTTP 429 Too Many Requests without a token, then HTTP 502 Bad Gateway without a token (after ${DEFAULT_MAX_ATTEMPTS} attempts);`,
        ),
      ),
    ).toBe(true);
  });

  test("an unauthenticated 429 retried into network errors still falls back to the live site", async () => {
    let listCalls = 0;
    const { ctx, warnings } = standIn((url) => {
      if (url === DEFAULT_SITE_VERSIONS_URL) return json(SITE_VERSIONS);
      listCalls++;
      if (listCalls === 1) {
        return new Response("Too Many Requests", {
          status: 429,
          statusText: "Too Many Requests",
        });
      }
      throw new TypeError("fetch failed");
    });
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("site");
    expect(listCalls).toBe(DEFAULT_MAX_ATTEMPTS);
    expect(
      warnings.some((w) =>
        w.includes(
          `GitHub refused the releases list: HTTP 429 Too Many Requests without a token, then fetch failed (after ${DEFAULT_MAX_ATTEMPTS} attempts);`,
        ),
      ),
    ).toBe(true);
  });

  test("a 503 then 200 from the live site fallback succeeds", async () => {
    let siteCalls = 0;
    const { ctx } = standIn((url) => {
      if (url === DEFAULT_SITE_VERSIONS_URL) {
        siteCalls++;
        return siteCalls === 1
          ? new Response("Service Unavailable", {
              status: 503,
              statusText: "Service Unavailable",
            })
          : json(SITE_VERSIONS);
      }
      return rateLimited();
    });
    const plan = await planReleases(OPTIONS, ctx);
    expect(plan.source).toBe("site");
    expect(siteCalls).toBe(2);
  });

  test("a 504 then 200 on a single-release lookup succeeds", async () => {
    let singleCalls = 0;
    const withoutNightly = LIST.filter((r) => r.tag_name !== "nightly");
    const { ctx } = standIn((url) => {
      if (url === LIST_URL) return json(withoutNightly);
      singleCalls++;
      return singleCalls === 1
        ? new Response("Gateway Timeout", {
            status: 504,
            statusText: "Gateway Timeout",
          })
        : json(release("nightly", true));
    });
    const plan = await planReleases(OPTIONS, ctx);
    const record = await plan.release("nightly");
    expect(record.tag_name).toBe("nightly");
    expect(singleCalls).toBe(2);
  });

  test("invalid JSON on a 200 answer is not retried as a network error", async () => {
    const { ctx, calls } = standIn(
      () => new Response("<html>not json</html>", { status: 200 }),
    );
    await expect(planReleases(OPTIONS, ctx)).rejects.toThrow(SyntaxError);
    expect(calls).toHaveLength(1);
  });
});

describe("the token goes to https://api.github.com only", () => {
  test.each([
    [`${API}/releases`, true],
    [`https://api.github.com:443/repos/${REPO}`, true],
    [`http://api.github.com/repos/${REPO}`, false],
    [`https://api.github.com.example.net/repos/${REPO}`, false],
    [`https://github.com/${REPO}/releases/download/nightly/x.zip`, false],
    [`http://127.0.0.1:4000/repos/${REPO}`, false],
    ["not a url", false],
  ])("isGithubApiUrl(%p) is %p", (url, expected) => {
    expect(isGithubApiUrl(url)).toBe(expected);
  });

  test("the live site's list is asked without it", async () => {
    const { ctx, calls } = standIn(
      (url) =>
        url === DEFAULT_SITE_VERSIONS_URL ? json(SITE_VERSIONS) : rateLimited(),
      { GITHUB_TOKEN: FAKE_TOKEN, GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN },
    );
    await planReleases(OPTIONS, ctx);
    expect(calls).toEqual([
      { url: LIST_URL, authorization: `Bearer ${FAKE_TOKEN}` },
      { url: LIST_URL, authorization: null },
      { url: DEFAULT_SITE_VERSIONS_URL, authorization: null },
    ]);
  });

  test("a stand-in API on another host receives no Authorization header", async () => {
    const seen: (string | null)[] = [];
    const server = Bun.serve({
      hostname: "127.0.0.1",
      port: 0,
      fetch(request) {
        seen.push(request.headers.get("authorization"));
        return Response.json(
          new URL(request.url).pathname.endsWith("/releases")
            ? LIST.filter((r) => r.tag_name !== "nightly")
            : release("nightly", true),
        );
      },
    });
    try {
      const ctx: LookupContext = {
        fetch: (url, init) => fetch(url, init),
        env: {
          GOCCIA_GITHUB_API_URL: `http://127.0.0.1:${server.port}`,
          GITHUB_TOKEN: FAKE_TOKEN,
          GITHUB_ARTIFACT_TOKEN: FAKE_TOKEN,
        },
        log: () => {},
        warn: () => {},
      };
      const plan = await planReleases(OPTIONS, ctx);
      await plan.release("nightly");
      expect(seen).toEqual([null, null]);
    } finally {
      server.stop(true);
    }
  });
});

describe("scripts/fetch-binaries.ts with every lookup refused", () => {
  let server: ReturnType<typeof Bun.serve> | null = null;
  afterEach(() => {
    server?.stop(true);
    server = null;
  });

  test("exits 1 naming both refusals after retrying the 503 site lookup", async () => {
    const seen: string[] = [];
    server = Bun.serve({
      hostname: "127.0.0.1",
      port: 0,
      fetch(request) {
        const url = new URL(request.url);
        seen.push(`${request.method} ${url.pathname}`);
        if (url.pathname === "/api/versions") {
          return new Response("unavailable", {
            status: 503,
            statusText: "Service Unavailable",
          });
        }
        return rateLimited();
      },
    });
    const origin = `http://127.0.0.1:${server.port}`;
    const child = Bun.spawn(
      ["bun", path.join(import.meta.dir, "../../scripts/fetch-binaries.ts")],
      {
        env: {
          PATH: process.env.PATH ?? "",
          HOME: process.env.HOME ?? "",
          GOCCIA_GITHUB_API_URL: origin,
          GOCCIA_SITE_VERSIONS_URL: `${origin}/api/versions`,
          // Anything that still asks the real hosts goes to the stand-in
          // and fails there, so this test never reaches the network.
          HTTPS_PROXY: origin,
          HTTP_PROXY: origin,
          NO_PROXY: "127.0.0.1",
        },
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const output =
      (await new Response(child.stdout).text()) +
      (await new Response(child.stderr).text());
    expect(await child.exited).toBe(1);
    // A local server sends the standard reason phrase, not GitHub's
    // "rate limit exceeded".
    expect(output).toContain(
      `[fetch-binaries] failed: GitHub refused the releases list: HTTP 403 Forbidden without a token; and the live site's version list at ${origin}/api/versions could not be read either: HTTP 503 Service Unavailable (after ${DEFAULT_MAX_ATTEMPTS} attempts)`,
    );
    expect(seen).toEqual([
      `GET /repos/${REPO}/releases`,
      ...Array.from(
        { length: DEFAULT_MAX_ATTEMPTS },
        () => "GET /api/versions",
      ),
    ]);
  }, 15_000);
});

describe("the nightly while its release is being replaced (#3134)", () => {
  const withoutNightly = LIST.filter((r) => r.tag_name !== "nightly");
  const NIGHTLY_URL = `${API}/releases/tags/nightly`;
  const notFound = () =>
    new Response("Not Found", { status: 404, statusText: "Not Found" });

  test("nightly missing from the list is asked again after a 404 until it is back", async () => {
    let lookups = 0;
    const { ctx, calls, warnings } = standIn((url) => {
      if (url === LIST_URL) return json(withoutNightly);
      lookups++;
      return lookups <= 2 ? notFound() : json(release("nightly", true));
    });
    const plan = await planReleases(OPTIONS, ctx);
    expect(await plan.release("nightly")).toEqual(release("nightly", true));
    expect(calls.map((c) => c.url)).toEqual([
      LIST_URL,
      NIGHTLY_URL,
      NIGHTLY_URL,
      NIGHTLY_URL,
    ]);
    expect(warnings).toHaveLength(2);
    expect(warnings[0]).toMatch(
      /^release nightly without a token: HTTP 404 Not Found; asking again in 5s \(a release being replaced answers 404 for a while; 0s of up to 60s\)$/,
    );
  });

  test("a nightly 404 for the whole wait fails naming the time waited", async () => {
    let time = 0;
    const { ctx, calls } = standIn(
      (url) => (url === LIST_URL ? json(withoutNightly) : notFound()),
      {},
      {
        now: () => time,
        sleep: async (ms) => {
          time += ms;
        },
      },
    );
    const plan = await planReleases(OPTIONS, ctx);
    await expect(plan.release("nightly")).rejects.toThrow(
      new Error(
        `release nightly HTTP 404 Not Found (still missing after asking for ${NIGHTLY_NOT_FOUND_WAIT_MS / 1_000}s, 13 requests)`,
      ),
    );
    expect(calls.filter((c) => c.url === NIGHTLY_URL)).toHaveLength(13);
  });

  test("a released version's 404 is asked once", async () => {
    const { ctx, calls } = standIn(() => notFound());
    const plan = await planReleases(
      { ...OPTIONS, explicitTags: ["0.17.0"] },
      ctx,
    );
    await expect(plan.release("0.17.0")).rejects.toThrow(
      new Error("release 0.17.0 HTTP 404 Not Found"),
    );
    expect(calls.map((c) => c.url)).toEqual([`${API}/releases/tags/0.17.0`]);
  });

  test("refresh asks for the record again even when the list held one", async () => {
    const replaced = {
      ...release("nightly", true),
      published_at: "2026-12-22T05:14:27Z",
    };
    const { ctx, calls } = standIn((url) =>
      url === LIST_URL ? json(LIST) : json(replaced),
    );
    const plan = await planReleases(OPTIONS, ctx);
    expect(await plan.refresh("nightly")).toEqual(replaced);
    expect(calls.map((c) => c.url)).toEqual([LIST_URL, NIGHTLY_URL]);
  });
});

describe("vendorReplaceableRelease (#3134)", () => {
  const old: GhRelease = {
    ...release("nightly", true),
    assets: [
      ...release("nightly", true).assets,
      {
        name: "gocciascript-nightly-wasm32-wasip1.tar.gz",
        browser_download_url: "https://example.test/wasm.tar.gz",
        digest: `sha256:${"a".repeat(64)}`,
      },
    ],
  };
  const replaced: GhRelease = {
    ...old,
    assets: old.assets.map((a) => ({
      ...a,
      digest: `sha256:${"f".repeat(64)}`,
    })),
  };
  const withoutDigests: GhRelease = {
    ...old,
    assets: old.assets.map((a) => ({ ...a, digest: null })),
  };
  const mismatch = () =>
    new DigestMismatchError("digest mismatch: expected …, got …");

  /** Steps that record what they were given; `native` and `wasm` throw a
   *  mismatch while their record is in `stale`. */
  function steps(options: {
    stale: { native?: GhRelease[]; wasm?: GhRelease[] };
    refresh: () => Promise<GhRelease>;
  }) {
    const seen: string[] = [];
    const warnings: string[] = [];
    const name = (r: GhRelease) =>
      r === old ? "old" : r === replaced ? "new" : "other";
    return {
      seen,
      warnings,
      run: () =>
        vendorReplaceableRelease(old, {
          refresh: options.refresh,
          native: async (r) => {
            seen.push(`native ${name(r)}`);
            if (options.stale.native?.includes(r)) throw mismatch();
            return `native ${name(r)}`;
          },
          wasm: async (r, entry) => {
            seen.push(`wasm ${name(r)}`);
            if (options.stale.wasm?.includes(r)) throw mismatch();
            return `${entry} + wasm ${name(r)}`;
          },
          withoutWasm: (entry, err) => {
            warnings.push(`skipped: ${err.message}`);
            return entry;
          },
          warn: (line) => warnings.push(line),
        }),
    };
  }

  test("vendors native and wasm again from the new record when the release was replaced", async () => {
    const t = steps({
      stale: { native: [old] },
      refresh: async () => replaced,
    });
    expect(await t.run()).toBe("native new + wasm new");
    expect(t.seen).toEqual(["native old", "native new", "wasm new"]);
    expect(t.warnings).toEqual([
      "nightly: digest mismatch: expected …, got …; the release was replaced since its record was read, so it is fetched again from the new record",
    ]);
  });

  test("a wasm mismatch from a replaced release vendors both again from the new record", async () => {
    const t = steps({ stale: { wasm: [old] }, refresh: async () => replaced });
    expect(await t.run()).toBe("native new + wasm new");
    expect(t.seen).toEqual([
      "native old",
      "wasm old",
      "native new",
      "wasm new",
    ]);
  });

  test("a native mismatch the new record does not explain is thrown", async () => {
    const t = steps({
      stale: { native: [old] },
      refresh: async () => ({ ...old }),
    });
    await expect(t.run()).rejects.toThrow(DigestMismatchError);
    expect(t.seen).toEqual(["native old"]);
  });

  test("a wasm mismatch the new record does not explain skips the modules, as before", async () => {
    const t = steps({
      stale: { wasm: [old] },
      refresh: async () => ({ ...old }),
    });
    expect(await t.run()).toBe("native old");
    expect(t.warnings).toEqual(["skipped: digest mismatch: expected …, got …"]);
  });

  test("a record without digests (a refused lookup) is no replacement", async () => {
    const t = steps({
      stale: { native: [old, withoutDigests] },
      refresh: async () => withoutDigests,
    });
    await expect(t.run()).rejects.toThrow(DigestMismatchError);
    expect(t.seen).toEqual(["native old"]);
  });

  test("a refresh that fails keeps the mismatch and says why", async () => {
    const t = steps({
      stale: { native: [old] },
      refresh: async () => {
        throw new Error("release nightly HTTP 503 Service Unavailable");
      },
    });
    await expect(t.run()).rejects.toThrow(
      new DigestMismatchError(
        "digest mismatch: expected …, got …; and reading the release again failed: release nightly HTTP 503 Service Unavailable",
      ),
    );
  });

  test("any other failure is thrown without reading the record again", async () => {
    let refreshes = 0;
    await expect(
      vendorReplaceableRelease(old, {
        refresh: async () => {
          refreshes++;
          return replaced;
        },
        native: async () => {
          throw new Error("download failed");
        },
        wasm: async (_r, entry) => entry,
        withoutWasm: (entry) => entry,
        warn: () => {},
      }),
    ).rejects.toThrow("download failed");
    expect(refreshes).toBe(0);
  });

  test("a later pass that fails keeps the native binaries the first pass vendored, without modules", async () => {
    const warnings: string[] = [];
    let natives = 0;
    const entry = await vendorReplaceableRelease(old, {
      refresh: async () => replaced,
      native: async (r) => {
        natives++;
        if (r === replaced)
          throw new Error("download failed (after 4 attempts)");
        return "native old";
      },
      wasm: async () => {
        throw mismatch();
      },
      withoutWasm: (e, err) => {
        warnings.push(`skipped: ${err.message}`);
        return e;
      },
      warn: () => {},
    });
    expect(entry).toBe("native old");
    expect(natives).toBe(2);
    expect(warnings).toEqual(["skipped: download failed (after 4 attempts)"]);
  });

  test("a later pass that fails after replacing some binaries is thrown, since no entry describes them", async () => {
    const skipped: string[] = [];
    await expect(
      vendorReplaceableRelease(old, {
        refresh: async () => replaced,
        native: async (r) => {
          if (r === replaced)
            throw new BinaryPairChangedError(
              "1 of 2 binaries in vendor/nightly were replaced before this failed",
            );
          return "native old";
        },
        wasm: async () => {
          throw mismatch();
        },
        withoutWasm: (e, err) => {
          skipped.push(err.message);
          return e;
        },
        warn: () => {},
      }),
    ).rejects.toBeInstanceOf(BinaryPairChangedError);
    expect(skipped).toEqual([]);
  });

  test("a later pass whose native archive does not match either keeps the first pass's binaries", async () => {
    const entry = await vendorReplaceableRelease(old, {
      refresh: async () => replaced,
      native: async (r) => {
        if (r === replaced) throw mismatch();
        return "native old";
      },
      wasm: async () => {
        throw mismatch();
      },
      withoutWasm: (e) => e,
      warn: () => {},
    });
    expect(entry).toBe("native old");
  });

  test("stops after maxRefreshes new records", async () => {
    let n = 0;
    let natives = 0;
    await expect(
      vendorReplaceableRelease(old, {
        refresh: async () => {
          if (n >= 5) throw new Error("refreshed without end");
          return {
            ...old,
            assets: old.assets.map((a) => ({
              ...a,
              digest: `sha256:${String(++n).padStart(64, "0")}`,
            })),
          };
        },
        native: async () => {
          natives++;
          throw mismatch();
        },
        wasm: async (_r, entry) => entry,
        withoutWasm: (entry) => entry,
        warn: () => {},
        maxRefreshes: 2,
      }),
    ).rejects.toThrow(DigestMismatchError);
    expect(natives).toBe(3);
  });
});

describe("release archive downloads (#2972, #3134)", () => {
  const ARCHIVE = {
    name: "gocciascript-nightly-linux-x64.tar.gz",
    browser_download_url: "https://example.test/nightly.tar.gz",
  };
  const RELEASED = {
    name: "gocciascript-0.20.0-linux-x64.tar.gz",
    browser_download_url: "https://example.test/0.20.0.tar.gz",
  };
  const bytes = new Uint8Array([1, 2, 3]);
  const notFound = () =>
    new Response("Not Found", { status: 404, statusText: "Not Found" });

  test("the nightly's archive answered 404, 404, then 200 is downloaded, saying so while waiting", async () => {
    let n = 0;
    const { ctx, calls, warnings } = standIn(() =>
      ++n <= 2 ? notFound() : new Response(bytes),
    );
    expect(
      await downloadReleaseAsset("nightly", "nightly", ARCHIVE, ctx),
    ).toEqual(bytes);
    expect(calls).toHaveLength(3);
    expect(warnings).toEqual([
      "download gocciascript-nightly-linux-x64.tar.gz: HTTP 404 Not Found; asking again in 5s (a release being replaced answers 404 for a while; 0s of up to 60s)",
      "download gocciascript-nightly-linux-x64.tar.gz: HTTP 404 Not Found; asking again in 5s (a release being replaced answers 404 for a while; 5s of up to 60s)",
    ]);
  });

  test("the nightly's archive answered 404 for the whole wait fails naming the time waited", async () => {
    const { ctx, calls } = standIn(() => notFound());
    await expect(
      downloadReleaseAsset("Nightly", "nightly", ARCHIVE, ctx),
    ).rejects.toThrow(
      `download gocciascript-nightly-linux-x64.tar.gz HTTP 404 Not Found (still missing after asking for ${NIGHTLY_NOT_FOUND_WAIT_MS / 1_000}s, 13 requests)`,
    );
    expect(calls).toHaveLength(13);
  });

  test("the nightly's archive fetched after another one, with no digest in its record, is asked once", async () => {
    const { ctx, calls, warnings } = standIn(() => notFound());
    const err = await downloadReleaseAsset(
      "nightly",
      "nightly",
      { ...ARCHIVE, digest: null },
      ctx,
      { afterEarlierArchive: true },
    ).catch((e: unknown) => e);
    expect((err as Error).message).toBe(
      "download gocciascript-nightly-linux-x64.tar.gz HTTP 404 Not Found",
    );
    expect(calls).toHaveLength(1);
    expect(warnings).toEqual([]);
  });

  test("the nightly's archive fetched after another one waits out a 404 when its record has a digest", async () => {
    let n = 0;
    const { ctx, calls, warnings } = standIn(() =>
      ++n <= 2 ? notFound() : new Response(bytes),
    );
    expect(
      await downloadReleaseAsset(
        "nightly",
        "nightly",
        { ...ARCHIVE, digest: `sha256:${"a".repeat(64)}` },
        ctx,
        { afterEarlierArchive: true },
      ),
    ).toEqual(bytes);
    expect(calls).toHaveLength(3);
    expect(warnings).toHaveLength(2);
  });

  test("the nightly's first archive waits out a 404 with no digest in its record", async () => {
    let n = 0;
    const { ctx, calls } = standIn(() =>
      ++n <= 1 ? notFound() : new Response(bytes),
    );
    expect(
      await downloadReleaseAsset(
        "nightly",
        "nightly",
        { ...ARCHIVE, digest: null },
        ctx,
      ),
    ).toEqual(bytes);
    expect(calls).toHaveLength(2);
  });

  test("a released version's archive answered 404 is asked once", async () => {
    const { ctx, calls, warnings } = standIn(() => notFound());
    await expect(
      downloadReleaseAsset("0.20.0", "nightly", RELEASED, ctx),
    ).rejects.toThrow(
      "download gocciascript-0.20.0-linux-x64.tar.gz HTTP 404 Not Found",
    );
    expect(calls).toHaveLength(1);
    expect(warnings).toEqual([]);
  });

  test("a released version's archive answered 504 then 200 is downloaded", async () => {
    let n = 0;
    const { ctx, calls } = standIn(() =>
      ++n === 1
        ? new Response("Gateway Timeout", {
            status: 504,
            statusText: "Gateway Timeout",
          })
        : new Response(bytes),
    );
    expect(
      await downloadReleaseAsset("0.20.0", "nightly", RELEASED, ctx),
    ).toEqual(bytes);
    expect(calls).toHaveLength(2);
  });

  test("the nightly tag is matched whatever its case", () => {
    expect(isNightlyTag("Nightly", "nightly")).toBe(true);
    expect(isNightlyTag("0.20.0", "nightly")).toBe(false);
  });
});
