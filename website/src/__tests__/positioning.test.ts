import { describe, expect, test } from "bun:test";
import path from "node:path";
import { buildGocciaApiSkillMd, buildLlmsTxt } from "@/lib/agent-discovery";
import {
  buildHomeStructuredData,
  COMPILER_SUPPORT_ANSWER,
  ECMASCRIPT_SCOPE_ANSWER,
  ECMASCRIPT_SCOPE_QUESTION,
  GOCCIASCRIPT_META_DESCRIPTION,
  GOCCIASCRIPT_SUMMARY,
  NATIVE_PLATFORM_DESCRIPTION,
  NODE_COMPATIBILITY_ANSWER,
  POSITIONING_FAQS,
  PRODUCTION_READY_ANSWER,
  PRODUCTION_READY_QUESTION,
  TYPE_ANNOTATIONS_ANSWER,
  TYPESCRIPT_JSX_ANSWER,
  VITEST_COMPATIBILITY_ANSWER,
} from "@/lib/positioning";

/**
 * Claims the compatibility copy may never make: the drop-in audit has not
 * closed, and no repository evidence compares this runner's wall-clock
 * against Vitest.
 *
 * Each alternative carries its own boundaries because `%` is not a word
 * character — a single trailing `\b` around the whole alternation silently
 * stopped `100%` from ever matching when followed by a space.
 */
const FORBIDDEN_CLAIM_PATTERNS: readonly RegExp[] = [
  /\b100\s*%/i,
  /\bexact(?:ly)?\s+compatible\b/i,
  /\bfully\s+compatible\b/i,
  /\bcomplete\s+drop-in\b/i,
  /\b(?:faster|quicker|speedier|snappier)\s+than\s+Vitest\b/i,
  /\b(?:outperforms|outpaces|outruns|beats)\s+Vitest\b/i,
];

function expectConcepts(text: string, concepts: readonly RegExp[]) {
  for (const concept of concepts) {
    expect(text).toMatch(concept);
  }
}

describe("GocciaScript positioning", () => {
  test("keeps the canonical summary centered on embedding", () => {
    expectConcepts(GOCCIASCRIPT_SUMMARY, [
      /ECMAScript engine for embedding/i,
      /sensible defaults that are easy to customize/i,
      /hosts define.+capabilities.+runtime surface.+execution limits/i,
      /sandbox mode is a reference host for code that AI agents generate/i,
      /made for embedding in native applications/i,
    ]);
    expect(GOCCIASCRIPT_SUMMARY).toMatch(
      /ECMAScript engine for embedding[\s\S]+Hosts define[\s\S]+reference host[\s\S]+made for embedding in native applications/,
    );
    expect(GOCCIASCRIPT_SUMMARY).not.toMatch(/sandbox-first/i);
    expect(GOCCIASCRIPT_SUMMARY.indexOf("engine for embedding")).toBeLessThan(
      GOCCIASCRIPT_SUMMARY.indexOf("AI agents"),
    );
    expect(GOCCIASCRIPT_SUMMARY.indexOf("test262")).toBeLessThan(
      GOCCIASCRIPT_SUMMARY.indexOf("FreePascal"),
    );
    expect(GOCCIASCRIPT_SUMMARY).toContain("Shotcup");
    expect(GOCCIASCRIPT_META_DESCRIPTION).toMatch(
      /^An ECMAScript engine for embedding/,
    );
    expect(GOCCIASCRIPT_META_DESCRIPTION).not.toMatch(/AI agents/);
  });

  test("states production use and pre-1.0 upgrade guidance together", () => {
    expectConcepts(PRODUCTION_READY_ANSWER, [
      /Shotcup/,
      /test262/,
      /fuzz/,
      /pre-1\.0/,
      /pin a version/,
    ]);
    expect(PRODUCTION_READY_ANSWER).not.toContain(
      "expect breaking changes between any two releases",
    );
    expect(POSITIONING_FAQS).toContainEqual({
      question: PRODUCTION_READY_QUESTION,
      answer: PRODUCTION_READY_ANSWER,
    });
  });

  test("distinguishes the implementation from the recommended profile", () => {
    expectConcepts(ECMASCRIPT_SCOPE_ANSWER, [
      /implements core ECMAScript/i,
      /recommended profile/i,
      /product policy.+implementation ceiling/i,
      /traditional for loops/i,
      /for\.\.\.in/i,
      /while\/do\.\.\.while/i,
      /non-strict Script semantics/i,
      /There is no eval: the host removes it, and no setting installs it/i,
      /Annex B.+test262 conformance target/i,
      /the ones that already ship stay as they are, always on or behind their existing flags, and new ones will go behind an opt-in Profile field/i,
      /all of test262 in every mode test262 requires/i,
      /tracks TC39 proposals, including stage 1 and 2/i,
      /there are no presets/i,
    ]);
    expect(ECMASCRIPT_SCOPE_ANSWER).not.toMatch(/not a pre-1\.0 target/i);
  });

  test("names no engine setting that was removed", async () => {
    const texts = [
      "../../../VISION.md",
      "../../../CONTEXT.md",
      "../lib/positioning.ts",
      "../lib/agent-discovery.ts",
      "../lib/landing-data.ts",
      "../lib/site-markdown.ts",
      "../components/landing.tsx",
    ];
    for (const text of texts)
      expect(
        await Bun.file(path.join(import.meta.dir, text)).text(),
      ).not.toMatch(
        /EnableEval|EnableShadowRealm|Engine\.Compatibility|FunctionConstructor\.Enabled/,
      );
  });

  test("keeps type annotations standards-first", () => {
    expectConcepts(TYPE_ANNOTATIONS_ANSWER, [
      /TC39 Type Annotations proposal/i,
      /types-as-comments runtime model/i,
      /optional --strict-types.+runtime enforcement/i,
      /inferred primitive contracts/i,
      /not a replacement.+static structural type checker/i,
    ]);
  });

  test("states the capability rule and the sandbox fs API", () => {
    expectConcepts(NODE_COMPATIBILITY_ANSWER, [
      /when it fits the vision and cannot be shimmed in userland/i,
      /leaves what userland can shim to userland/i,
      /same rule covers CommonJS and the general node: modules/i,
      /Node-compatible to a degree.+runtime extensions a host installs/i,
      /node:async_hooks/,
      /Node-compatible fs API/i,
      /virtual filesystem/i,
      /synchronous, callback, and promise-based methods/i,
      /does not expose the ambient host filesystem/i,
    ]);
  });

  test("never words Node compatibility as a non-goal", () => {
    for (const text of [
      NODE_COMPATIBILITY_ANSWER,
      PRODUCTION_READY_ANSWER,
      GOCCIASCRIPT_SUMMARY,
      GOCCIASCRIPT_META_DESCRIPTION,
    ]) {
      expect(text).not.toMatch(
        /non-goal|not a (?:complete )?Node(?:\.js)? host/i,
      );
      expect(text).not.toMatch(/ESM-to-CommonJS/i);
      expect(text).not.toMatch(/bundler|esbuild|rollup|\btty\b/i);
      expect(text).not.toMatch(/sandbox-first/i);
    }
    for (const { answer } of POSITIONING_FAQS)
      expect(answer).not.toMatch(/sandbox-first/i);
  });

  test("frames Vitest compatibility as a direction with its gaps named", () => {
    expectConcepts(VITEST_COMPATIBILITY_ANSWER, [
      /Vitest and Jest test API/i,
      /pinned Vitest release/i,
      /semantics oracle/i,
      /direction, not a finished claim/i,
      // Was /no vi namespace/i. That gap closed: `vi` is importable from
      // "vitest" and covers fn, spyOn and factory-form mock. The contract this
      // test defends is that the answer keeps naming its gaps, so it now
      // asserts the two that are actually true — an unimplemented member
      // fails loudly, and the namespace is not ambient.
      /throw a named error/i,
      /rather than as an ambient global/i,
      /rather than about raw engine throughput/i,
    ]);
  });

  test("never upgrades the compatibility direction into an absolute claim", () => {
    for (const pattern of FORBIDDEN_CLAIM_PATTERNS)
      expect(VITEST_COMPATIBILITY_ANSWER).not.toMatch(pattern);
  });

  // A guard that cannot match the phrasing it forbids is worse than none: it
  // reads as coverage. `100%` ended in a non-word character, so a trailing
  // \b required a word character after the percent sign and `100% compatible`
  // slipped through; the performance rule only knew one verb.
  test("the forbidden-claim guard matches the phrasings it exists to stop", () => {
    const forbidden = [
      "100% compatible with Vitest.",
      "100%-compatible today.",
      "It is 100 % compatible.",
      "The runner is exactly compatible with Vitest.",
      "The runner is exactly compatible.",
      "It is fully compatible with Vitest.",
      "A complete drop-in for Vitest.",
      "It is faster than Vitest.",
      "It is much faster than Vitest on every suite.",
      "It outperforms Vitest.",
      "The runner beats Vitest on wall-clock.",
      "It outpaces Vitest.",
      "Runs quicker than Vitest.",
    ];

    for (const claim of forbidden)
      expect(
        FORBIDDEN_CLAIM_PATTERNS.some((pattern) => pattern.test(claim)),
      ).toBe(true);

    // The guard must not fire on the copy the answer is allowed to make.
    const allowed = [
      "Vitest is the semantics oracle for this runner.",
      "Compatibility is a direction, not a finished claim.",
      "About 90 tests exercise the matchers.",
    ];

    for (const claim of allowed)
      expect(
        FORBIDDEN_CLAIM_PATTERNS.some((pattern) => pattern.test(claim)),
      ).toBe(false);
  });

  test("answers TypeScript and JSX with the source forms that run", () => {
    expectConcepts(TYPESCRIPT_JSX_ANSWER, [
      /\.js, \.jsx, \.ts, \.tsx, \.mjs and \.mts/,
      /types-as-comments/i,
      /createElement/,
      /Namespaces run as the code tsc emits/,
      /does not type-check/i,
    ]);
  });

  test("states that Delphi support is planned, not shipped", () => {
    expectConcepts(COMPILER_SUPPORT_ANSWER, [
      /builds every shipped binary/i,
      /Delphi support is planned for a later release/i,
      /FreePascal only today/i,
    ]);
    expectConcepts(NATIVE_PLATFORM_DESCRIPTION, [
      /FreePascal builds them/i,
      /Delphi support is planned for a later release/i,
    ]);
    expect(NATIVE_PLATFORM_DESCRIPTION).not.toMatch(/Delphi 12/);
  });

  test("rejects compressed claims and historical pass rates", () => {
    const canonicalCopy = POSITIONING_FAQS.map(
      ({ question, answer }) => `${question}\n${answer}`,
    ).join("\n");

    expect(canonicalCopy).not.toContain("code you didn't write");
    expect(canonicalCopy).not.toContain("Arrow functions only");
    expect(canonicalCopy).not.toContain("No traditional loops");
    expect(canonicalCopy).not.toContain("parsed and discarded");
    expect(canonicalCopy).not.toContain("there is no separate type-checker");
    // No trailing \b: `%` is not a word character, so requiring a boundary
    // after it means the pattern only matches a percentage glued to a word.
    expect(canonicalCopy).not.toMatch(/\b\d{2,3}(?:\.\d+)?\s*%/);
  });

  test("structured data reuses the visible positioning FAQ", () => {
    const [software, faq] = buildHomeStructuredData("https://example.test");

    expect(software).toMatchObject({
      "@type": "SoftwareApplication",
      name: "GocciaScript",
      url: "https://example.test/",
    });
    expect(faq).toMatchObject({
      "@type": "FAQPage",
    });
    expect(faq.mainEntity).toHaveLength(POSITIONING_FAQS.length);
    expect(faq.mainEntity).toContainEqual(
      expect.objectContaining({
        name: ECMASCRIPT_SCOPE_QUESTION,
      }),
    );
  });

  test("machine-facing summaries reuse the canonical distinctions", () => {
    const origin = "https://example.test";

    for (const output of [
      buildLlmsTxt(origin),
      buildGocciaApiSkillMd(origin),
    ]) {
      expect(output).toContain(GOCCIASCRIPT_SUMMARY);
      expect(output).toContain(ECMASCRIPT_SCOPE_ANSWER);
      expect(output).toContain(TYPE_ANNOTATIONS_ANSWER);
      expect(output).toContain(NODE_COMPATIBILITY_ANSWER);
      expect(output).toContain(VITEST_COMPATIBILITY_ANSWER);
      expect(output).toContain(COMPILER_SUPPORT_ANSWER);
      expect(output).toContain(
        `- Production readiness: ${PRODUCTION_READY_ANSWER}`,
      );
      const distinctions = output.slice(
        output.indexOf("## Important distinctions"),
      );
      expect(distinctions).toMatch(/## Important distinctions\s+- Purpose:/);
      expect(distinctions).toContain(
        "- Purpose: GocciaScript is an ECMAScript engine for embedding",
      );
      expect(distinctions).toContain(
        "a reference host for code that AI agents generate",
      );
      expect(distinctions).toContain(
        "- Evidence: test262 on every pull request that changes the engine",
      );
      expect(distinctions).toContain("weekly GC stress");
      expect(distinctions).toContain(
        "Shotcup's hosted sandboxes (shotcup.dev)",
      );
    }
  });
});
