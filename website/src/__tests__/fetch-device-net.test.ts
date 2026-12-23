import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import {
  isPrivateAddress,
  netVerdict,
  parseIPAddress,
  parseNetScope,
} from "../../../scripts/lib/fetch-device-net.mjs";

/** One capability layer allowing `allow` and denying `deny`. */
const layer = (allow: string[], deny: string[] = []) => ({
  allowAll: false,
  allow,
  denyAll: false,
  deny,
});

describe("the Node fetch device's net rules (Goccia.Capabilities)", () => {
  test("a host allow reaches a public address, and a private one only once it is named", () => {
    const rules = [layer(["api.example.com"])];
    expect(netVerdict(rules, "api.example.com", 443)).toBe("allowed");
    expect(netVerdict(rules, "api.example.com", 443, "93.184.216.34")).toBe(
      "allowed",
    );
    expect(netVerdict(rules, "api.example.com", 443, "10.1.2.3")).toBe(
      "privateNotNamed",
    );
    expect(
      netVerdict(
        [layer(["api.example.com", "10.0.0.0/8"])],
        "api.example.com",
        443,
        "10.1.2.3",
      ),
    ).toBe("allowed");
    expect(
      netVerdict(
        [layer(["api.example.com", "private"])],
        "api.example.com",
        443,
        "10.1.2.3",
      ),
    ).toBe("allowed");
    expect(netVerdict(rules, "other.example.com", 443)).toBe("notAllowed");
  });

  test("an address scope names the address, not a name that resolves to it", () => {
    const rules = [layer(["127.0.0.1:8080"])];
    expect(netVerdict(rules, "127.0.0.1", 8080)).toBe("allowed");
    expect(netVerdict(rules, "127.0.0.1", 8081)).toBe("notAllowed");
    expect(netVerdict(rules, "localhost", 8080)).toBe("notAllowed");
    expect(netVerdict(rules, "::ffff:127.0.0.1", 8080)).toBe("allowed");
  });

  test("private alone passes a name provisionally and judges the address it resolved to", () => {
    const rules = [layer(["private"])];
    expect(netVerdict(rules, "localhost", 80)).toBe("allowed");
    expect(netVerdict(rules, "localhost", 80, "127.0.0.1")).toBe("allowed");
    expect(netVerdict(rules, "example.com", 80, "93.184.216.34")).toBe(
      "notAllowed",
    );
  });

  test("wildcards, ports and IPv6 literals", () => {
    expect(netVerdict([layer(["*.example.com"])], "a.example.com", 443)).toBe(
      "allowed",
    );
    expect(netVerdict([layer(["*.example.com"])], "example.com", 443)).toBe(
      "notAllowed",
    );
    expect(
      netVerdict([layer(["files.example.com:8443"])], "files.example.com", 443),
    ).toBe("notAllowed");
    expect(netVerdict([layer(["[::1]:8080"])], "[::1]", 8080)).toBe("allowed");
    expect(netVerdict([layer(["[::1]:8080"])], "::1", 8081)).toBe("notAllowed");
  });

  test("a deny wins, on the name or on the address it resolved to, NAT64 and 6to4 included", () => {
    expect(
      netVerdict(
        [layer(["*.example.com"], ["bad.example.com"])],
        "bad.example.com",
        443,
      ),
    ).toBe("denied");
    const rules = [layer(["api.example.com", "private"], ["10.0.0.0/8"])];
    expect(netVerdict(rules, "api.example.com", 443, "10.9.9.9")).toBe(
      "denied",
    );
    expect(netVerdict(rules, "api.example.com", 443, "64:ff9b::a09:909")).toBe(
      "denied",
    );
    expect(netVerdict(rules, "api.example.com", 443, "2002:a09:909::1")).toBe(
      "denied",
    );
    expect(
      netVerdict(
        [layer(["api.example.com"], ["private"])],
        "api.example.com",
        443,
        "127.0.0.1",
      ),
    ).toBe("denied");
    expect(
      netVerdict(
        [{ allowAll: true, allow: [], denyAll: true, deny: [] }],
        "a.example",
        80,
      ),
    ).toBe("denied");
  });

  test("every layer must allow the destination", () => {
    const rules = [layer(["*.example.com"]), layer(["api.example.com"])];
    expect(netVerdict(rules, "api.example.com", 443)).toBe("allowed");
    expect(netVerdict(rules, "www.example.com", 443)).toBe("notAllowed");
    expect(netVerdict([], "api.example.com", 443)).toBe("notAllowed");
  });

  test("an address that does not parse is refused", () => {
    expect(netVerdict([layer(["private"])], "localhost", 80, "nonsense")).toBe(
      "notAllowed",
    );
  });

  test("addresses are classified as the engine classifies them", () => {
    const priv = (text: string) =>
      isPrivateAddress(
        parseIPAddress(text) as NonNullable<ReturnType<typeof parseIPAddress>>,
      );
    for (const address of [
      "10.0.0.1",
      "127.0.0.1",
      "172.16.0.1",
      "192.168.1.1",
      "169.254.0.1",
      "100.64.0.1",
      "224.0.0.1",
      "::1",
      "fe80::1",
      "fc00::1",
      "2001:db8::1",
      "64:ff9b::7f00:1",
    ]) {
      expect(priv(address)).toBe(true);
    }
    for (const address of [
      "93.184.216.34",
      "2606:4700::1",
      "64:ff9b::808:808",
    ]) {
      expect(priv(address)).toBe(false);
    }
    expect(parseIPAddress("1.2.3")).toBeNull();
    expect(parseIPAddress("1::2::3")).toBeNull();
    expect(parseNetScope("10.0.0.0/33")).toBeNull();
    expect(parseNetScope("::ffff:10.0.0.0/104")).toEqual({
      kind: "cidr",
      address: { family: 4, bytes: [10, 0, 0, 0] },
      prefix: 8,
      port: 0,
    });
  });
});

describe("the verdicts shared with the engine's tests", () => {
  const list = (text: string) => (text === "-" ? [] : text.split(","));
  const vectors = readFileSync(
    path.join(
      import.meta.dir,
      "../../../scripts/lib/net-capability-vectors.tsv",
    ),
    "utf8",
  )
    .split("\n")
    .filter((line) => line !== "" && !line.startsWith("#"));

  test("are there to check", () => {
    expect(vectors.length).toBeGreaterThan(20);
  });

  for (const line of vectors) {
    const [allow, deny, narrow, host, port, address, methodText, verdict] =
      line.split("\t");
    const method = methodText === "-" ? undefined : methodText;
    test(line.replaceAll("\t", " | "), () => {
      const layers = [
        allow === "(all)"
          ? { ...layer([], list(deny)), allowAll: true }
          : layer(list(allow), list(deny)),
      ];
      if (narrow !== "-") layers.push(layer(list(narrow)));
      if (allow === "-" && deny === "-") layers.length = 0;
      const result =
        address === "-"
          ? netVerdict(layers, host, Number(port), undefined, method)
          : netVerdict(layers, host, Number(port), address, method) ===
              "allowed"
            ? "allowed"
            : "refused";
      expect(result).toBe(verdict);
    });
  }
});

describe("a deny scope the port cannot read", () => {
  test("denies every destination rather than none", () => {
    expect(
      netVerdict(
        [layer(["127.0.0.1", "localhost"], ["localhost:0xaead"])],
        "elsewhere.example",
        80,
      ),
    ).toBe("denied");
  });
});

describe("method-scoped net rules", () => {
  test("parseNetScope reads canonical method prefixes", () => {
    const parsed = parseNetScope("GET+HEAD api.example.com:8443");
    expect(parsed).not.toBeNull();
    expect(parsed?.kind).toBe("host");
    if (parsed && parsed.kind === "host") {
      expect(parsed.host).toBe("api.example.com");
      expect(parsed.port).toBe(8443);
      expect(parsed.methods ? [...parsed.methods].sort() : []).toEqual([
        "GET",
        "HEAD",
      ]);
    }
  });

  test("parseNetScope rejects malformed method prefixes", () => {
    expect(parseNetScope("OPTIONS api.example.com")).toBeNull();
    expect(parseNetScope("GET+GET api.example.com")).toBeNull();
    expect(parseNetScope("PUT+PUT api.example.com")).toBeNull();
    expect(parseNetScope("DELETE+delete api.example.com")).toBeNull();
    expect(parseNetScope("GET+ api.example.com")).toBeNull();
    expect(parseNetScope("POST bad host")).toBeNull();
  });

  test("method-scoped allow filters requests by HTTP method", () => {
    const readOnly = [layer(["GET+HEAD api.example.com"])];
    expect(netVerdict(readOnly, "api.example.com", 443)).toBe("allowed");
    expect(netVerdict(readOnly, "api.example.com", 443, undefined, "GET")).toBe(
      "allowed",
    );
    expect(
      netVerdict(readOnly, "api.example.com", 443, undefined, "HEAD"),
    ).toBe("allowed");
    expect(
      netVerdict(readOnly, "api.example.com", 443, undefined, "POST"),
    ).toBe("notAllowed");
  });

  test("PUT, PATCH and DELETE are methods of their own, and a deny of every method refuses the host", () => {
    const writes = [layer(["PUT+DELETE api.example.com"])];
    const verdictOf = (rules: typeof writes, method?: string) =>
      netVerdict(rules, "api.example.com", 443, undefined, method);
    expect(verdictOf(writes, "PUT")).toBe("allowed");
    expect(verdictOf(writes, "DELETE")).toBe("allowed");
    expect(verdictOf(writes, "PATCH")).toBe("notAllowed");
    expect(verdictOf(writes, "GET")).toBe("notAllowed");
    const some = "GET+HEAD+POST";
    const host = ["api.example.com"];
    expect(verdictOf([layer(host, [`${some} api.example.com`])])).toBe(
      "allowed",
    );
    expect(
      verdictOf([layer(host, [`${some}+PUT+PATCH+DELETE api.example.com`])]),
    ).toBe("denied");
  });

  test("method-scoped deny blocks only the denied HTTP method", () => {
    const denyPost = [layer(["api.example.com"], ["POST api.example.com"])];
    expect(netVerdict(denyPost, "api.example.com", 443)).toBe("allowed");
    expect(netVerdict(denyPost, "api.example.com", 443, undefined, "GET")).toBe(
      "allowed",
    );
    expect(
      netVerdict(denyPost, "api.example.com", 443, undefined, "POST"),
    ).toBe("denied");
  });

  test("narrowing with a method-scoped child layer removes disallowed methods", () => {
    const narrowed = [
      layer(["api.example.com"]),
      layer(["GET+HEAD api.example.com"]),
    ];
    expect(netVerdict(narrowed, "api.example.com", 443, undefined, "GET")).toBe(
      "allowed",
    );
    expect(
      netVerdict(narrowed, "api.example.com", 443, undefined, "POST"),
    ).toBe("notAllowed");
  });

  test("method-scoped private grant restricts private addresses by HTTP method", () => {
    const privateGet = [
      layer(["GET+HEAD api.example.com", "GET+HEAD private"]),
    ];
    expect(
      netVerdict(privateGet, "api.example.com", 443, "10.0.0.5", "GET"),
    ).toBe("allowed");
    expect(
      netVerdict(privateGet, "api.example.com", 443, "10.0.0.5", "POST"),
    ).toBe("notAllowed");
  });
});
