// A data module that fails to load rejects with a message naming the
// specifier as the import wrote it. The expanded host path stays host-side
// (ADR 0108), so nothing else in the message may look like a filesystem path.

const importFailure = async (specifier, options) => {
  try {
    await import(specifier, options);
  } catch (e) {
    return e;
  }
  return undefined;
};

const importFailureMessage = async (specifier, options) =>
  (await importFailure(specifier, options))?.message;

// Every fixture keeps path separators out of its own parse-error text, so any
// separator left once the quoted specifier is removed came from a host path.
const expectSpecifierOnly = (message, prefix, specifier) => {
  expect(message.indexOf(`${prefix} "${specifier}"`)).toBe(0);
  const detail = message.replace(`"${specifier}"`, "");
  expect(detail.includes("/")).toBe(false);
  expect(detail.includes("\\")).toBe(false);
};

describe("data module load failures", () => {
  test("TOML parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-toml-module.toml";
    expectSpecifierOnly(await importFailureMessage(specifier),
      "Failed to parse TOML module", specifier);
  });

  test("YAML parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-yaml-module.yaml";
    expectSpecifierOnly(await importFailureMessage(specifier),
      "Failed to parse YAML module", specifier);
  });

  test("YAML module without a document names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/empty-yaml-module.yaml";
    expectSpecifierOnly(await importFailureMessage(specifier),
      "YAML module", specifier);
  });

  test("JSON5 parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-json5-module.json5";
    expectSpecifierOnly(await importFailureMessage(specifier),
      "Failed to parse JSON5 module", specifier);
  });

  test("a file name that holds '=' is named by its specifier too, the first one it was imported by", async () => {
    const first = "../../../fixtures/modules/malformed=json5=module.json5";
    expectSpecifierOnly(await importFailureMessage(first),
      "Failed to parse JSON5 module", first);
    expectSpecifierOnly(await importFailureMessage("../../../fixtures/../fixtures/modules/malformed=json5=module.json5"),
      "Failed to parse JSON5 module", first);
  });

  test("JSON5 parse failure counts CR line ends in its message without position properties", async () => {
    const specifier = "../../../fixtures/modules/malformed-json5-cr.json5";
    const error = await importFailure(specifier);
    expect(error instanceof SyntaxError).toBe(true);
    expectSpecifierOnly(error.message, "Failed to parse JSON5 module", specifier);
    expect(error.message.endsWith("JSON5: invalid character '}' at 3:1")).toBe(true);
    expect(error.lineNumber).toBeUndefined();
    expect(error.columnNumber).toBeUndefined();
  });

  test("JSON5 parse failure names a character outside the BMP whole", async () => {
    const specifier = "../../../fixtures/modules/astral-json5-module.json5";
    const message = await importFailureMessage(specifier);
    expectSpecifierOnly(message, "Failed to parse JSON5 module", specifier);
    expect(message.slice(message.indexOf("JSON5: "))).toBe("JSON5: invalid character '\u{1F600}' at 1:2");
  });

  test("JSONC parse failure counts CR line ends in its message without position properties", async () => {
    const specifier = "../../../fixtures/modules/malformed-jsonc-cr.jsonc";
    const error = await importFailure(specifier);
    expect(error instanceof SyntaxError).toBe(true);
    expectSpecifierOnly(error.message, "Failed to parse JSON5 module", specifier);
    expect(error.message.endsWith("JSON5: invalid character '}' at 3:1")).toBe(true);
    expect(error.lineNumber).toBeUndefined();
    expect(error.columnNumber).toBeUndefined();
  });

  test("CSV parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-csv-module.csv";
    expectSpecifierOnly(await importFailureMessage(specifier),
      "Failed to parse CSV module", specifier);
  });

  test("typed JSON parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-json-module.json";
    const error = await importFailure(specifier, { with: { type: "json" } });
    // ES2026 §16.2.1.8.2 ParseJSONModule: the SyntaxError JSON.parse throws
    expect(error instanceof SyntaxError).toBe(true);
    expectSpecifierOnly(error.message, "Failed to parse JSON module", specifier);
  });

  test("typed JSON parse failure of a static import names its specifier", async () => {
    // the fixture imports a malformed file statically, with type json
    const error = await importFailure("../../../fixtures/modules/static-typed-malformed-json-import.js");
    expect(error instanceof SyntaxError).toBe(true);
    expectSpecifierOnly(error.message, "Failed to parse JSON module", "./malformed-typed-json-module.json");
  });

  test("JSONL parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-jsonl-module.jsonl";
    expectSpecifierOnly(await importFailureMessage(specifier),
      "Failed to parse JSONL module", specifier);
  });
});
