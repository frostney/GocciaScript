/*---
description: >
  A module specifier is resolved as written, whatever characters it holds (#3116): U+0001 to U+001F, U+007F, U+2028
  and a lone surrogate are part of the name, so no such file is found and the error names the specifier as written.
  The text after U+0001 never becomes the import's type; a type comes only from an import attribute.
features: [modules, dynamic-import, import-defer, import-attributes, json-modules, import-text, import-bytes]
---*/

const CHARACTERS = [
  ...Array.from({ length: 0x1f }, (_, i) => String.fromCharCode(i + 1)),
  "\x7f",
  "\u2028",
  "\ud800",
];

// [file in ./helpers, attribute type or undefined]
const TARGETS = [
  ["math-utils.js", undefined],
  ["note.txt", "text"],
  ["config.json", "json"],
  ["asset.bin", "bytes"],
];

const caughtBy = async (load) => {
  try {
    await load();
  } catch (e) {
    return e;
  }
  return null;
};

// The specifier leads each line, so a failure names the case.
const outcome = (specifier, caught) =>
  `${JSON.stringify(specifier)}: ${caught instanceof Error ? `${caught.name}: ${caught.message}` : String(caught)}`;

const notFound = (specifier) => `${JSON.stringify(specifier)}: Error: Module not found: "${specifier}"`;

// A specifier that does not start with "./", "../" or "/" is bare, and fails as one, named as written.
const bareMessage = (specifier) =>
  `Cannot resolve bare module specifier "${specifier}". Imports must start with "./" or "../"`;

describe("a specifier with a control character", () => {
  test("import() looks for the whole name, untyped and with each type", async () => {
    for (const ch of CHARACTERS) {
      for (const [file, type] of TARGETS) {
        for (const specifier of [`./helpers/${file}${ch}`, `./helpers/${file}${ch}${type ?? "json"}`]) {
          const caught = await caughtBy(() =>
            type === undefined ? import(specifier) : import(specifier, { with: { type } }),
          );
          expect(outcome(specifier, caught)).toBe(notFound(specifier));
        }
      }
    }
  });

  test("import.defer() looks for the whole name", async () => {
    for (const ch of CHARACTERS) {
      const specifier = `./helpers/math-utils.js${ch}text`;
      expect(outcome(specifier, await caughtBy(() => import.defer(specifier)))).toBe(notFound(specifier));
    }
  });

  test("the text after U+0001 is not the import's type", async () => {
    for (const type of ["text", "json", "bytes"]) {
      const specifier = `./helpers/note.txt\x01${type}`;
      expect(outcome(specifier, await caughtBy(() => import(specifier)))).toBe(notFound(specifier));
    }
    const typed = "./helpers/config.json\x01text";
    expect(outcome(typed, await caughtBy(() => import(typed, { with: { type: "json" } })))).toBe(notFound(typed));
  });

  test("a specifier in the form of a typed request's key is a name like any other", async () => {
    for (const specifier of ["4\x01text./helpers/note.txt", "0\x01./helpers/math-utils.js", "\x01./helpers/note.txt"]) {
      expect(outcome(specifier, await caughtBy(() => import(specifier)))).toBe(
        `${JSON.stringify(specifier)}: Error: ${bareMessage(specifier)}`,
      );
    }
  });

  test("a static import looks for the whole name, with and without a type", async () => {
    for (const [helper, specifier] of [
      ["./helpers/control-static-untyped.js", "./note.txt\x01text"],
      ["./helpers/control-static-text.js", "./note.txt\x01json"],
      ["./helpers/control-static-defer.js", "./math-utils.js\x01json"],
      ["./helpers/control-static-json.js", "./config.json\x01json"],
      ["./helpers/control-static-bytes.js", "./asset.bin\x01bytes"],
      ["./helpers/control-static-surrogate.js", "./math-utils.js\ud800"],
    ]) {
      const caught = await caughtBy(() => import(helper));
      expect(`${helper}: ${caught instanceof Error ? caught.message : String(caught)}`).toBe(
        `${helper}: Module not found: "${specifier}"`,
      );
    }
    const keyForm = await caughtBy(() => import("./helpers/control-static-key-form.js"));
    expect(keyForm.message).toBe(bareMessage("4\x01text./note.txt"));
  });

  test("a type that holds U+0001 is refused whole", async () => {
    const dynamic = await caughtBy(() => import("./helpers/config.json", { with: { type: "json\x01text" } }));
    expect(dynamic).toBeInstanceOf(TypeError);
    expect(dynamic.message).toBe("Unsupported module type 'json\x01text'");
    const fromStatic = await caughtBy(() => import("./helpers/control-static-type.js"));
    expect(fromStatic).toBeInstanceOf(TypeError);
    expect(fromStatic.message).toBe("Unsupported module type 'json\x01text'");
  });

  test("the same file still loads with each type when the specifier holds none of them", async () => {
    // A text import keeps the file's line breaks, and a Windows checkout writes this one with CRLF.
    const text = (await import("./helpers/note.txt", { with: { type: "text" } })).default;
    expect(text.replaceAll("\r\n", "\n")).toBe("Caf\u00e9 asset\nSecond line\n");
    expect(typeof (await import("./helpers/config.json", { with: { type: "json" } })).default).toBe("object");
    expect((await import("./helpers/asset.bin", { with: { type: "bytes" } })).default).toBeInstanceOf(Uint8Array);
  });
});
