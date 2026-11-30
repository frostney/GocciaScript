// .cjs names CommonJS, which GocciaScript does not load as module code. A
// package's .cjs file is refused by the node_modules resolver with its package
// name; any other imported .cjs file is refused with its specifier. Either way
// the failure is a catchable resolution error, never a SyntaxError and never a
// run of the file. A text or bytes import runs nothing and still loads it.
const messageOf = async (specifier) => {
  try {
    await import(specifier);
    return "";
  } catch (error) {
    return `${error.constructor.name}: ${error.message}`;
  }
};

describe("an imported .cjs file", () => {
  test("holding ES module syntax is refused by its specifier", async () => {
    expect(await messageOf("./helpers/module-syntax.cjs")).toBe(
      'Error: Module "./helpers/module-syntax.cjs" is a CommonJS file; GocciaScript loads only ES modules',
    );
    expect(globalThis.__cjsModuleSyntaxLoaded).toBe(undefined);
  });

  test("imported only for its side effect is refused and never runs", async () => {
    expect(await messageOf("./helpers/side-effect.cjs")).toBe(
      'Error: Module "./helpers/side-effect.cjs" is a CommonJS file; GocciaScript loads only ES modules',
    );
    expect(globalThis.__cjsSideEffectLoaded).toBe(undefined);
  });

  test("is refused through an absolute specifier", async () => {
    // a file URL's path, decoded, without the "/" a Windows drive letter follows
    const absolute = decodeURIComponent(
      new URL("./helpers/side-effect.cjs", import.meta.url).pathname,
    ).replace(/^\/([A-Za-z]:)/, "$1");
    const message = await messageOf(absolute);
    expect(message.endsWith("is a CommonJS file; GocciaScript loads only ES modules")).toBe(true);
    expect(globalThis.__cjsSideEffectLoaded).toBe(undefined);
  });

  test("still loads as text or bytes, which runs nothing", async () => {
    const text = await import("./helpers/side-effect.cjs", { with: { type: "text" } });
    expect(text.default.includes("__cjsSideEffectLoaded")).toBe(true);
    const bytes = await import("./helpers/side-effect.cjs", { with: { type: "bytes" } });
    expect(bytes.default.byteLength).toBe(text.default.length);
    expect(globalThis.__cjsSideEffectLoaded).toBe(undefined);
  });

  test("is refused the same way on every attempt", async () => {
    const first = await messageOf("./helpers/module-syntax.cjs");
    expect(await messageOf("./helpers/module-syntax.cjs")).toBe(first);
  });
});
