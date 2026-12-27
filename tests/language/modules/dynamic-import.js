import { add, multiply, PI } from "./helpers/math-utils.js";
import { loadDep } from "./helpers/dynamic-import-caller.js";

describe("dynamic import()", () => {
  test("returns a promise that resolves to the module namespace", async () => {
    const mod = await import("./helpers/math-utils.js");
    expect(mod.add(2, 3)).toBe(5);
    expect(mod.multiply(3, 4)).toBe(12);
    expect(mod.PI).toBe(3.14159);
  });

  test("works with .then()", async () => {
    let result = 0;
    await import("./helpers/math-utils.js").then((mod) => {
      result = mod.add(10, 20);
    });
    expect(result).toBe(30);
  });

  test("supports expression specifier", async () => {
    const path = "./helpers/math-utils.js";
    const mod = await import(path);
    expect(mod.add(1, 2)).toBe(3);
  });

  test("supports template literal specifier", async () => {
    const dir = "./helpers";
    const mod = await import(`${dir}/math-utils.js`);
    expect(mod.multiply(5, 6)).toBe(30);
  });

  test("accepts trailing commas and import options", async () => {
    let optionsEvaluated = false;
    const mod = await import("./helpers/math-utils.js", { with: {}, seen: (optionsEvaluated = true) },);
    expect(optionsEvaluated).toBe(true);
    expect(mod.add(3, 4)).toBe(7);
  });

  test("rejects unsupported import attribute type", async () => {
    let caught = false;
    try {
      await import("./helpers/math-utils.js", { with: { type: "javascript" } });
    } catch (e) {
      caught = true;
    }
    expect(caught).toBe(true);
  });

  test("rejects unsupported dynamic import attribute keys", async () => {
    let caught = false;
    try {
      await import("./helpers/math-utils.js", { with: { unsupported: "x" } });
    } catch (e) {
      caught = true;
    }
    expect(caught).toBe(true);
  });

  test("source and deferred import options validate import attributes", async () => {
    let sourceError;
    try {
      await import.source("./helpers/math-utils.js", { with: { type: "javascript" } });
    } catch (e) {
      sourceError = e;
    }
    expect(sourceError instanceof TypeError).toBe(true);

    let deferError;
    try {
      await import.defer("./helpers/math-utils.js", { with: { type: "javascript" } });
    } catch (e) {
      deferError = e;
    }
    expect(deferError instanceof TypeError).toBe(true);
  });

  test("rejects unsupported static import attribute keys", async () => {
    let caught = false;
    try {
      await import("../../../fixtures/modules/static-unsupported-attribute.js");
    } catch (e) {
      caught = true;
    }
    expect(caught).toBe(true);
  });

  test("ignores symbol and non-enumerable import attribute keys", async () => {
    const key = Symbol("attribute");
    const options = {
      with: new Proxy({}, {
        ownKeys: () => [key, "hidden", "missing"],
        get() {
          throw new Error("attribute getter should not run");
        },
        getOwnPropertyDescriptor(target, name) {
          if (name === "hidden") {
            return { configurable: true, enumerable: false };
          }
          return undefined;
        },
      }),
    };
    const mod = await import("./helpers/math-utils.js", options);
    expect(mod.add(1, 1)).toBe(2);
  });

  test("accepts source and defer import call forms", async () => {
    const sourcePromise = import.source("./helpers/math-utils.js");
    const deferPromise = import.defer("./helpers/math-utils.js");
    expect(typeof sourcePromise.then).toBe("function");
    expect(typeof deferPromise.then).toBe("function");
    expect(sourcePromise.constructor).toBe(Promise);
    expect(deferPromise.constructor).toBe(Promise);
    let sourceRejected = false;
    try {
      await sourcePromise;
    } catch (e) {
      sourceRejected = e instanceof SyntaxError;
    }
    expect(sourceRejected).toBe(true);
  });

  test("source import rejects JavaScript modules by default", async () => {
    globalThis.__gocciaSourceDynamicImportEvaluated = false;
    let caught = false;
    try {
      await import.source("./helpers/source-dynamic-import-side-effect.js");
    } catch (e) {
      caught = e instanceof SyntaxError;
    }
    expect(caught).toBe(true);
    expect(globalThis.__gocciaSourceDynamicImportEvaluated).toBe(false);
  });

  test("static source imports reject JavaScript modules by default", async () => {
    let caught = false;
    try {
      await import("../../../fixtures/modules/static-source-import.js");
    } catch (e) {
      caught = e instanceof SyntaxError;
    }
    expect(caught).toBe(true);
  });

  test("deferred import evaluates the module when the namespace is observed", async () => {
    globalThis.__gocciaDeferredDynamicImportEvaluated = false;
    const mod = await import.defer("./helpers/deferred-dynamic-import-side-effect.js");
    expect(globalThis.__gocciaDeferredDynamicImportEvaluated).toBe(false);
    expect(mod.value).toBe(17);
    expect(globalThis.__gocciaDeferredDynamicImportEvaluated).toBe(true);
  });

  test("deferred import rejects when the module cannot be resolved", async () => {
    let caught = false;
    try {
      await import.defer("./helpers/nonexistent.js");
    } catch (e) {
      caught = true;
    }
    expect(caught).toBe(true);
  });

  test("rejects for non-existent module", async () => {
    let caught = false;
    try {
      await import("./helpers/nonexistent.js");
    } catch (e) {
      caught = true;
    }
    expect(caught).toBe(true);
  });

  test("rejection names the specifier as written and leaks no host path", async () => {
    let message;
    try {
      await import("./definitely-missing-probe.js");
    } catch (e) {
      message = e.message;
    }
    // The expanded host candidate stays host-side; script code only ever sees
    // the specifier it wrote itself.
    expect(message).toBe('Module not found: "./definitely-missing-probe.js"');
    expect(message.includes("/")).toBe(true);
    expect(message.replace('"./definitely-missing-probe.js"', "").includes("/")).toBe(false);
  });

  test("source import of a non-script module names the specifier, not the host path", async () => {
    // This rejection is raised before the --experimental-js-module-source gate,
    // so it is reachable without the flag — and must still name only the
    // specifier the import wrote.
    let message;
    try {
      await import.source("./helpers/config.json");
    } catch (e) {
      message = e.message;
    }
    expect(message).toBe('Module source is not available for "./helpers/config.json"');
  });

  test("JSON module parse failure names the specifier, not the host path", async () => {
    const specifier = "../../../fixtures/modules/malformed-json-module.json";
    let message;
    try {
      await import(specifier);
    } catch (e) {
      message = e.message;
    }
    expect(message.indexOf(`Failed to parse JSON module "${specifier}": `)).toBe(0);
    // Nothing beyond the specifier itself may look like a filesystem path,
    // on either separator convention. The fixture must keep path separators
    // out of its parse-error text (offending character and position) for
    // this assertion to stay meaningful.
    const detail = message.replace(`"${specifier}"`, "");
    expect(detail.includes("/")).toBe(false);
    expect(detail.includes("\\")).toBe(false);
  });

  test("works inside conditional", async () => {
    const shouldLoad = true;
    let result;
    if (shouldLoad) {
      const mod = await import("./helpers/math-utils.js");
      result = mod.PI;
    }
    expect(result).toBe(3.14159);
  });

  test("shares module cache with static imports", async () => {
    const mod = await import("./helpers/math-utils.js");
    expect(mod.add).toBe(add);
    expect(mod.multiply).toBe(multiply);
    expect(mod.PI).toBe(PI);
  });

  test("dynamically imports JSON modules", async () => {
    const config = await import("./helpers/config.json");
    expect(config.name).toBe("goccia-test");
  });

  test("works inside an arrow function", async () => {
    const loadAndAdd = async (a, b) => {
      const mod = await import("./helpers/math-utils.js");
      return mod.add(a, b);
    };
    const result = await loadAndAdd(7, 8);
    expect(result).toBe(15);
  });

  test("resolves relative to the defining module, not the caller", async () => {
    // loadDep is exported from helpers/dynamic-import-caller.js and calls
    // import("./dynamic-import-dep.js") — that path must resolve relative to
    // the helpers/ directory, not this test file's directory.
    const dep = await loadDep();
    expect(dep.SECRET).toBe(42);
  });

  test("rejects specifiers with an embedded NUL instead of loading the prefix", async () => {
    const cases = [
      ["./helpers/math-utils.js\0zzz", undefined],
      ["./helpers/math-utils.js\0", undefined],
      ["./helpers/note.txt\0zzz", { with: { type: "text" } }],
      ["./helpers/note.txt\0", { with: { type: "text" } }],
      ["./helpers/config.json\0zzz", { with: { type: "json" } }],
      ["./helpers/asset.bin\0zzz", { with: { type: "bytes" } }],
    ];
    for (const [specifier, options] of cases) {
      let caught = null;
      try {
        if (options) {
          await import(specifier, options);
        } else {
          await import(specifier);
        }
      } catch (e) {
        caught = e;
      }
      // The specifier leads each line, so a failure names the case.
      expect(`${JSON.stringify(specifier)}: ${caught instanceof Error ? caught.message : String(caught)}`).toBe(
        `${JSON.stringify(specifier)}: Module not found: "${specifier}"`,
      );
    }
  });

  test("rejects specifiers with an unpaired surrogate instead of loading the file named without it", async () => {
    // Guard for ADR 0360 and ADR 0372: helpers/math-utils.js, note.txt,
    // config.json and asset.bin exist, so a conversion that dropped the
    // surrogate would load another file than the one named
    const cases = [
      ["./helpers/math-utils.js\uD800", undefined],
      ["./helpers/math-\uD800utils.js", undefined],
      ["./helpers/\uDC00math-utils.js", undefined],
      ["./helpers\uD800/math-utils.js", undefined],
      ["./helpers/math-utils.js\uDC00\uD800", undefined],
      ["./helpers/no\uD800te.txt", { with: { type: "text" } }],
      ["./helpers/config\uDBFF.json", { with: { type: "json" } }],
      ["./helpers/asset.bin\uDFFF", { with: { type: "bytes" } }],
    ];
    for (const [specifier, options] of cases) {
      let caught = null;
      try {
        if (options) {
          await import(specifier, options);
        } else {
          await import(specifier);
        }
      } catch (e) {
        caught = e;
      }
      // The specifier leads each line, so a failure names the case.
      expect(`${JSON.stringify(specifier)}: ${caught instanceof Error ? caught.message : String(caught)}`).toBe(
        `${JSON.stringify(specifier)}: Module not found: "${specifier}"`,
      );
    }
  });

  test("a surrogate pair in a specifier is a character, not a malformed path", async () => {
    let caught = null;
    try {
      await import("./helpers/math-utils-\u{1F600}.js");
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof Error).toBe(true);
    expect(caught.message.startsWith('Module not found: "./helpers/math-utils-\u{1F600}.js"')).toBe(true);
  });

  test("import.defer rejects a specifier with an embedded NUL", async () => {
    let caught = null;
    try {
      await import.defer("./helpers/math-utils.js\0zzz");
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof Error).toBe(true);
    expect(caught.message).toBe('Module not found: "./helpers/math-utils.js\0zzz"');
  });
});
