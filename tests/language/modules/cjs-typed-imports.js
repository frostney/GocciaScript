// An import of a .cjs file is refused as CommonJS (ADR 0223), except one with a
// type that runs nothing: text and bytes read the file and never evaluate it.
// This is the static form; cjs-import-refusals.js has import().
import text from "./helpers/module-syntax.cjs" with { type: "text" };
import bytes from "./helpers/module-syntax.cjs" with { type: "bytes" };
import * as textNamespace from "./helpers/side-effect.cjs" with { type: "text" };
import * as bytesNamespace from "./helpers/side-effect.cjs" with { type: "bytes" };

describe("a static typed import of a .cjs file", () => {
  test("type text gives the file's text", () => {
    expect(typeof text).toBe("string");
    expect(text.includes("export const value = 1;")).toBe(true);
    expect(textNamespace.default.includes("globalThis.__cjsSideEffectLoaded = true;")).toBe(true);
  });

  test("type bytes gives the file's bytes", () => {
    expect(bytes instanceof Uint8Array).toBe(true);
    expect(bytes.byteLength).toBe(text.length);
    expect(String.fromCharCode(...bytes)).toBe(text);
    expect(bytesNamespace.default.byteLength).toBe(textNamespace.default.length);
  });

  test("runs neither file", () => {
    expect(globalThis.__cjsModuleSyntaxLoaded).toBe(undefined);
    expect(globalThis.__cjsSideEffectLoaded).toBe(undefined);
  });

  test("is the module import() of the same type gets", async () => {
    const dynamicText = await import("./helpers/module-syntax.cjs", { with: { type: "text" } });
    const dynamicBytes = await import("./helpers/module-syntax.cjs", { with: { type: "bytes" } });
    expect(dynamicText.default).toBe(text);
    expect(dynamicBytes.default).toBe(bytes);
  });

  test("leaves an untyped import of the same file refused", async () => {
    let message = "";
    try {
      await import("./helpers/module-syntax.cjs");
    } catch (error) {
      message = error.message;
    }
    expect(message).toBe(
      'Module "./helpers/module-syntax.cjs" is a CommonJS file; GocciaScript loads only ES modules',
    );
  });
});
