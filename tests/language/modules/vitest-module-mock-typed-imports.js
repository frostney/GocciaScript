/*---
description: >
  An import with a type attribute of a mocked module gets the exports of the
  mock's factory, as an import without one does, not the factory's code read
  as JSON, text or bytes.
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

import config, { name } from "./helpers/config.json" with { type: "json" };
import * as untyped from "./helpers/config.json";
import note from "./helpers/note.txt" with { type: "text" };
import bytes from "./helpers/crlf-note.txt" with { type: "bytes" };
import legacy from "./helpers/side-effect.cjs" with { type: "text" };
import real from "./helpers/simple-values.json" with { type: "json" };

vi.mock("./helpers/config.json", () => ({ default: { mocked: true }, name: "mocked name" }));
vi.mock("./helpers/note.txt", () => ({ default: 5 }));
vi.mock("./helpers/crlf-note.txt", () => ({ default: "mocked bytes" }));
vi.mock("./helpers/side-effect.cjs", () => ({ default: "mocked .cjs" }));

vi.mock("./helpers/simple-values.json", () => ({ default: "not applied" }));
vi.unmock("./helpers/simple-values.json");

describe("an import with a type of a mocked module", () => {
  test("json gets the factory's default and named exports", () => {
    expect(config).toEqual({ mocked: true });
    expect(name).toBe("mocked name");
  });

  test("text and bytes get the factory's default export", () => {
    expect(note).toBe(5);
    expect(bytes).toBe("mocked bytes");
    expect(legacy).toBe("mocked .cjs");
  });

  test("is one module with an import that has no type, or another one", async () => {
    expect(await import("./helpers/config.json", { with: { type: "json" } })).toBe(untyped);
    expect(await import("./helpers/config.json", { with: { type: "text" } })).toBe(untyped);
  });

  test("still refuses a type that does not exist", async () => {
    const error = await import("./helpers/config.json", { with: { type: "css" } }).catch((e) => e);
    expect(`${error.name}: ${error.message}`).toBe("TypeError: Unsupported module type 'css'");
  });

  test("after vi.unmock reads the file as its type", () => {
    expect(real.count).toBe(42);
  });
});
