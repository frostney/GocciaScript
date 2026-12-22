/*---
description: >
  Namespace imports expose a sealed module namespace object for JavaScript modules
  and structured-data modules.
features: [modules, namespace-imports]
---*/

import * as math from "./helpers/math-utils.js";
import * as mathAgain from "./helpers/math-utils.js";
import * as configJson from "./helpers/config.json";
import * as configJsonAgain from "./helpers/config.json";
import * as configJson5 from "./helpers/config.json5";
import * as configToml from "./helpers/config.toml";
import * as configYaml from "./helpers/config.yaml";

describe("namespace import", () => {
  test("creates a sealed null-prototype namespace for JavaScript modules", () => {
    expect(math.add(2, 3)).toBe(5);
    expect(math.multiply(4, 5)).toBe(20);
    expect(math.PI).toBe(3.14159);
    expect(Object.keys(math)).toEqual(["PI", "add", "multiply"]);
    expect(Object.getPrototypeOf(math)).toBeNull();
    expect(Object.isSealed(math)).toBe(true);
    expect(Object.isFrozen(math)).toBe(false);
  });

  test("reuses the same namespace object for repeated imports", () => {
    expect(mathAgain).toBe(math);
    expect(configJsonAgain).toBe(configJson);
  });

  test("namespace exports remain read-only", () => {
    expect(() => {
      math.PI = 0;
    }).toThrow(TypeError);
    expect(math.PI).toBe(3.14159);
  });

  test("an object that inherits from a namespace cannot be assigned through it", () => {
    // ES2026 §10.4.6.9 [[Set]] of a module namespace returns false for every key, also when an
    // inheriting object's assignment reaches it (§10.1.9.2 OrdinarySetWithOwnDescriptor step 1.b.i).
    const child = Object.create(math);
    expect(() => {
      child.PI = 0;
    }).toThrow(TypeError);
    expect(() => {
      child.notAnExport = 1;
    }).toThrow(TypeError);
    expect(Reflect.set(child, "PI", 0)).toBe(false);
    expect(Object.hasOwn(child, "PI")).toBe(false);
    expect(Object.hasOwn(child, "notAnExport")).toBe(false);
    expect(child.PI).toBe(3.14159);
    expect(math.PI).toBe(3.14159);
  });

  test("an array nearer than a namespace decides for its own length and elements", () => {
    // ES2026 §10.1.9.2 OrdinarySetWithOwnDescriptor step 2: the first owner on the prototype chain decides,
    // so the namespace is asked only for a key the array does not own.
    const parent = Object.setPrototypeOf([10], math);
    const child = Object.create(parent);
    child.length = 7;
    child[0] = 7;
    expect(Object.hasOwn(child, "length")).toBe(true);
    expect(Object.hasOwn(child, "0")).toBe(true);
    expect(parent.length).toBe(1);
    expect(parent[0]).toBe(10);
    expect(() => {
      child[1] = 7;
    }).toThrow(TypeError);
    expect(() => {
      child.notAnExport = 1;
    }).toThrow(TypeError);
    expect(Object.hasOwn(child, "1")).toBe(false);
  });

  test("creates a namespace object for JSON modules", () => {
    expect(configJson.name).toBe("goccia-test");
    expect(configJson.version).toBe("1.0.0");
    expect(configJson.database.host).toBe("localhost");
    expect(configJson.database.port).toBe(5432);
    expect(configJson.default.name).toBe("goccia-test");
    expect(configJson.default.database.host).toBe("localhost");
    expect(Object.keys(configJson)).toEqual([
      "database",
      "debug",
      "default",
      "maxRetries",
      "name",
      "tags",
      "version",
    ]);
  });

  test("creates a namespace object for YAML modules", () => {
    expect(configYaml.name).toBe("goccia-test");
    expect(configYaml.version).toBe("1.0.0");
    expect(configYaml.database.host).toBe("localhost");
    expect(configYaml.database.port).toBe(5432);
    expect(Object.keys(configYaml)).toEqual([
      "database",
      "debug",
      "maxRetries",
      "name",
      "tags",
      "version",
    ]);
  });

  test("creates a namespace object for JSON5 modules", () => {
    expect(configJson5.name).toBe("goccia-test");
    expect(configJson5.version).toBe("1.0.0");
    expect(configJson5.database.host).toBe("localhost");
    expect(configJson5.database.port).toBe(5432);
    expect(Object.keys(configJson5)).toEqual([
      "database",
      "debug",
      "maxRetries",
      "name",
      "tags",
      "version",
    ]);
  });

  test("creates a namespace object for TOML modules", () => {
    expect(configToml.name).toBe("goccia-test");
    expect(configToml.version).toBe("1.0.0");
    expect(configToml.database.host).toBe("localhost");
    expect(configToml.database.port).toBe(5432);
    expect(configToml.servers.length).toBe(2);
    expect(configToml.servers[1].name).toBe("beta");
    expect(Object.keys(configToml)).toEqual([
      "alarm",
      "database",
      "debug",
      "maxRetries",
      "name",
      "release",
      "servers",
      "tags",
      "version",
    ]);
  });
});
