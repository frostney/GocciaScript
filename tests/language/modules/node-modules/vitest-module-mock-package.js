/*---
description: >
  vi.mock and vi.unmock name a package as an import of it does: by its exports
  map, a subpath, a wildcard or a scope, and for each importer of the package.
features: [modules, runtime-modules]
---*/

import { describe, expect, test, vi } from "vitest";

import { scopedLabel } from "@fixture/scoped-pkg";
import { scopedDeepLabel } from "@fixture/scoped-pkg/deep";
import { exportsLabel, viaDependency } from "pkg-exports";
import * as exact from "pkg-exports/sub/exact";
import { widenName } from "pkg-exports/sub/widen";
import * as exactFile from "./node_modules/pkg-exports/src/exact.js";

vi.mock("@fixture/scoped-pkg", () => ({ scopedLabel: "mocked scope" }));
vi.mock("pkg-exports/sub/exact", () => ({ exactLabel: "mocked exact" }));
vi.mock("pkg-exports/sub/widen", () => ({ widenName: "mocked wildcard" }));
vi.mock("pkg-main", () => ({ mainLabel: "mocked dependency" }));

// the last directive for a file wins, whether it names the package or the file
vi.mock("./node_modules/pkg-exports/index.js", () => ({ exportsLabel: "not applied" }));
vi.unmock("pkg-exports");

describe("vi.mock of a package", () => {
  test("replaces a scoped package and leaves its subpath real", () => {
    expect(scopedLabel).toBe("mocked scope");
    expect(scopedDeepLabel).toBe("scoped-deep");
  });

  test("replaces an exact subpath and one a wildcard matches", () => {
    expect(exact.exactLabel).toBe("mocked exact");
    expect(widenName).toBe("mocked wildcard");
  });

  test("the package's name and its file reach one mocked module", async () => {
    expect(exactFile).toBe(exact);
    expect(await import("pkg-exports/sub/exact")).toBe(exact);
  });

  test("reaches an import inside another package", () => {
    expect(viaDependency()).toBe("exports>mocked dependency");
  });

  test("vi.unmock by the package's name removes a mock named by its file", () => {
    expect(exportsLabel).toBe("exports-main");
  });
});
