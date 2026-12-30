describe("a module whose importer failed to link", () => {
  test("is linked anew by its own import, its namespace imports included", async () => {
    // The importer asks this graph for a name it does not export, so its link
    // fails after the graph's namespaces were made. Twice: the second attempt
    // links the same modules again.
    for (const _ of [1, 2]) {
      await expect(import("./helpers/after-failed-link-importer.js")).rejects.toThrow(SyntaxError);
    }

    const target = await import("./helpers/after-failed-link-target.js");
    expect(target.own).toBe("own");
    expect(target.readDependency()).toBe("from the dependency");
    expect(target.readDeferred()).toBe("from the deferred module");
    expect(target.dependencyNamespace.value).toBe("from the dependency");
    expect(target.selfNamespace).toBe(target);
    expect(Object.keys(target)).toEqual([
      "dependencyNamespace",
      "own",
      "readDeferred",
      "readDependency",
      "selfNamespace",
    ]);
  });
});
