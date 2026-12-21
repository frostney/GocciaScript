/*---
description: >
  Default-exported anonymous classes accept an implements clause, with or
  without decorators or line breaks, and keep the default name of an anonymous
  default-exported class.
features: [modules, classes, default-exports, types-as-comments, decorators]
---*/

import DefaultImplements from "./helpers/default-class-implements.ts";
import DecoratedDefaultImplements, {
  decoratedNames,
} from "./helpers/default-class-implements-decorated.ts";
import LineBreakDefaultImplements from "./helpers/default-class-implements-line-break.ts";

describe("export default anonymous class with implements clause", () => {
  test("export default class implements I has the default name and instantiates", () => {
    const instance = new DefaultImplements();
    expect(DefaultImplements.name).toBe("default");
    expect(instance.value).toBe(1);
  });

  test("decorated export default class implements I runs the decorator with default name", () => {
    const instance = new DecoratedDefaultImplements();
    expect(DecoratedDefaultImplements.name).toBe("default");
    expect(decoratedNames).toEqual(["default"]);
    expect(instance.label()).toBe("decorated");
  });

  test("export default class with implements after a line break instantiates", () => {
    const instance = new LineBreakDefaultImplements();
    expect(LineBreakDefaultImplements.name).toBe("default");
    expect(instance.ok).toBe(true);
  });
});
