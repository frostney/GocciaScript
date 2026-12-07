/*---
description: >
  Default-exported classes accept contextual names (from, as) and keep
  anonymous derived default-exported classes working.
features: [modules, classes, default-exports]
---*/

import FromClass, { localFromName } from "./helpers/default-class-from.js";
import AsClass, { localAsName } from "./helpers/default-class-as.js";
import DerivedDefaultClass, { Base } from "./helpers/default-class-extends.js";

describe("export default class contextual names", () => {
  test("export default class named from sets name and binds locally", () => {
    expect(FromClass.name).toBe("from");
    expect(FromClass.label()).toBe("from");
    expect(localFromName).toBe("from");
  });

  test("export default class named as sets name and binds locally", () => {
    expect(AsClass.name).toBe("as");
    expect(AsClass.label()).toBe("as");
    expect(localAsName).toBe("as");
  });

  test("export default anonymous class with extends clause keeps heritage and default name", () => {
    const instance = new DerivedDefaultClass();
    expect(DerivedDefaultClass.name).toBe("default");
    expect(instance instanceof Base).toBe(true);
    expect(instance.tag()).toBe("base");
  });
});
