/*---
description: >
  Default exports expose the module's "default" binding for expressions,
  anonymous functions, and anonymous classes.
features: [modules, default-exports]
---*/

import defaultValue from "./helpers/default-value.js";
import defaultAdd from "./helpers/default-arrow.js";
import DefaultClass from "./helpers/default-class.js";
import returnedFunction from "./helpers/default-call-result.js";
import NamedDefaultClass, {
  localNamedDefaultClassName,
  localNamedDefaultClassType
} from "./helpers/default-named-class.js";
import ReassignedNamedDefaultClass, {
  reassignedNamedDefaultClassName
} from "./helpers/default-named-class-mutable.js";
import DefaultClassBeforeStatement, {
  defaultClassFollowingStatementHit
} from "./helpers/default-class-following-statement.js";
import NamedDefaultClassBeforeStatement, {
  defaultNamedClassFollowingStatementHit,
  localFollowingNamedDefaultClassName
} from "./helpers/default-named-class-following-statement.js";
import defaultAwaitRegexp from "./helpers/default-await-regexp.js";
import defaultAwaitSpaceRegexp from "./helpers/default-await-space-regexp.js";
import defaultAwaitObjectWithFunctionMethod from "./helpers/default-await-object-function-method.js";
import defaultIdentifierDivision from "./helpers/default-identifier-division.js";
import defaultAsyncDivision from "./helpers/default-async-division.js";

describe("default export", () => {
  test("exports an expression as default", () => {
    expect(defaultValue).toBe(42);
  });

  test("exports an anonymous arrow function as default", () => {
    expect(defaultAdd(2, 3)).toBe(5);
    expect(defaultAdd.name).toBe("default");
  });

  test("exports an anonymous class as default", () => {
    expect(DefaultClass.name).toBe("default");
    expect(DefaultClass.label()).toBe("anonymous default class");
  });

  test("does not infer a default name for call result exports", () => {
    expect(returnedFunction()).toBe("call result");
    expect(returnedFunction.name === "default").toBe(false);
  });

  test("binds named default class declarations locally", () => {
    expect(NamedDefaultClass.name).toBe("NamedDefaultClass");
    expect(localNamedDefaultClassType).toBe("function");
    expect(localNamedDefaultClassName).toBe("NamedDefaultClass");
  });

  test("named default class declarations create mutable local bindings", () => {
    expect(ReassignedNamedDefaultClass.name).toBe("ReassignedNamedDefaultClass");
    expect(reassignedNamedDefaultClassName).toBe("ReassignedNamedDefaultClass");
  });

  test("allows default class declarations before a following statement", () => {
    expect(DefaultClassBeforeStatement.name).toBe("default");
    expect(defaultClassFollowingStatementHit).toBe(1);
  });

  test("allows named default class declarations before a following statement", () => {
    expect(NamedDefaultClassBeforeStatement.name).toBe("FollowingNamedDefaultClass");
    expect(localFollowingNamedDefaultClassName).toBe("FollowingNamedDefaultClass");
    expect(defaultNamedClassFollowingStatementHit).toBe(1);
  });

  test("exports top-level await expressions with regex and object method operands", () => {
    expect(defaultAwaitRegexp.test("1")).toBe(true);
    expect(defaultAwaitSpaceRegexp.test(" ")).toBe(true);
    expect(defaultAwaitObjectWithFunctionMethod.function()).toBe("method");
  });

  test("exports a division expression starting with an identifier", () => {
    expect(defaultIdentifierDivision).toBe(5);
  });

  test("exports a division expression starting with async", () => {
    expect(defaultAsyncDivision).toBe(5);
  });
});
