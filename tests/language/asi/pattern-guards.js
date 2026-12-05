/*---
description: ASI before a line that starts with if after a match pattern
features: [automatic-semicolon-insertion, pattern-matching]
---*/

// A postfix pattern guard without `and` sits on the line of its pattern, so a
// line that starts with `if` after a complete pattern starts an `if` statement
// of its own under ASI.
describe("ASI before if after a match pattern", () => {
  test("an if statement on the line after an is match in a declaration is a statement of its own", () => {
    const v = 3
    let output = ""
    const r = v is 3
    if (r) {
      output = "statement ran"
    }

    expect(r).toBe(true);
    expect(output).toBe("statement ran");
  });

  test("an if statement on the line after return with an is match is a statement of its own", () => {
    const check = (value) => {
      return value is 3
      if (true) {
        return false
      }
    }

    expect(check(3)).toBe(true);
    expect(check(4)).toBe(false);
  });

  test("an if statement on the line after an is expression statement is a statement of its own", () => {
    let ran = false
    const v = 3
    v is 3
    if (v === 3) {
      ran = true
    }

    expect(ran).toBe(true);
  });

  test("an if statement on the line after an as binding in a pattern is a statement of its own", () => {
    const value = { x: 4 }
    let ran = false
    const matched = value is { x: const x } as const whole
    if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("an if statement on the line after a same-line postfix guard is a statement of its own", () => {
    const value = 5
    let ran = false
    const matched = value is 5 if (value > 3)
    if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("an if statement on the line after an and if guard is a statement of its own", () => {
    const value = 5
    let ran = false
    const matched = value is 5 and if (value > 3)
    if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("an if statement on the line after a standalone if pattern is a statement of its own", () => {
    const value = 5
    let ran = false
    const matched = value is if (value > 3)
    if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("an if statement after a multiline comment with a line break is a statement of its own", () => {
    const value = 3
    let ran = false
    const matched = value is 3 /*
    */ if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("an if statement on the line after a multiline object pattern is a statement of its own", () => {
    const value = { x: 1 }
    let ran = false
    const matched = value is {
      x: 1
    }
    if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("an if statement on the line after a multiline template literal pattern is a statement of its own", () => {
    const value = "a\nb"
    let ran = false
    const matched = value is `a
b`
    if (matched) {
      ran = true
    }

    expect(matched).toBe(true);
    expect(ran).toBe(true);
  });

  test("and if guard spans a line break after and under ASI", () => {
    const value = 5
    const matched = value is 5 and
      if (value > 3)

    expect(matched).toBe(true);
  });

  test("and if guard spans a line break before and inside parentheses under ASI", () => {
    const value = 5
    let entered = false
    if (value is 5
      and if (value > 3)) {
      entered = true
    }

    expect(entered).toBe(true);
  });

  // Guards for neighboring valid syntax that already passes on main.
  test("same-line postfix guard still matches under ASI", () => {
    const value = 5
    const matched = value is 5 if (value > 3)

    expect(matched).toBe(true);
  });

  test("same-line as binding and postfix guard still match under ASI", () => {
    const value = { x: 4 }
    let result = 0
    if (value is { x: const x } as const whole if (x > 3)) {
      result = x + whole.x
    }

    expect(result).toBe(8);
  });
});
