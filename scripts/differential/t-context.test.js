// Differential suite T — the test context. Vitest is the oracle: which object
// a test, its hooks and its callbacks are given, what a hook puts on it, where
// onTestFinished and onTestFailed are refused, and what context.skip leaves of
// a test. As in suite F, each case records what ran and a following suite
// asserts on it; the counts of failed and skipped tests are compared too.
//
// EXCLUDED — expect.assertions and expect.hasAssertions around the context's
// own expect: Vitest's counts its own calls, while goccia's context has the
// global expect (docs/testing-context.md).

const seen = [];
const refused = [];
const skipped = [];
const failed = [];
const states = [];
const shown = [];

const message = (fn) => {
  try {
    fn();
    return "taken";
  } catch (error) {
    return `${error.name}: ${error.message}`;
  }
};

refused.push(message(() => onTestFinished(() => {})));
refused.push(message(() => onTestFailed(() => {})));

describe("one context for a test and its hooks", () => {
  let current;
  refused.push(message(() => onTestFinished(() => {})));
  beforeAll(({}, suite) => {
    refused.push(message(() => onTestFinished(() => {})));
    seen.push(`beforeAll ${suite.type} ${suite.name}`);
    return (...given) => {
      seen.push(`beforeAll cleanup ${given.length}`);
    };
  });
  afterAll(({}, suite) => {
    refused.push(message(() => onTestFailed(() => {})));
    seen.push(`afterAll ${suite.name}`);
  });
  beforeEach((context) => {
    current = context;
    seen.push(`beforeEach ${context.task.name} ${context.fixture}`);
    context.fixture = `made for ${context.task.name}`;
    context.onTestFinished((given) => {
      seen.push(`finished ${given === current}`);
    });
    return (...given) => {
      seen.push(`cleanup ${given.length}`);
    };
  });
  afterEach((context) => {
    seen.push(`afterEach ${context === current} ${context.fixture} ${context.task.result.state}`);
  });

  test("plain", (context) => {
    seen.push(`plain ${context === current} ${context.fixture}`);
    seen.push(`task ${context.task.type} ${context.task.fullTestName} ${context.task.suite.name}`);
    seen.push(message(() => context()));
    seen.push(message(() => {
      context.expect(1).toBe(1);
    }));
  });
  test("destructured", ({ expect: own, fixture }) => {
    own(fixture).toBe("made for destructured");
  });
  test.each([[1, 2]])("each", (...row) => {
    seen.push(`each ${row.length} ${row[1]}`);
  });
  test.for([[1, 2]])("for", (row, context) => {
    seen.push(`for ${row.length} ${context === current} ${context.fixture}`);
  });
});

describe("one context observation", () => {
  test("the context is the test's, its hooks' and its callbacks'", () => {
    expect(seen).toEqual([
      "beforeAll suite one context for a test and its hooks",
      "beforeEach plain undefined",
      "plain true made for plain",
      "task test one context for a test and its hooks > plain one context for a test and its hooks",
      "Error: done() callback is deprecated, use promise instead",
      "taken",
      "afterEach true made for plain pass",
      "cleanup 0",
      "finished true",
      "beforeEach destructured undefined",
      "afterEach true made for destructured pass",
      "cleanup 0",
      "finished true",
      "beforeEach each undefined",
      "each 2 2",
      "afterEach true made for each pass",
      "cleanup 0",
      "finished true",
      "beforeEach for undefined",
      "for 2 true made for for",
      "afterEach true made for for pass",
      "cleanup 0",
      "finished true",
      "afterAll one context for a test and its hooks",
      "beforeAll cleanup 0",
    ]);
  });

  test("a test's callbacks are refused where no test runs", () => {
    const finished = "Error: Hook onTestFinished() can only be called inside a test";
    const failing = "Error: Hook onTestFailed() can only be called inside a test";
    expect(refused).toEqual([finished, failing, finished, finished, failing]);
  });
});

describe("skipping from the context", () => {
  afterEach((context) => {
    skipped.push(`afterEach ${context.task.name} ${context.task.result.state}`);
  });

  test("at once", (context) => {
    onTestFinished(() => {
      skipped.push("finished");
    });
    onTestFailed(() => {
      skipped.push("failed");
    });
    context.skip("a note");
    skipped.push("after the skip");
  });
  test("after a wait", async ({ skip }) => {
    await null;
    skip(true, "a note");
    skipped.push("after the skip");
  });
  test("not at all", ({ skip }) => {
    skipped.push(`skip(false) ${skip(false)}`);
  });
  test("caught", ({ skip }) => {
    skipped.push(message(() => skip()));
  });
  test("after a soft failure", (context) => {
    expect.soft(1).toBe(2);
    context.skip();
  });
  test("then a failure", (context) => {
    message(() => context.skip());
    throw new Error("after a skip");
  });
  test("with assertions to count", ({ onTestFailed, skip }) => {
    onTestFailed(() => {
      skipped.push("failed");
    });
    expect.assertions(1);
    skip();
  });
  test("with assertions required, after a wait", async ({ onTestFailed, skip }) => {
    onTestFailed(() => {
      skipped.push("failed");
    });
    expect.hasAssertions();
    await null;
    skip();
  });
});

describe("skipping from a hook", () => {
  describe("beforeEach", () => {
    beforeEach((context) => {
      context.skip();
    });
    beforeEach(() => {
      skipped.push("second beforeEach");
    });
    afterEach(() => {
      skipped.push("afterEach after the skip");
    });
    test("skipped before its body", () => {
      skipped.push("body");
    });
  });
  describe("a hook's timer", () => {
    beforeEach((context) => {
      setTimeout(() => {
        skipped.push("timer of a hook that skipped");
      }, 1);
      context.skip();
    });
    afterEach(async () => {
      await new Promise((resolve) => setTimeout(resolve, 5));
    });
    test("skipped with a timer", () => {});
  });
  describe("afterEach", () => {
    afterEach((context) => {
      context.skip();
    });
    test("skipped after its body", () => {
      skipped.push("body ran");
    });
  });
  describe("callbacks", () => {
    test("skipped by onTestFinished", (context) => {
      context.onTestFinished(() => {
        context.skip();
      });
    });
    test("skipped by onTestFailed", (context) => {
      context.onTestFailed(() => {
        context.skip();
      });
      throw new Error("then skipped");
    });
  });
});

describe("skipping observation", () => {
  test("a skipped test ends where it was skipped, and its teardown runs", () => {
    expect(skipped).toEqual([
      "afterEach at once skip",
      "finished",
      "afterEach after a wait skip",
      "skip(false) undefined",
      "afterEach not at all pass",
      "Error: test is skipped; abort execution",
      "afterEach caught pass",
      "afterEach after a soft failure skip",
      "afterEach then a failure fail",
      "afterEach with assertions to count skip",
      "afterEach with assertions required, after a wait skip",
      "afterEach after the skip",
      "timer of a hook that skipped",
      "body ran",
    ]);
  });
});

describe("onTestFailed", () => {
  test("test that fails", (context) => {
    context.onTestFailed((given) => {
      failed.push(`first ${given === context} ${given.task.result.state} ${given.task.result.errors.length}`);
      failed.push(given.task.result.errors[0].message);
    });
    onTestFailed(async () => {
      await null;
      failed.push("second");
      throw new Error("in onTestFailed");
    });
    context.onTestFinished(() => {
      failed.push("finished");
      failed.push(message(() => context.onTestFinished(() => {})));
      failed.push(message(() => context.onTestFailed(() => {})));
      failed.push(message(() => onTestFinished(() => {
        failed.push("never called");
      })));
    });
    throw new Error("body boom");
  });
  test("test that passes", (context) => {
    context.onTestFailed(() => {
      failed.push("of a test that passed");
    });
  });
  describe("failing teardown", () => {
    afterEach(() => {
      throw new Error("afterEach boom");
    });
    test("test whose afterEach fails", (context) => {
      context.onTestFailed(() => {
        failed.push("after a failed afterEach");
      });
    });
  });
  describe("failing set-up", () => {
    beforeEach((context) => {
      context.onTestFailed(() => {
        failed.push("after a failed beforeEach");
      });
      throw new Error("beforeEach boom");
    });
    test("test whose beforeEach fails", () => {
      failed.push("body");
    });
  });
});

describe("what the errors are", () => {
  const thrown = [
    new TypeError("an error"),
    "text",
    undefined,
    [new Error("first"), new Error("second")],
    new AggregateError([new Error("third"), "fourth"], "both"),
  ];
  thrown.forEach((value, index) => {
    describe(`thrown ${index}`, () => {
      afterEach(({ task }) => {
        shown.push(task.result.errors.map((error) => error.message));
      });
      test("in the test", () => {
        throw value;
      });
      test("after a wait", async () => {
        await null;
        throw value;
      });
    });
    describe(`thrown ${index} by a hook`, () => {
      beforeEach(() => {
        throw value;
      });
      afterEach(({ task }) => {
        shown.push(task.result.errors.map((error) => error.message));
      });
      test("in a hook", () => {});
    });
  });
});

describe("errors observation", () => {
  test("each error of what was thrown is listed", () => {
    const each = [["an error"], ["text"], ["undefined"], ["first", "second"], ["third", "fourth"]];
    expect(shown).toEqual(each.flatMap((messages) => [messages, messages, messages]));
  });
});

describe("onTestFailed observation", () => {
  test("its callbacks run last to first after onTestFinished's, for a test that failed", () => {
    expect(failed).toEqual([
      "finished",
      'Error: Cannot call "onTestFinished" inside a test hook.',
      'Error: Cannot call "onTestFailed" inside a test hook.',
      "taken",
      "second",
      "first true fail 2",
      "body boom",
      "after a failed afterEach",
      "after a failed beforeEach",
    ]);
  });
});

describe("a test's hooks and callbacks get the context alone", () => {
  const counts = [];
  const counted = (...given) => {
    counts.push(`${given.length} ${typeof given[0].skip}`);
  };
  beforeEach(counted);
  afterEach(counted);
  test("in a suite", (...given) => {
    counted(...given);
    onTestFinished(counted);
  });
  test("each counted one", () => {
    expect(counts).toEqual(Array.from({ length: 5 }, () => "1 function"));
  });
});

describe("a context kept after its test", () => {
  let kept;
  test("keeps it", (context) => {
    kept = context;
  });
  test("skips the test that calls its skip", () => {
    states.push(message(() => kept.onTestFinished(() => {
      states.push("never called");
    })));
    kept.skip();
  });
  test("a later test", (context) => {
    states.push(`${context === kept} ${kept.task.result.state} ${context.task.result.state}`);
    expect(states).toEqual(["taken", "false pass run"]);
  });
});
