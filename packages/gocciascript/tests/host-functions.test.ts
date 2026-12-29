/** The functions a program gives a script, without the engine. */

import { expect, test } from "bun:test";
import { createHostDevice, createHostExchange } from "../src/host-device";
import { callHostFunction, hostFunctionsOf } from "../src/host-functions";
import type { HostFunction } from "../src/types";
import {
  createValueReader,
  encodeValue,
  fromBytes,
  toBytes,
} from "../src/value-copy";

const none = () => {};

test("the names go in the order of the numbers", () => {
  const say = () => "say";
  const list = () => "list";
  const { functions, names } = hostFunctionsOf({
    functions: { say, größe: none },
    modules: { "app:files": { list, default: none } },
  });
  expect(functions).toEqual([say, none, list, none]);
  expect(names).toBe(
    "s0:s3:says0:s5:größes9:app:filess4:lists9:app:filess7:default",
  );
  expect(hostFunctionsOf({})).toEqual({ functions: [], names: "" });
});

test("a name a script cannot use is a TypeError that names it", () => {
  for (const name of ["", "a b", "1a", "a-b", "a.b", "class", "await", "let"])
    expect(() => hostFunctionsOf({ functions: { [name]: none } })).toThrow(
      `functions: ${JSON.stringify(name)} is not a name a script can use`,
    );
  for (const name of ["files", "./files", "/files", "@app/files", "app:", ""])
    expect(() => hostFunctionsOf({ modules: { [name]: { none } } })).toThrow(
      `modules: ${JSON.stringify(name)} is not a specifier with a scheme`,
    );
  expect(() => hostFunctionsOf({ modules: { "app:x": {} } })).toThrow(
    'modules: "app:x" has no functions',
  );
});

test("a value that is no function is a TypeError that names it", () => {
  const values = { answer: 42 } as unknown as Record<string, HostFunction>;
  expect(() => hostFunctionsOf({ functions: values })).toThrow(
    new TypeError('functions: "answer" is not a function'),
  );
  expect(() => hostFunctionsOf({ modules: { "app:x": values } })).toThrow(
    new TypeError('modules: "app:x": "answer" is not a function'),
  );
});

/** What a worker is sent for a call of `given` with `args`. */
function answersOf(given: HostFunction, args: unknown[], most = 1000) {
  const answers: string[] = [];
  callHostFunction(
    [none, given],
    7,
    toBytes(`c1:0:${most}:${encodeValue(args, 1000)}`),
    (bytes) => answers.push(fromBytes(bytes)),
  );
  return answers;
}

test("a function gets the arguments and nothing of the package's", () => {
  let got: unknown;
  function look(this: unknown, ...args: unknown[]) {
    got = [this, args];
    return args.length;
  }
  expect(answersOf(look, ["a", { b: 1n }])).toEqual([`r${encodeValue(2, 99)}`]);
  expect(got).toEqual([undefined, ["a", { b: 1n }]]);
});

test("what a function throws crosses as a value or an error", () => {
  const thrower = (what: unknown) => () => {
    throw what;
  };
  expect(answersOf(thrower(new TypeError("no")), [])).toEqual([
    "xe0:s9:TypeErrors2:no",
  ]);
  expect(answersOf(thrower("text"), [])).toEqual(["xs4:text"]);
  expect(answersOf(thrower(none), [])[0]).toContain("a function cannot be");
});

test("a result that cannot cross is an error in the script", () => {
  expect(answersOf(() => new Map(), [])).toEqual(
    ["xe0:s9:TypeErrors38:a Map cannot be passed to a script"].map((text) =>
      text.replace("38", `${"a Map cannot be passed to a script".length}`),
    ),
  );
  expect(answersOf(() => "x".repeat(100), [], 50)[0]).toStartWith(
    "xe0:s10:RangeError",
  );
});

test("a promise is answered twice: that it is one, and what became of it", async () => {
  const fulfilled = answersOf(async () => "ok", []);
  const rejected = answersOf(async () => {
    throw new Error("no");
  }, []);
  // biome-ignore lint/suspicious/noThenProperty: a thenable is what is tested
  const thenable = answersOf(() => ({ then: (f: (v: 1) => void) => f(1) }), []);
  expect(fulfilled).toEqual(["p7:"]);
  await Bun.sleep(1);
  expect(fulfilled).toEqual(["p7:", "r7:s2:ok"]);
  expect(rejected).toEqual(["p7:", "x7:e0:s5:Errors2:no"]);
  expect(thenable).toEqual(["p7:", `r7:${encodeValue(1, 99)}`]);
});

/** A device whose clock only `until` moves. */
function device() {
  const calls: string[] = [];
  const answers = new Map<number, string>();
  const waits: number[] = [];
  const { handler, left } = createHostDevice({
    names: "v",
    call: (request) => calls.push(fromBytes(request)),
    take(id) {
      const answer = answers.get(id);
      answers.delete(id);
      return answer === undefined ? undefined : toBytes(answer);
    },
    until(poll, ms) {
      waits.push(ms);
      return poll();
    },
  });
  const ask = (text: string) => fromBytes(handler(toBytes(text)) as Uint8Array);
  return { ask, answers, calls, waits, left };
}

test("the device passes a call on, and is late without an answer", () => {
  const { ask, answers, calls, waits } = device();
  expect(ask("h")).toBe("v");
  answers.set(1, "rs2:ok");
  expect(ask("c0:500:64:a0:")).toBe("rs2:ok");
  expect(ask("c3:0:64:a0:")).toBe("l");
  expect(calls).toEqual(["c0:500:64:a0:", "c3:0:64:a0:"]);
  expect(waits).toEqual([520, Number.POSITIVE_INFINITY]);
});

test("the device answers a wait with the promises that settled", () => {
  const { ask, answers } = device();
  answers.set(1, "p1:");
  answers.set(2, "p2:");
  ask("c0:0:64:a0:");
  ask("c0:0:64:a0:");
  expect(ask("w10:")).toBe("");
  answers.set(2, "r2:n");
  answers.set(3, "r3:n");
  expect(ask("w10:")).toBe("r2:n");
  answers.set(1, "x1:n");
  expect(ask("w10:")).toBe("x1:n");
});

test("the device keeps the script's value and a refusal", () => {
  const { ask, left } = device();
  expect(ask(`v${encodeValue([1, "ü"], 99)}`)).toBe("");
  expect(ask("!s2:no")).toBe("");
  expect(
    createValueReader(fromBytes(left.value ?? toBytes(""))).value(),
  ).toEqual([1, "ü"]);
  expect(left.refusal).toBe("no");
});

test("a request may come in parts, and its answer is read in parts", () => {
  const asked: string[] = [];
  const exchange = createHostExchange((request) => {
    asked.push(new TextDecoder().decode(request));
    return new TextEncoder().encode("answer");
  });
  const read = (length: number) => {
    exchange.perform();
    return new TextDecoder().decode(exchange.read(length));
  };
  exchange.write(new TextEncoder().encode("ques"));
  exchange.write(new TextEncoder().encode("tion"));
  expect([read(4), read(4), read(4)]).toEqual(["answ", "er", ""]);
  expect(asked).toEqual(["question"]);
});
