// Code a direct eval compiles resolves a global name before the value runs, as other code does (ES2026 §13.15.2,
// §13.15.5.3 and §14.3.2.1): a Proxy on the global object's prototype chain sees the first question first. goccia
// alone of the engine's programs has eval, so this is no test of tests/.
(function () {
  const saved = Object.getPrototypeOf(globalThis);
  const calls = [];
  const value = (result) => { calls.push("value"); return result; };
  const source = { get a() { calls.push("getter"); return 1; } };
  const cases = [
    [() => eval("evalOrder = value(1)"), "has value has set 1"],
    [() => eval("({ a: evalOrder } = source)"), "has getter has set 1"],
    [() => eval("with ({}) evalOrder = value(1)"), "has value has set 1"],
    [() => eval("with ({}) ({ a: evalOrder } = source)"), "has getter has set 1"],
    [() => { with ({}) eval("evalOrder = value(1)"); }, "has value has set 1"],
    // the indirect eval's own var is there when the name is resolved, and its value deletes it
    [() => (0, eval)("var evalOrder = (delete globalThis.evalOrder, evalValue(1))"), "value has set 1"],
  ];
  globalThis.evalValue = value;
  const wrong = [];
  for (const [run, expected] of cases) {
    Object.setPrototypeOf(globalThis, new Proxy({}, {
      has(target, key) { if (key !== "evalOrder") return false; calls.push("has"); return true; },
      set(target, key, newValue) { calls.push("set " + newValue); return true; },
    }));
    try { run(); } finally { Object.setPrototypeOf(globalThis, saved); }
    const got = calls.splice(0).join(" ");
    if (got !== expected) wrong.push(run + ": " + got);
  }
  console.log(wrong.length === 0 ? "ok" : wrong.join("; "));
})();
