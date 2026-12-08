// JSON.parse(text, reviver): NewRec pushes each parsed value into J.RecVals,
// whose ArrayPush can grow its elements array and trigger a minor collection.
// That collection moves a young array, object or string into old space; without
// reading the moved value back from J.RecVals, JValue returns the stale nursery
// pointer and stores it into the parent object/array or returns it as the root.
// Prints ok.
const reviver = (key, value) => value;

// 1. Array at J.RecVals growth boundary (index 4: capacity 4 -> 8):
//    the issue's 4,000-document loop.
let wrong = 0;
let first = "";
for (const i of Array.from({ length: 4000 }, (_, n) => n)) {
  const text = JSON.stringify({ i, a: [1, { b: "x" + i }] });
  const got = JSON.stringify(JSON.parse(text, reviver));
  if (got !== text) {
    wrong++;
    if (first === "") first = "array " + got + " for " + text;
  }
}
if (wrong !== 0) {
  console.log("FAIL array:", wrong, first);
  throw new Error("array mismatch");
}

// 2. Nested object, string, array-in-array, and root object each at index 4
//    of J.RecVals so all three heap-allocated JValue return paths are exercised.
const shapes = [
  (i) => JSON.stringify({ i, j: 1, k: 2, o: { b: "x" + i } }),
  (i) => JSON.stringify({ i, s: "x" + i, t: "y" + i, u: "z" + i, v: "w" + i }),
  (i) => JSON.stringify([i, 1, 2, ["x" + i]]),
  (i) => JSON.stringify({ i, a: 1, b: 2, c: 3 }),
];
for (let s = 0; s < shapes.length; s++) {
  const make = shapes[s];
  for (let i = 0; i < 1000; i++) {
    const text = make(i);
    const got = JSON.stringify(JSON.parse(text, reviver));
    if (got !== text) {
      console.log("FAIL shape", s, i, got, "want", text);
      throw new Error("shape mismatch");
    }
  }
}

// 3. Structural reviver mutations with collections during parse and walk.
for (let i = 0; i < 200; i++) {
  const text = JSON.stringify({ i, a: [1, { b: "x" + i }], drop: i, keep: "k" + i });
  const mutator = {
    revive(k, v) {
      if (k === "drop") return undefined;
      if (k === "b") return v + "!";
      if (k === "i") this.extra = i * 2;
      return v;
    },
  }.revive;
  const out = JSON.parse(text, mutator);
  if (
    out.i !== i ||
    !Array.isArray(out.a) ||
    out.a[1].b !== "x" + i + "!" ||
    "drop" in out ||
    out.extra !== i * 2 ||
    out.keep !== "k" + i
  ) {
    console.log("FAIL mutate", i, JSON.stringify(out));
    throw new Error("mutation mismatch");
  }
}

console.log("ok");
