// JSON.parse(text, reviver): NewRec pushes each parsed value into J.RecVals,
// whose ArrayPush can grow its elements array and trigger a minor collection.
// That collection moves a young array, object or string into old space; without
// reading the moved value back from J.RecVals, JValue returns the stale nursery
// pointer and stores it into the parent object/array or returns it as the root.
// Prints ok.
const reviver = (key, value) => value;
let padSink = null;

// After a clean collection, shift the nursery offset in 72-byte young steps
// ("p".repeat(24) allocates 72 bytes, less than the 80-byte cell of the 4->8
// ValueArray growth and well below 16 KiB / 16) across the bytes one iteration
// allocates, then loop long enough to wrap up to a 128 KiB nursery. The phases
// times 72 bytes must cover one iteration's allocations: 28 x 72 = 2,016 and
// 36 x 72 = 2,592 against 1,040 to 1,808 bytes per iteration today. Each section
// therefore places a minor collection inside NewRec's growth at 16, 64 and 128 KiB
// on its own.
function sweepNursery(phases, iters, fn) {
  for (let phase = 0; phase < phases; phase++) {
    GocciaHost.gc();
    for (let p = 0; p < phase; p++) padSink = "p".repeat(24);
    for (let i = 0; i < iters; i++) fn(i);
  }
}

// 1. Array at J.RecVals growth boundary (index 4: capacity 4 -> 8):
//    the issue's document shape.
(function () {
  const text = '{"i":7,"a":[1,{"b":"x7"}]}';
  sweepNursery(28, 120, function () {
    const out = JSON.parse(text, reviver);
    if (out.i !== 7 || !Array.isArray(out.a) || out.a[0] !== 1 || !out.a[1] || out.a[1].b !== "x7") {
      console.log("FAIL array:", JSON.stringify(out));
      throw new Error("array mismatch");
    }
  });
})();

// 2. Nested object, string, array-in-array, and root object each at index 4
//    of J.RecVals so all three heap-allocated JValue return paths are exercised.
(function () {
  const shapes = [
    {
      text: '{"i":7,"j":1,"k":2,"o":{"b":"x7"}}',
      ok: (out) => out && out.i === 7 && out.o && out.o.b === "x7",
    },
    {
      text: '{"i":7,"s":"x7","t":"y7","u":"z7","v":"w7"}',
      ok: (out) => out && out.i === 7 && out.v === "w7",
    },
    {
      text: '[7,1,2,["x7"]]',
      ok: (out) => Array.isArray(out) && out[0] === 7 && Array.isArray(out[3]) && out[3][0] === "x7",
    },
    {
      text: '{"i":7,"a":1,"b":2,"c":3}',
      ok: (out) => out && out.i === 7 && out.a === 1 && out.b === 2 && out.c === 3,
    },
  ];
  for (let s = 0; s < shapes.length; s++) {
    const shape = shapes[s];
    sweepNursery(28, 140, function () {
      const out = JSON.parse(shape.text, reviver);
      if (!shape.ok(out)) {
        console.log("FAIL shape", s, JSON.stringify(out));
        throw new Error("shape mismatch");
      }
    });
  }
})();

// 3. Structural reviver mutations with collections during parse and walk.
(function () {
  const text = '{"i":7,"a":[1,{"b":"x7"}],"drop":7,"keep":"k7"}';
  const mutator = {
    revive(k, v) {
      if (k === "drop") return undefined;
      if (k === "b") return v + "!";
      if (k === "i") this.extra = 14;
      return v;
    },
  }.revive;
  sweepNursery(36, 100, function () {
    const out = JSON.parse(text, mutator);
    if (
      out.i !== 7 ||
      !Array.isArray(out.a) ||
      !out.a[1] ||
      out.a[1].b !== "x7!" ||
      "drop" in out ||
      out.extra !== 14 ||
      out.keep !== "k7"
    ) {
      console.log("FAIL mutate:", JSON.stringify(out));
      throw new Error("mutation mismatch");
    }
  });
})();

console.log("ok");
