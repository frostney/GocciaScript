/*---
description: JSON.parse keeps its parse records, its materialised subtrees and its reviver results reachable across collecting guest code
features: [Goccia.gc, json-parse-with-source]
---*/

const hasGoccia = typeof Goccia !== "undefined";

// A bare gc() usually leaves a freed slot readable; the allocation churn after
// it is what makes a collected temporary observable.
const churn = () => {
  Goccia.gc();
  let total = 0;
  for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
    const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
    total += scratch.a + scratch.b[0];
  }
  return total;
};

// Revivers need call-site `this` (the holder), so they are method shorthands
// pulled off a throwaway object rather than arrows.
describe.runIf(hasGoccia)("JSON.parse GC roots", () => {
  test("a parse record outlives the value the reviver replaced", () => {
    // The parse-record tree keeps a pointer to the value the *text* produced
    // so the walk can decide whether `context.source` still applies. A reviver
    // that overwrites a sibling before the walk reaches it makes the record
    // the last reference to the original value; the walk reads that pointer
    // back afterwards.
    const reviver = {
      revive(key, value) {
        if (key === "a") {
          this.b = 5;
          churn();
        }
        return value;
      },
    }.revive;

    const parsed = JSON.parse('{"a":1,"b":98765.4321}', reviver);
    expect(parsed.b).toBe(5);
  });

  test("a large parse-record string outlives the reviver that replaced it", () => {
    // Same window as above, sized so the freed payload is a block the
    // allocator is likely to hand back rather than one that reads back intact.
    //
    // READ THIS BEFORE TRUSTING A PASS. These tests document the shape; they
    // do not prove the window is closed. The hazard is established by
    // inspection — ApplyReviver reaches IsSameValue -> ValuesEqual, which
    // dispatches on a value the parse record is the last holder of once a
    // reviver has overwritten the property it came from. Whether reading that
    // freed object *faults* is an allocator question, and the answer is not
    // portable: with the rooting removed this shape aborts GocciaRunner
    // with an access violation on arm64 macOS/FPC 3.2.2, does not fault under
    // the parallel test runner (per-worker heaps keep the block readable), and
    // does not fault at all on some other platforms. Attempts to turn it into
    // a deterministic wrong-value assertion by forcing the freed slot to be
    // recycled into an equal value did not reproduce either. So: a pass here
    // is not verification, and a failure is a real regression.
    const big = "x".repeat(1000000);
    let filler = "";
    const reviver = {
      revive(key, value) {
        if (key === "a") {
          this.b = "small";
          Goccia.gc();
          // Reclaim-sized churn: a block this large is handed back to the
          // allocator, and only a comparable allocation reuses it.
          filler = "y".repeat(1000000) + "z";
        }
        return value;
      },
    }.revive;

    const parsed = JSON.parse('{"a":1,"b":"' + big + '"}', reviver);
    expect(parsed.b).toBe("small");
    expect(filler.length).toBe(1000001);
  });

  test("a parse record outlives a replaced sibling further along", () => {
    const reviver = {
      revive(key, value) {
        if (key === "a") {
          this.b = 4242.75;
          churn();
        }
        return value;
      },
    }.revive;

    const parsed = JSON.parse('{"a":1,"b":"replaced-away","c":3}', reviver);
    expect(parsed.b).toBe(4242.75);
    expect(parsed.c).toBe(3);
  });

  test("a nested parse record survives a collecting reviver", () => {
    const reviver = {
      revive(key, value) {
        if (key === "x") {
          churn();
        }
        return value;
      },
    }.revive;

    const parsed = JSON.parse('{"o":{"x":11.5,"y":22.5},"z":33.5}', reviver);
    expect(parsed.o.y).toBe(22.5);
    expect(parsed.z).toBe(33.5);
  });

  test("context.source still reads after a collecting reviver", () => {
    const seen = [];
    const reviver = {
      revive(key, value, context) {
        if (key === "a") {
          churn();
        }
        if (context && typeof context.source === "string") {
          seen.push(key + "=" + context.source);
        }
        return value;
      },
    }.revive;

    JSON.parse('{"a":1.25,"b":2.5}', reviver);
    expect(seen).toEqual(["a=1.25", "b=2.5"]);
  });

  test("a reviver result survives the store that follows it", () => {
    // Canary for the window between the reviver returning a fresh object and
    // the holder storing it: the recursion has released its own roots by then.
    const reviver = {
      revive(key, value) {
        if (key === "") {
          return value;
        }
        churn();
        return { tag: key };
      },
    }.revive;

    const parsed = JSON.parse('{"a":1,"b":2}', reviver);
    expect(parsed.a.tag).toBe("a");
    expect(parsed.b.tag).toBe("b");
  });

  test("a materialised subtree survives being handed to its parent", () => {
    // Canary for the container hand-off: OnEndObject/OnEndArray pop a finished
    // subtree off the visitor's open-container stack before storing it into
    // its parent, so for the width of that store it is held by one native
    // local. Wide enough that the parent's storage has to grow at the store.
    const text =
      '{"k0":{"n":0},"k1":{"n":1},"k2":{"n":2},"k3":{"n":3},"k4":{"n":4},' +
      '"k5":{"n":5},"k6":{"n":6},"k7":{"n":7},"k8":{"n":8},"k9":{"n":9},' +
      '"a":[[0],[1],[2],[3],[4],[5],[6],[7],[8],[9]]}';
    const parsed = JSON.parse(text);
    churn();

    for (const i of [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]) {
      expect(parsed["k" + i].n).toBe(i);
      expect(parsed.a[i][0]).toBe(i);
    }
  });

  // Under the default 8 MiB nursery, growing the reviver's parse-record storage
  // from 16,384 to 32,768 entries allocates 256 KiB. Pre-filling the nursery in
  // 128 KiB steps after Goccia.gc() places that growth across the nursery bound
  // deterministically so the value being recorded is moved by a minor
  // collection before it is stored in its parent or returned as the root.
  // Under --gc-verify / --gc-stress (16 KiB nursery), a smaller 64-entry growth
  // hits the same path without verifying a large heap at every collection.
  const isGcStress = hasGoccia && Goccia.build.gcStress;
  const padZeros = (count) => Array(count).fill("0").join(",");
  const identity = (key, value) => value;
  const growthSteps = Array.from({ length: 16 }, (_, n) => n);
  const baseFill = Array.from({ length: 780 }, (_, n) => n);
  const stepFill = Array.from({ length: 16 }, (_, n) => n);
  const stressStepFill = Array.from({ length: 8 }, (_, n) => n);

  const primeNursery = (step) => {
    Goccia.gc();
    let count = 0;
    if (isGcStress) {
      for (const s of growthSteps) {
        if (s >= step) break;
        for (const _ of stressStepFill) {
          count += Array(16).fill(0).length;
        }
      }
      return count;
    }
    for (const _ of baseFill) {
      count += Array(1024).fill(0).length;
    }
    for (const s of growthSteps) {
      if (s >= step) break;
      for (const _ of stepFill) {
        count += Array(1024).fill(0).length;
      }
    }
    return count;
  };

  const runGrowthSweep = (makeText, check) => {
    for (const step of growthSteps) {
      const text = makeText(step);
      primeNursery(step);
      const out = JSON.parse(text, identity);
      check(out, step);
    }
  };

  test("an array property survives a collection while parse records grow", () => {
    const padCount = isGcStress ? 60 : 16380;
    const prefix = '{"p":[' + padZeros(padCount) + '],"a":[1,{"b":"v';
    runGrowthSweep(
      (step) => prefix + step + '"}]}',
      (out, step) => {
        expect(Array.isArray(out.a)).toBe(true);
        expect(out.a[0]).toBe(1);
        expect(out.a[1].b).toBe("v" + step);
      }
    );
  });

  test("a nested object property survives a collection while parse records grow", () => {
    const padCount = isGcStress ? 62 : 16382;
    const prefix = '{"p":[' + padZeros(padCount) + '],"o":{"b":"v';
    runGrowthSweep(
      (step) => prefix + step + '"}}',
      (out, step) => {
        expect(typeof out.o).toBe("object");
        expect(out.o).not.toBeNull();
        expect(out.o.b).toBe("v" + step);
      }
    );
  });

  test("a string property survives a collection while parse records grow", () => {
    const padCount = isGcStress ? 63 : 16383;
    const prefix = '{"p":[' + padZeros(padCount) + '],"s":"val';
    runGrowthSweep(
      (step) => prefix + step + '"}',
      (out, step) => {
        expect(out.s).toBe("val" + step);
      }
    );
  });

  test("the root object survives a collection while parse records grow", () => {
    const padCount = isGcStress ? 63 : 16383;
    const text = '{"p":[' + padZeros(padCount) + "]}";
    runGrowthSweep(
      () => text,
      (out) => {
        expect(typeof out).toBe("object");
        expect(out).not.toBeNull();
        expect(out.p.length).toBe(padCount);
      }
    );
  });

  test("deleting an unvisited property during revival visits it as undefined without source", () => {
    const seen = [];
    const reviver = {
      revive(key, value, context) {
        seen.push(key + ":" + (value === undefined ? "undefined" : typeof value) + ":" + ("source" in context));
        if (key === "a") {
          delete this.b;
          churn();
        }
        return value;
      },
    }.revive;

    const out = JSON.parse('{"a":1,"b":[1,{"x":"y"}],"c":"keep","d":4,"e":"end"}', reviver);
    expect("b" in out).toBe(false);
    expect(out.c).toBe("keep");
    expect(seen).toEqual([
      "a:number:true",
      "b:undefined:false",
      "c:string:true",
      "d:number:true",
      "e:string:true",
      ":object:false",
    ]);
  });

  test("adding a property to the holder during revival does not visit the added property", () => {
    const seen = [];
    const reviver = {
      revive(key, value) {
        seen.push(key);
        if (key === "a") {
          this.added = { fresh: true };
          churn();
        }
        return value;
      },
    }.revive;

    const out = JSON.parse('{"a":1,"b":2,"c":3,"d":4,"e":"end"}', reviver);
    expect(out.added.fresh).toBe(true);
    expect(seen).toEqual(["a", "b", "c", "d", "e", ""]);
  });

  test("replacing an unvisited sibling with an object or array revives the replacement without source", () => {
    const seen = [];
    const reviver = {
      revive(key, value, context) {
        seen.push(key + ":" + (Array.isArray(value) ? "array" : typeof value) + ":" + ("source" in context));
        if (key === "a") {
          this.b = { nested: [10, 20] };
          this.c = [30, { leaf: "ok" }];
          churn();
        }
        return value;
      },
    }.revive;

    const out = JSON.parse('{"a":1,"b":"old","c":2,"d":4,"e":"end"}', reviver);
    expect(out.b.nested).toEqual([10, 20]);
    expect(out.c[1].leaf).toBe("ok");
    expect(seen).toEqual([
      "a:number:true",
      "0:number:false",
      "1:number:false",
      "nested:array:false",
      "b:object:false",
      "0:number:false",
      "leaf:string:false",
      "1:object:false",
      "c:array:false",
      "d:number:true",
      "e:string:true",
      ":object:false",
    ]);
  });

  test("lengthening an array during revival visits only the initial length", () => {
    const seen = [];
    const reviver = {
      revive(key, value) {
        seen.push(key);
        if (key === "0") {
          this.push(99, 100);
          churn();
        }
        return value;
      },
    }.revive;

    const out = JSON.parse('[1,2,3,4,"five"]', reviver);
    expect(out).toEqual([1, 2, 3, 4, "five", 99, 100]);
    expect(seen).toEqual(["0", "1", "2", "3", "4", ""]);
  });

  test("shortening an array during revival visits remaining initial indices as undefined", () => {
    const seen = [];
    const reviver = {
      revive(key, value) {
        seen.push(key + ":" + (value === undefined ? "undefined" : value));
        if (key === "0") {
          this.length = 1;
          churn();
        }
        if (key === "3") {
          return "restored";
        }
        return value;
      },
    }.revive;

    const out = JSON.parse("[10,20,30,40,50]", reviver);
    expect(out.length).toBe(4);
    expect(1 in out).toBe(false);
    expect(out[3]).toBe("restored");
    expect(seen).toEqual(["0:10", "1:undefined", "2:undefined", "3:undefined", "4:undefined", ":10,,,restored"]);
  });

  test("defining a collecting getter on an unvisited sibling revives the getter result", () => {
    let getterCalls = 0;
    const reviver = {
      revive(key, value) {
        if (key === "a") {
          Object.defineProperty(this, "b", {
            enumerable: true,
            configurable: true,
            get() {
              getterCalls += 1;
              churn();
              return { fromGetter: getterCalls };
            },
          });
        }
        return value;
      },
    }.revive;

    const out = JSON.parse('{"a":1,"b":2,"c":3,"d":4,"e":"end"}', reviver);
    expect(getterCalls).toBe(1);
    expect(out.b.fromGetter).toBe(1);
  });

  test("returning new objects, arrays, or undefined from a reviver updates the holder across collections", () => {
    const reviver = (key, value) => {
      if (key === "drop") {
        churn();
        return undefined;
      }
      if (key === "toObj") {
        churn();
        return { wrapped: value };
      }
      if (key === "toArr") {
        churn();
        return [value, value + 1];
      }
      return value;
    };

    const out = JSON.parse('{"drop":1,"toObj":"hi","toArr":5,"keep":[1,{"z":"ok"}],"tail":"last"}', reviver);
    expect("drop" in out).toBe(false);
    expect(out.toObj).toEqual({ wrapped: "hi" });
    expect(out.toArr).toEqual([5, 6]);
    expect(out.keep[1].z).toBe("ok");
  });

  test("throwing from a reviver leaves subsequent JSON.parse calls with source intact", () => {
    expect(() =>
      JSON.parse('{"a":1,"b":[1,{"c":"boom"}],"d":4,"e":"end"}', (key, value) => {
        if (key === "c") {
          churn();
          throw new TypeError("stop at c");
        }
        return value;
      })
    ).toThrow(TypeError);

    const out = JSON.parse('{"x":1.50,"y":2,"z":3,"w":4,"v":[1,{"k":"ok"}]}', (key, value, context) => {
      if (key === "x") {
        return context.source;
      }
      return value;
    });
    expect(out.x).toBe("1.50");
    expect(out.v[1].k).toBe("ok");
  });
});
