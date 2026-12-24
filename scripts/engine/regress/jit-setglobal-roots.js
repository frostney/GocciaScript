// Strict-mode JIT global store (JH_SetGlobal) must keep its RHS value rooted across InheritedHasV when a Proxy
// has trap on globalThis's prototype chain triggers a garbage collection (#3160). Prints ok.
"use strict";

const orig = Object.getPrototypeOf(globalThis);
let bad = 0;
let blockBad = 0;
function check(what, ok) {
  if (!ok) {
    bad++;
    blockBad++;
    console.log("FAIL", what);
  }
}

let sink = null;
function collectAndChurn() {
  if (typeof GocciaHost !== "undefined") GocciaHost.gc();
  const count = typeof GocciaHost !== "undefined" ? 120 : 4000;
  for (let i = 0; i < count; i++) {
    sink = { a: i, b: i + 1, c: "x" + i };
  }
}

// 1. Direct own property creation on globalThis after Proxy has trap collects (all young cell kinds)
{
  blockBad = 0;
  const proxy = new Proxy({}, {
    has(_target, prop) {
      if (prop === "gSetTarget") {
        collectAndChurn();
        return true;
      }
      return false;
    },
  });
  const store = (x) => { gSetTarget = x; };
  Object.setPrototypeOf(globalThis, proxy);
  try {
    for (let i = 0; i < 40; i++) {
      delete globalThis.gSetTarget;
      const obj = { tag: "ok", n: i };
      store(obj);
      check("obj-" + i, globalThis.gSetTarget === obj && globalThis.gSetTarget.tag === "ok" && globalThis.gSetTarget.n === i);

      delete globalThis.gSetTarget;
      const str = "val-" + i + "-" + "s".repeat(16);
      store(str);
      check("str-" + i, globalThis.gSetTarget === str);

      delete globalThis.gSetTarget;
      const arr = [i, i + 1];
      store(arr);
      check("arr-" + i, globalThis.gSetTarget === arr && globalThis.gSetTarget[0] === i && globalThis.gSetTarget[1] === i + 1);

      delete globalThis.gSetTarget;
      const big = BigInt(i) + (1n << 80n);
      store(big);
      check("big-" + i, globalThis.gSetTarget === big);

      delete globalThis.gSetTarget;
      const fn = () => i;
      store(fn);
      check("fn-" + i, globalThis.gSetTarget === fn && globalThis.gSetTarget() === i);

      if (blockBad > 0) break;
    }
    collectAndChurn();
    check("post-gc-live", typeof globalThis.gSetTarget === "function" && globalThis.gSetTarget() === 39);
  } finally {
    delete globalThis.gSetTarget;
    Object.setPrototypeOf(globalThis, orig);
  }
}

// 2. Proxy set trap and inherited setter behind a collecting Proxy has trap
{
  blockBad = 0;
  let proxyVal = null;
  const proxy = new Proxy({}, {
    has(_target, prop) {
      if (prop === "gProxySet") {
        collectAndChurn();
        return true;
      }
      return false;
    },
    set(_target, prop, value) {
      if (prop === "gProxySet") {
        proxyVal = value;
        return true;
      }
      return false;
    },
  });
  const store = (x) => { gProxySet = x; };
  Object.setPrototypeOf(globalThis, proxy);
  try {
    for (let i = 0; i < 40; i++) {
      proxyVal = null;
      const obj = { tag: "pset", n: i };
      store(obj);
      check("proxy-set-" + i, proxyVal === obj && proxyVal.tag === "pset" && proxyVal.n === i);
      if (blockBad > 0) break;
    }
  } finally {
    delete globalThis.gProxySet;
    Object.setPrototypeOf(globalThis, orig);
  }
}

{
  blockBad = 0;
  let setterVal = null;
  const base = {};
  Object.defineProperty(base, "gChainSetter", {
    set(v) { setterVal = v; },
    configurable: true,
  });
  const proxy = new Proxy(base, {
    has(target, prop) {
      if (prop === "gChainSetter") collectAndChurn();
      return Reflect.has(target, prop);
    },
  });
  const store = (x) => { gChainSetter = x; };
  Object.setPrototypeOf(globalThis, Object.create(proxy));
  try {
    for (let i = 0; i < 40; i++) {
      setterVal = null;
      const obj = { tag: "chain", n: i };
      store(obj);
      check("chain-setter-" + i, setterVal === obj && setterVal.tag === "chain" && setterVal.n === i);
      if (blockBad > 0) break;
    }
  } finally {
    delete globalThis.gChainSetter;
    Object.setPrototypeOf(globalThis, orig);
  }
}

// 3. Proxy has trap defines an own setter on globalThis while collecting
{
  blockBad = 0;
  let ownVal = null;
  const proxy = new Proxy({}, {
    has(_target, prop) {
      if (prop === "gDefInHas") {
        collectAndChurn();
        Object.defineProperty(globalThis, "gDefInHas", {
          set(v) { ownVal = v; },
          configurable: true,
        });
        return true;
      }
      return false;
    },
  });
  const store = (x) => { gDefInHas = x; };
  Object.setPrototypeOf(globalThis, proxy);
  try {
    for (let i = 0; i < 40; i++) {
      delete globalThis.gDefInHas;
      ownVal = null;
      const obj = { tag: "def", n: i };
      store(obj);
      check("def-in-has-" + i, ownVal === obj && ownVal.tag === "def" && ownVal.n === i);
      if (blockBad > 0) break;
    }
  } finally {
    delete globalThis.gDefInHas;
    Object.setPrototypeOf(globalThis, orig);
  }
}

// 4. Neighbouring behaviour: has=false throws ReferenceError, throwing has propagates
{
  blockBad = 0;
  const err = new TypeError("has-boom");
  let doThrow = false;
  const proxy = new Proxy({}, {
    has(_target, prop) {
      if (prop === "gMissing") {
        collectAndChurn();
        if (doThrow) throw err;
        return false;
      }
      return false;
    },
  });
  const store = (x) => { gMissing = x; };
  Object.setPrototypeOf(globalThis, proxy);
  try {
    for (let i = 0; i < 40; i++) {
      let caught = null;
      try { store({ n: i }); } catch (e) { caught = e; }
      check("missing-ref-" + i, caught instanceof ReferenceError);
      if (blockBad > 0) break;
    }
    blockBad = 0;
    doThrow = true;
    for (let i = 0; i < 40; i++) {
      let caught = null;
      try { store({ n: i }); } catch (e) { caught = e; }
      check("missing-throw-" + i, caught === err);
      if (blockBad > 0) break;
    }
  } finally {
    delete globalThis.gMissing;
    Object.setPrototypeOf(globalThis, orig);
  }
}

console.log(bad === 0 ? "ok" : "FAIL " + bad);
