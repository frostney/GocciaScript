// A collection sets each frame's dead registers undefined (Goccia.GCLive.inc): those no instruction reads again from
// the frame's PC. Here each value lives only along a path that liveness must follow (a handler, a finally, a loop's
// back edge, a resumption, an iterator's close, an inner try's handler, a call's receiver while its arguments
// allocate, an element's receiver the optimizing tier reads from the register it was moved from), so a register taken
// for dead turns into undefined and a check below fails. engine.yml runs it with --gc-stress, a collection at every
// allocation, in each tier. The stress sweep verifies the heap at each collection of a small nursery instead: both
// together take over ten minutes a size.
// Each function runs 1,100 times, past the optimizing tier's threshold (OPT_HOT, 1,000 calls) as well as the JIT's,
// so each tier it reaches runs it under collection. Prints ok.
const fresh = (n) => ({ n, list: [n, n + 1] });
const thrower = () => { fresh(0); throw new Error("x"); };
let failures = 0;
const check = (got, want, what) => { if (got !== want) { failures++; console.log("BAD", what, got, want); } };

function viaCatch(i) {
  const kept = fresh(i);
  try { fresh(1); thrower(); } catch (error) { return kept.n + error.message.length; }
  return -1;
}
function viaFinally(i) {
  const kept = fresh(i);
  let out = 0;
  try { out = fresh(2).n; } finally { out += kept.list[1]; }
  return out;
}
function viaFinallyReturn(i) {
  const kept = fresh(i);
  try { return fresh(3).n; } finally { kept.n += 1; fresh(4); }
}
function viaBackEdge(i) {
  const kept = fresh(i);
  let sum = 0;
  for (let k = 0; k < 4; k++) {
    fresh(k);
    if (k === 3) sum += kept.n;
  }
  return sum;
}
function* gen(i) {
  const kept = fresh(i);
  yield fresh(5).n;
  fresh(6);
  yield kept.list[0];
}
function viaGenerator(i) {
  const it = gen(i);
  it.next();
  fresh(7);
  return it.next().value;
}
async function viaAwait(i) {
  const kept = fresh(i);
  await fresh(8);
  fresh(9);
  return kept.n;
}
function viaClose(i) {
  const kept = fresh(i);
  let closed = 0;
  const iterable = {
    [Symbol.iterator]() {
      let k = 0;
      return { next: () => ({ value: fresh(k++), done: false }), return: () => { closed = kept.n; fresh(10); return {}; } };
    },
  };
  for (const value of iterable) { fresh(value.n); break; }
  return closed;
}
// an inner loop's close handler runs inside the outer loop's: while it calls return(), the outer iterator is live
function closing(log) {
  let k = 0;
  return {
    [Symbol.iterator]() { return this; },
    next: () => ({ value: fresh(k++), done: false }),
    return: () => { fresh(11); log.closed++; return {}; },
  };
}
function viaInnerHandler(i) {
  const log = { closed: 0 };
  try {
    for (const outer of closing(log)) { for (const inner of closing(log)) { try { thrower(); } finally { fresh(12); } } }
  } catch (error) { fresh(13); }
  return log.closed + i;
}
function* nestedGen(log) {
  for (const outer of closing(log)) { for (const inner of closing(log)) { try { yield inner.n; } finally { fresh(14); } } }
}
function viaGeneratorReturn(i) {
  const log = { closed: 0 };
  for (const n of nestedGen(log)) { if (n === 1) break; }
  return log.closed + i;
}
function viaReceiver(i) {
  const target = { base: i, add(a, b) { return this.base + a.n + b.n; } };
  return target.add(fresh(1), fresh(2));
}
function viaCompound(i) {
  const holder = { n: i };
  holder.n += fresh(1).n + fresh(2).n;
  return holder.n;
}
function viaDefault(i) {
  const source = { a: undefined, b: fresh(i) };
  const { a = fresh(20), b } = source;
  return a.n + b.n;
}
function viaSwitch(i) {
  const kept = fresh(i);
  switch (fresh(i % 2).n) {
    case 0: fresh(30);
    case 1: return kept.n + 1;
  }
  return -1;
}
function viaClosure(i) {
  const kept = fresh(i);
  const read = () => kept.n;
  fresh(40);
  return read();
}
function viaArguments(a) {
  fresh(50);
  return arguments[0].n;
}
function viaDeopt(i, x) {
  const kept = fresh(i);
  let sum = 0;
  for (let k = 0; k < 30; k++) sum += k < 29 ? k : x + fresh(k).n;
  return sum + kept.n;
}
class Base { constructor(v) { this.v = v; } }
class Derived extends Base { constructor(v) { const kept = fresh(v); super(fresh(v).n); this.w = kept.n; } }
function viaConstruct(i) {
  const d = new Derived(i);
  return d.v + d.w;
}
// a compiled generator suspends with its frame's PC at the yield: saving the frame allocates
function* genCaptured(o) {
  let v = 1;
  const f = () => v;
  const k = o.inner;
  yield k.n;
  yield k.n + f();
}
function viaCapturedGenerator(i) {
  let sum = 0;
  for (const x of genCaptured({ inner: fresh(i) })) sum += x;
  return sum;
}
// an element read after the loop, from a local the bytecode last reads in the move before the index: the optimizing
// tier reads the element through the register the receiver was moved from only where a collection keeps it
function viaElementAfterLoop(i, p) {
  const table = p.table;
  let s = 0;
  for (let k = 0; k < 4; k++) s += table[k];
  return s + table[(fresh(i), 2)];
}
// an instruction's register keeps its old value until the instruction's last step, its write: a value written there
// before the instruction's last allocation would be cleared (#3733). Each binding below gets its next value on a back
// edge, from an instruction that allocates or calls
function viaRebinding(i) {
  const text = "text" + i;
  const holder = { get made() { return fresh(i); }, 7: fresh(i) };
  const converted = { valueOf() { fresh(60); return i; }, toString() { fresh(61); return "s" + i; } };
  const answers = new Proxy(holder, { has: () => { fresh(62); return true; }, deleteProperty: () => { fresh(63); return true; } });
  class Kind { static [Symbol.hasInstance]() { fresh(64); return true; } }
  let sum = 0;
  for (let k = 0; k < 3; k++) {
    const joined = text + k;
    const filled = `${converted}-${k}`;
    const made = holder.made;
    const element = holder[k + 7] ?? made;
    const array = [k, made.n];
    const object = { k, array };
    const negated = -converted;
    const less = converted < fresh(65).n;
    const present = k in answers;
    const removed = delete answers[k];
    const instance = holder instanceof Kind;
    const pattern = /a+/g;
    const read = () => [joined, filled, made, element, array, object];
    sum += joined.length - text.length + filled.length - converted.toString().length + made.n + element.n + array[1];
    sum += object.array[0] - k - negated + (present && removed && instance && pattern.global && typeof less === "boolean");
    sum += read().length;
  }
  return sum;
}
// a closure's captures are read one by one, each making the variable's cell
function viaManyCaptures(i) {
  let a = i, b = 1, c = 1, d = 1, e = 1, f = 1, g = 1, h = 1, j = 1;
  let k = 1, l = 1, m = 1, n = 1, o = 1, p = 1, q = 1, r = 1, s = 1;
  let sum = 0;
  for (let t = 0; t < 2; t++) {
    const total = () => a + b + c + d + e + f + g + h + j + k + l + m + n + o + p + q + r + s;
    sum += total();
  }
  return sum;
}
function viaHeldAcrossThrow(i) {
  const holder = { get made() { fresh(66); throw fresh(1); } };
  let value = fresh(i);
  try { value = holder.made; } catch (error) { return value.n + error.n; }
  return -1;
}
function* freshItems(i) { yield fresh(i); yield fresh(i + 1); fresh(67); }
function viaLastItem(i) {
  let last = fresh(0);
  for (last of freshItems(i)) fresh(68);
  return last.n;
}
function viaKeys(i) {
  let sum = i;
  for (let k = 0; k < 2; k++) for (const key in { a: fresh(k), b: k }) sum += key.length;
  return sum;
}
function* delegated(i) { const kept = fresh(i); yield* freshItems(i); return kept; }
function viaDelegation(i) {
  let sum = 0;
  for (const item of delegated(i)) sum += item.n;
  const steps = delegated(i);
  sum += steps.next().value.n + steps.next().value.n + steps.next().value.n;
  return sum;
}
const plainTable = { table: [10, 20, 30, 40] };
const typedTable = { table: new Int32Array([10, 20, 30, 40]) };

let asyncSum = 0;
const TURNS = 1100;
for (let i = 0; i < TURNS; i++) {
  check(viaCatch(i), i + 1, "catch");
  check(viaFinally(i), 2 + i + 1, "finally");
  check(viaFinallyReturn(i), 3, "finally return");
  check(viaBackEdge(i), i, "back edge");
  check(viaGenerator(i), i, "generator");
  viaAwait(i).then((n) => { asyncSum += n; });
  check(viaClose(i), i, "iterator close");
  check(viaInnerHandler(i), 2 + i, "inner handler");
  check(viaGeneratorReturn(i), 2 + i, "generator return through an inner handler");
  check(viaReceiver(i), i + 3, "receiver");
  check(viaCompound(i), i + 3, "compound");
  check(viaDefault(i), 20 + i, "default");
  check(viaSwitch(i), i + 1, "switch");
  check(viaClosure(i), i, "closure");
  check(viaArguments(fresh(i)), i, "arguments");
  check(viaDeopt(i, i < TURNS - 5 ? 1 : 1.5), 406 + (i < TURNS - 5 ? 1 : 1.5) + 29 + i, "deopt");
  check(viaConstruct(i), 2 * i, "construct");
  check(viaCapturedGenerator(i), 2 * i + 1, "generator with a captured local");
  check(viaElementAfterLoop(i, plainTable), 130, "an array's element after a loop");
  check(viaElementAfterLoop(i, typedTable), 130, "a typed array's element after a loop");
  check(viaRebinding(i), 3 * (1 + 2 + 3 * i + i + 1 + 6), "rebinding");
  check(viaManyCaptures(i), 2 * (i + 17), "many captures");
  check(viaHeldAcrossThrow(i), i + 1, "a value held across a throw");
  check(viaLastItem(i), i + 1, "a loop's last item");
  check(viaKeys(i), i + 4, "for-in");
  check(viaDelegation(i), 5 * i + 2, "yield*");
}
Promise.resolve().then(() => Promise.resolve()).then(() => {
  check(asyncSum, (TURNS * (TURNS - 1)) / 2, "await");
  if (failures === 0) console.log("ok");
});
