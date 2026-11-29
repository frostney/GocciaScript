// an await whose PromiseResolve throws (the awaited promise's constructor getter allocates, then throws) is thrown
// into the async function or async generator at once: AsyncStep and AsyncGenResume resumed it again with the
// generator object read before the body ran and the getter allocated, so after a collection they followed a moved
// cell (an access violation under a 16 KB nursery, and nothing printed at the default one). Prints ok.
let caught = 0;
function throwing() {
  const t = [];
  for (const k of Array(300).keys()) t.push({ k });
  throw new Error("ctor");
}
const f = async (i) => {
  const p = Promise.resolve(i);
  Object.defineProperty(p, "constructor", { get: throwing });
  try { await p; } catch (e) { if (e.message === "ctor") caught++; }
};
const gen = { async *g(i) {
  const p = Promise.resolve(i);
  Object.defineProperty(p, "constructor", { get: throwing });
  try { await p; } catch (e) { if (e.message === "ctor") caught++; }
} };
const main = async () => {
  for (const i of Array(300).keys()) { await f(i); await gen.g(i).next(); }
  if (caught !== 600) throw new Error("bad " + caught);
  console.log("ok");
};
main();
