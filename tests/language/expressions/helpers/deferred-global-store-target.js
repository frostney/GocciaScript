if (typeof Goccia !== "undefined") {
  Goccia.gc();
}
let total = 0;
for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
  const scratch = { a: i * 7.5, b: [i, i + 1], c: "x" + i };
  total += scratch.a + scratch.b[0];
}
Object.defineProperty(globalThis, "__gocciaDeferredGlobalStoreTarget", {
  value: null,
  writable: true,
  enumerable: true,
  configurable: true,
});
export const __gocciaDeferredGlobalStoreTarget = total;
