const words = new Uint32Array(2);
const view = new DataView(words.buffer);

let seed = 1;
const word = () => {
  seed = (Math.imul(seed, 1664525) + 1013904223) | 0;
  return (seed ^ (seed >>> 15)) >>> 0;
};
const anyDouble = () => {
  view.setUint32(0, word());
  view.setUint32(4, word());
  const value = view.getFloat64(0);
  return Number.isFinite(value) ? value : 1e300;
};
const upTo = (limit) => (word() / 4294967296 - 0.5) * 2 * limit;

// 1,000 arguments, a quarter each: any finite double, -1 to 1, -100 to 100 and -1000 to 1000
const values = Array.from({ length: 1000 }, (_, i) => [anyDouble(), upTo(1), upTo(100), upTo(1000)][i % 4]);

/** FNV-1a over the two 32-bit words of each result of `compute`: one differing bit in 1,000 results changes it. */
export const checksum = (compute) => values.reduce((sum, x, i) => {
  const result = compute(x, values[(i + 7) % values.length]);
  view.setFloat64(0, Number.isNaN(result) ? NaN : result);
  return Math.imul(Math.imul(sum ^ view.getUint32(0), 16777619) ^ view.getUint32(4), 16777619);
}, -2128831035) >>> 0;
