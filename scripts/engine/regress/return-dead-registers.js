// a return sets StackTop to the end of its caller's registers, which can be below the end of a frame further out:
// f (many registers) calls s (few) low in its registers, s calls d (many), whose young objects land in f's dead
// registers past s's end. d returns (StackTop at s's end), s's loop collects without scanning them, and s's return
// raises StackTop over them again: f's loop then collected stale pointers (#2325, TextDecoder.prototype.decode
// called from Response.prototype.text). Without --gc-stress, which allocates every cell at the nursery's start,
// where a stale pointer meets a live cell. Prints ok.
function d(a) {
  const o1 = { a }, o2 = { o1 }, o3 = { o2 }, o4 = { o3 }, o5 = { o4 }, o6 = { o5 }, o7 = { o6 }, o8 = { o7 };
  const o9 = { o8 }, o10 = { o9 }, o11 = { o10 }, o12 = { o11 }, o13 = { o12 }, o14 = { o13 }, o15 = { o14 };
  return o15.o14.o13 !== undefined;
}
function s(a) {
  d(a);
  let k = 0;
  while (k < 400) k = [k + 1][0];
  return [a];
}
function f(i) {
  const r = s(i);
  let k = 0;
  while (k < 400) k = [k + 1][0];
  const x = [i, i + 1, i + 2, i + 3, i + 4, i + 5, i + 6, i + 7, i + 8, i + 9, i + 10, i + 11, i + 12, i + 13, i + 14,
    i + 15, i + 16, i + 17, i + 18, i + 19, i + 20, i + 21, i + 22, i + 23, i + 24, i + 25, i + 26, i + 27, i + 28];
  return r[0] + x.length;
}
let n = 0;
for (let i = 0; i < 300; i++) n += f(i);
if (n !== (300 * 299) / 2 + 300 * 29) throw new Error("bad " + n);
console.log("ok");
