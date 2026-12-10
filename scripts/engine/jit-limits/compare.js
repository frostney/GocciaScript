let c = 0;
const w = { valueOf() { c++; return c % 5; } };
let hits = 0;
for (let i = 0; i < 600; i++) {
  const x = i % 9;
  if (x == w) hits++;
  if (x < w) hits = hits + 2;
  if (x === 4) hits = hits - 1;
  let y = !x;
  hits = y ? hits + 3 : hits;
  if (i % 97 === 0) console.log(i + " " + hits + " " + c);
}
console.log("done " + hits + " " + c);
