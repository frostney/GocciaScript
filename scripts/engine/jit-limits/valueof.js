let n = 0;
const o = { valueOf() { n++; console.log("v" + n); return n & 7; } };
let acc = 0;
for (let i = 0; i < 400; i++) {
  let a = i * 3;
  let b = a + 1;
  acc = acc + (b - o) * 2;
  if (i % 37 === 0) console.log("i" + i + " " + acc);
  let c = acc < o;
  acc = c ? acc + 1 : acc - 1;
}
console.log("done " + acc + " " + n);
