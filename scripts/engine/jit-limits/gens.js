function* g(n) { for (let i = 0; i < n; i++) { const v = i * i; yield v + 1; } }
let s = 0;
for (let r = 0; r < 30; r++) {
  for (const v of g(40)) { s = s + v; }
  const arr = [...g(10)];
  s = s + arr.length;
  if (r % 4 === 0) console.log(r + " " + s);
}
let u = 0;
const add = () => { u = u + 1; return u; };
for (let i = 0; i < 2000; i++) { u = u ^ (i << 1); add(); if ((u & 255) === 3) console.log("u" + u); }
console.log("done " + s + " " + u);
