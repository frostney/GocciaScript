function fib(n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }
const mk = (k) => { let c = 0; return () => { c = c + k; return c; }; };
let total = 0;
for (let i = 0; i < 18; i++) {
  const g = mk(i);
  for (let j = 0; j < 20; j++) total = total + g();
  total = total + fib(i % 15);
  console.log(i + ":" + total);
}
class P { constructor(x) { this.x = x; } get d() { return this.x * 2; } m(y) { return this.x + y; } }
let ps = 0;
for (let i = 0; i < 300; i++) { const p = new P(i); ps = ps + p.d + p.m(i); if (i % 60 === 0) console.log("p" + ps); }
console.log("done " + total + " " + ps);
