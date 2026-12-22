// Objects an optimized region allocates and keeps virtual (allocation sinking: never allocated while only its own
// field accesses reach them), in hot loops like raytrace's vector and color code: their fields read back, an exit
// while one is live (the object made there with the fields it has, every register holding it the same object),
// methods and class fields, a setter added to the prototype after the add stores were compiled, a register that
// held one reused for a number, an object chosen at a join, a loop-carried object, and a double field read from a
// receiver not known when compiled.
"use strict";
let bad = 0;
function check(label, got, want) {
  if (got !== want) {
    bad++;
    if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want));
  }
}

class Vec {
  constructor(x, y, z) { this.x = x; this.y = y; this.z = z; }
  add(o) { return new Vec(this.x + o.x, this.y + o.y, this.z + o.z); }
  scale(k) { return new Vec(this.x * k, this.y * k, this.z * k); }
  dot(o) { return this.x * o.x + this.y * o.y + this.z * o.z; }
}

const N = 60000;

// fields read back through methods (temporaries that never leave the loop)
function sumDots(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const a = new Vec(i, i + 1, i + 2);
    const b = a.add(a).scale(0.5);
    s += b.dot(a);
  }
  return s;
}
function dotsWant(n) {
  let s = 0;
  for (let i = 0; i < n; i++) s += i * i + (i + 1) * (i + 1) + (i + 2) * (i + 2);
  return s;
}
check("dots", sumDots(N), dotsWant(N));

// an exit while two registers hold the object: the int add's guard fails on the double at the end, after a store
// through one alias; the interpreter then stores through the other and reads through the first
function aliasExit(ks) {
  let s = 0;
  for (let i = 0; i < ks.length; i++) {
    const v = new Vec(i, 2 * i, 3);
    const w = v;
    w.y = i + 1;
    const k = ks[i] + 0;
    w.z = 7;
    s += v.x + v.y + v.z + k;
  }
  return s;
}
const ks = [];
for (let i = 0; i < N; i++) ks.push(1);
check("alias warm", aliasExit(ks), (N - 1) * N + N + 7 * N + N);
ks.push(1.5);
check("alias exit", aliasExit(ks), (N * (N + 1)) + (N + 1) + 7 * (N + 1) + N + 1.5);

// the object escapes only past an exit: returned when an element is no number
function escapeAtExit(xs) {
  let s = 0;
  for (let i = 0; i < xs.length; i++) {
    const v = new Vec(i, i + 1, 5);
    if (typeof xs[i] !== "number") return v;
    s += v.y + v.z + xs[i];
  }
  return s;
}
const xs = [];
for (let i = 0; i < N; i++) xs.push(i % 7);
let want = 0;
for (let i = 0; i < N; i++) want += i + 1 + 5 + (i % 7);
check("escape warm", escapeAtExit(xs), want);
xs[N - 3] = "s";
const got = escapeAtExit(xs);
check("escape kind", got instanceof Vec, true);
check("escape x", got.x, N - 3);
check("escape y", got.y, N - 2);
check("escape z", got.z, 5);

// class fields (define stores) and a field read as a double while it holds an int
class Particle {
  mass = 2;
  charge = -1;
  constructor(p) { this.p = p; }
  energy() { return this.mass * this.p * this.p * 0.5 + this.charge; }
}
function energies(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const q = new Particle(i % 10);
    s += q.energy();
  }
  return s;
}
let ewant = 0;
for (let i = 0; i < N; i++) ewant += (i % 10) * (i % 10) - 1;
check("fields", energies(N), ewant);

// a setter added to the prototype after the add stores ran compiled: the add of b now runs it, the object made
// before that store
function Pt(a, b) { this.a = a; this.b = b; }
function sumPts(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const p = new Pt(i, 1);
    s += p.a + p.b;
  }
  return s;
}
check("pts warm", sumPts(N), (N - 1) * N / 2 + N);
let sets = 0;
Object.defineProperty(Pt.prototype, "b", { set(v) { sets += v; }, get() { return 3; }, configurable: true });
check("pts setter", sumPts(1000), 999 * 1000 / 2 + 3000);
check("pts sets", sets, 1000);

// a register that held a virtual object reused for a number, live at an exit: it keeps the number
function reuse(ys) {
  let s = 0;
  for (let i = 0; i < ys.length; i++) {
    let t = new Vec(i, 1, 1);
    s += t.x;
    t = i * 2;
    const y = ys[i] + 0;
    s += t + y;
  }
  return s;
}
const ys = [];
for (let i = 0; i < N; i++) ys.push(0);
check("reuse warm", reuse(ys), 3 * (N - 1) * N / 2);
ys.push(0.5);
check("reuse exit", reuse(ys), 3 * N * (N + 1) / 2 + 0.5);

// tagged fields (an object and null): read back after the register the reference came from is reassigned, and
// across an exit while the object is live (its field then the object it was given)
class Link {
  constructor(target, n) { this.target = target; this.n = n; this.next = null; }
}
const targets = [];
for (let i = 0; i < 16; i++) targets.push({ v: i * 3 });
function links(ws) {
  let s = 0;
  for (let i = 0; i < ws.length; i++) {
    let t = targets[i & 15];
    const l = new Link(t, i);
    t = targets[(i + 1) & 15];
    const w = ws[i] + 0;
    s += l.target.v + l.n + (l.next === null ? 1 : 0) + t.v + w;
  }
  return s;
}
function linksWant(ws) {
  let s = 0;
  for (let i = 0; i < ws.length; i++) s += (i & 15) * 3 + i + 1 + ((i + 1) & 15) * 3 + ws[i];
  return s;
}
const lw = [];
for (let i = 0; i < N; i++) lw.push(2);
check("links warm", links(lw), linksWant(lw));
lw.push(0.25);
check("links exit", links(lw), linksWant(lw));


// an object chosen at a join (its fields phis), then an exit after the join: the interpreter reads its fields
function joinPick(zs) {
  let s = 0;
  for (let i = 0; i < zs.length; i++) {
    let v = new Vec(i, 1, 2);
    if ((i & 1) === 0) v = new Vec(2 * i, 3, 4);
    const z = zs[i] + 0;
    s += v.x + v.y + v.z + z;
  }
  return s;
}
const zs = [];
for (let i = 0; i < N; i++) zs.push(0);
function joinWant(n, last) {
  let s = 0;
  for (let i = 0; i < n; i++) s += (i & 1) === 0 ? 2 * i + 7 : i + 3;
  return s + last;
}
check("join warm", joinPick(zs), joinWant(N, 0));
zs.push(0.5);
check("join exit", joinPick(zs), joinWant(N + 1, 0.5));

// a loop-carried object (new each iteration, its fields loop phis), returned after the loop and at an exit inside
// it; a temporary that held a copy of it holds a number at the join (the test's i & 3)
class Col {
  red = 0;
  green = 0;
  blue = 0;
  constructor(r, g, b) { this.red = r; this.green = g; this.blue = b; }
  static add(a, b) { return new Col(a.red + b.red, a.green + b.green, a.blue + b.blue); }
  static addScalar(c, s) { return new Col(c.red + s, c.green + s, c.blue + s).limit(); }
  // longer than a method guessed from its prototype alone: inlined through the new that made its receiver
  limit() {
    this.red = this.red > 0 ? (this.red > 1 ? 1 : this.red) : 0;
    this.green = this.green > 0 ? (this.green > 1 ? 1 : this.green) : 0;
    this.blue = this.blue > 0 ? (this.blue > 1 ? 1 : this.blue) : 0;
    return this;
  }
}
function shade(n, k, ws) {
  let color = new Col(0.125, 0.25, 0.375);
  for (let i = 0; i < n; i++) {
    if ((i & 3) === k) color = Col.addScalar(color, 0.0625);
    const w = ws[i] + 0;
    color = Col.add(color, new Col(w, 2 * w, 0.0078125));
  }
  return color.limit();
}
function shadeWant(n, k, ws) {
  let r = 0.125, g = 0.25, b = 0.375;
  const lim = (x) => (x > 0 ? (x > 1 ? 1 : x) : 0);
  for (let i = 0; i < n; i++) {
    if ((i & 3) === k) { r = lim(r + 0.0625); g = lim(g + 0.0625); b = lim(b + 0.0625); }
    const w = ws[i] + 0;
    r += w; g += 2 * w; b += 0.0078125;
  }
  return lim(r) + 10 * lim(g) + 100 * lim(b);
}
const ws = [];
for (let i = 0; i < 40; i++) ws.push(0);
let sg = 0, sw = 0;
for (let r = 0; r < 4000; r++) {
  const c = shade(40, r & 3, ws);
  sg += c.red + 10 * c.green + 100 * c.blue;
  sw += shadeWant(40, r & 3, ws);
}
check("loop warm", sg, sw);
ws[37] = -0.5;
const c2 = shade(40, 1, ws);
check("loop exit", c2.red + 10 * c2.green + 100 * c2.blue, shadeWant(40, 1, ws));
check("loop exit kind", c2 instanceof Col, true);

// a double field read where the receiver is not known when compiled (a loop's object), then a string in it: the
// double read's guard fails and the value is the string
class Box { constructor(v) { this.v = v; } }
function sumBoxes(bs) {
  let b = bs[0];
  let s = "";
  let t = 0;
  for (let i = 1; i < bs.length; i++) {
    const v = b.v;
    if (typeof v === "number") t += v; else s += v;
    b = bs[i];
  }
  return t + ":" + s;
}
const bs = [];
for (let i = 0; i < 2000; i++) bs.push(new Box(i + 0.5));
function boxesWant(bs) {
  let s = "";
  let t = 0;
  for (let i = 0; i < bs.length - 1; i++) if (typeof bs[i].v === "number") t += bs[i].v; else s += bs[i].v;
  return t + ":" + s;
}
check("box warm", sumBoxes(bs), boxesWant(bs));
bs[100] = new Box("x");
check("box string", sumBoxes(bs), boxesWant(bs));
// a ?. or ?? test on an object the loop makes: the test reads the object itself, so it stays allocated
function nullishTests(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const v = { x: i, y: 1 };
    s += (v?.x ?? 0) + v.y;
    const w = v ?? { x: -1000000, y: 0 };
    s += w.x;
  }
  return s;
}
function nullishWant(n) { return 2 * (n * (n - 1) / 2) + n; }
for (let k = 0; k < 200; k++) check("nullish", nullishTests(3000), nullishWant(3000));
console.log(bad === 0 ? "ok" : "FAILED " + bad);
