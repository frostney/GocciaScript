// A compiled try's handler pushed in line, and a compiled yield*'s suspension on its short path (its frame's
// handlers saved with it): a recursive walk through yield* inside for-of, a consumer that stops part-way (each
// finally runs once, innermost first), a throw from the inner generator caught by the outer one's catch, return()
// during a yield*, a yield* over an array inside try/finally, registers live across the yield*, a captured
// variable (the long path) with the frame resumed at a new stack position each step, and try blocks nested
// deeper than the handler stack first holds.
let bad = 0;
function check(name, got, want) {
  if (got !== want) {
    bad++;
    if (bad < 10) console.log("bad " + name + ": got " + String(got) + ", want " + String(want));
  }
}

class Dir {
  constructor(depth, width) {
    this.items = new Map();
    for (let i = 0; i < width; i++) {
      if (depth > 0 && i % 2 === 0) this.items.set("d" + i, new Dir(depth - 1, width));
      else this.items.set("f" + i, i);
    }
  }
  * ls() {
    for (const [name, entry] of this.items) yield { name, entry, dir: entry instanceof Dir };
  }
  * files() {
    for (const item of this.ls()) {
      if (item.dir) yield* item.entry.files();
      else yield item;
    }
  }
  * dirs() {
    for (const item of this.ls()) {
      if (!item.dir) continue;
      yield* item.entry.dirs();
      yield item;
    }
  }
}

let log = [];
function* inner(tag, n, throwAt) {
  try {
    for (let i = 0; i < n; i++) {
      if (i === throwAt) throw new Error(tag + i);
      yield tag + i;
    }
  } finally {
    log.push("fi" + tag);
  }
}
function* outer(n, throwAt) {
  const before = "b" + n;            // live across every yield*
  let caught = "";
  try {
    for (const t of ["x", "y"]) {
      try {
        yield* inner(t, n, throwAt);
      } finally {
        log.push("fo" + t);
      }
    }
  } catch (e) {
    caught = e.message;
  }
  yield before + ":" + caught;
}
function* overArray(a) {
  let k = a.length;                  // live across the yield*
  try {
    yield* a;
  } finally {
    log.push("fa" + k);
  }
  yield "k" + k;
}
function* captured(n) {
  let c = 0;
  const bump = () => ++c;            // an open upvalue in the frame: the long path
  try {
    yield* inner("c", n, -1);
  } finally {
    bump();
  }
  yield "c" + c;
}

// a captured variable again, each step taken by a for-of one call deeper than the last, so the frame resumes at
// another stack position each time: a closure still bound to the old one would count in the wrong place
function* capturedMoving() {
  let c = 0;
  const bump = () => ++c;
  try {
    yield* inner("m", 2, -1);
  } finally {
    bump();
  }
  yield "c" + c;
  bump();
  yield "d" + c;
}
function walk(g, depth, out) {
  for (const v of g) {
    out.push(v);
    walk(g, depth + 1, out);
    return;
  }
}

// a try in every frame of a recursion deeper than the handler stack starts with
function deep(n) {
  try {
    if (n === 0) throw new Error("bottom");
    return deep(n - 1) + 1;
  } catch (e) {
    if (n === 0 || n % 50 !== 0) throw e;
    return n * 1000;
  } finally {
    log.length = 0;
  }
}

function tryLoop(n) {
  let s = 0;
  for (let i = 0; i < n; i++) {
    const keep = i * 3;
    try {
      if (i % 7 === 3) throw i;
      s += 1;
    } catch (e) {
      s += e + keep;
    }
  }
  return s;
}

const root = new Dir(3, 4);
let wantFiles = 0, wantDirs = 0;
{
  const count = (d) => {
    for (const v of d.items.values()) {
      if (v instanceof Dir) { wantDirs++; count(v); } else wantFiles++;
    }
  };
  count(root);
}

for (let round = 0; round < 2000; round++) {
  let nf = 0, sum = 0;
  for (const f of root.files()) { nf++; sum += f.entry; }
  check("files", nf, wantFiles);
  let nd = 0;
  for (const d of root.dirs()) { if (d.dir) nd++; }
  check("dirs", nd, wantDirs);

  // all the way through
  log = [];
  let s = "";
  for (const v of outer(2, -1)) s += v + ",";
  check("through", s, "x0,x1,y0,y1,b2:,");
  check("through log", log.join(" "), "fix fox fiy foy");

  // stopped part-way: the inner, then the outer finally
  log = [];
  s = "";
  for (const v of outer(3, -1)) { s += v; if (v === "y1") break; }
  check("break", s, "x0x1x2y0y1");
  check("break log", log.join(" "), "fix fox fiy foy");

  // the inner throws: both finallys, then the outer's catch
  log = [];
  s = "";
  for (const v of outer(3, 1)) s += v + ",";
  check("throw", s, "x0,b3:x1,");
  check("throw log", log.join(" "), "fix fox");

  // return() during the yield*
  log = [];
  const g = outer(2, -1);
  g.next();
  const r = g.return("R");
  check("return value", r.value, "R");
  check("return done", r.done, true);
  check("return log", log.join(" "), "fix fox");

  // yield* over an array in try/finally, with a break
  log = [];
  s = "";
  for (const v of overArray([1, 2, 3])) s += v;
  check("array", s, "123k3");
  check("array log", log.join(" "), "fa3");
  log = [];
  for (const v of overArray([4, 5])) { if (v === 4) break; }
  check("array break log", log.join(" "), "fa2");

  // a captured variable
  log = [];
  s = "";
  for (const v of captured(2)) s += v;
  check("captured", s, "c0c1c1");
  const moved = [];
  walk(capturedMoving(), 0, moved);
  check("captured moving", moved.join(""), "m0m1c1d2");

  if (round % 100 === 0) check("deep", deep(220), 50000 + 170);
  check("tryLoop", tryLoop(30), 26 + 12 + 40 + 68 + 96);
}
console.log(bad === 0 ? "ok 2000" : "FAILED " + bad);
