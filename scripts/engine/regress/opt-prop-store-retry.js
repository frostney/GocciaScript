// A property store whose optimized guard failed as an add (past the object's inline capacity) and that later only
// stores into the property, inlined into a hot loop (ai-astar's cleanNode): the values it stores, a store site that
// sees two shapes (its retried guard fails again), a frozen object reaching the loop (the store throws), and a
// property made an accessor on one object (its setter runs).
"use strict";
let bad = 0;
function check(label, got, want) {
  if (got !== want) {
    bad++;
    if (bad < 10) console.log("bad " + label + " got " + String(got) + " want " + String(want));
  }
}

function GridNode(x, y, w) { this.x = x; this.y = y; this.weight = w; }
const astar = {
  cleanNode: function(node) {
    node.f = 0;
    node.g = 0;
    node.h = 0;
    node.visited = false;
    node.closed = false;
    node.parent = null;
  }
};
function Graph(n) {
  this.nodes = [];
  for (let i = 0; i < n; i++) this.nodes.push(new GridNode(i, i + 1, 1));
  this.dirtyNodes = [];
  for (let i = 0; i < this.nodes.length; i++) astar.cleanNode(this.nodes[i]);
}
Graph.prototype.cleanDirty = function() {
  for (let i = 0; i < this.dirtyNodes.length; i++) astar.cleanNode(this.dirtyNodes[i]);
  this.dirtyNodes = [];
};

const N = 4000;
const g = new Graph(N);
// dirty some nodes, clean them, and check every node is clean and keeps its own fields
function dirty(round, count) {
  for (let i = 0; i < count; i++) {
    const nd = g.nodes[(i * 7 + round) % N];
    nd.f = i + 1; nd.g = i + 2; nd.h = i + 3; nd.visited = true; nd.closed = true; nd.parent = g.nodes[0];
    g.dirtyNodes.push(nd);
  }
}
function verify(label) {
  let wrong = 0;
  for (let i = 0; i < N; i++) {
    const nd = g.nodes[i];
    if (nd.f !== 0 || nd.g !== 0 || nd.h !== 0 || nd.visited !== false || nd.closed !== false || nd.parent !== null ||
        nd.x !== i || nd.y !== i + 1 || nd.weight !== 1) wrong++;
  }
  check(label, wrong, 0);
}
for (let round = 0; round < 60; round++) {
  dirty(round, 1500);
  g.cleanDirty();
  if (round % 10 === 9) verify("clean " + round);
}

// a store site that sees two shapes: objects with the property at different slots
function Other(a) { this.a = a; this.f = 5; this.g = 6; this.h = 7; this.visited = 1; this.closed = 2; this.parent = 3; }
for (let round = 0; round < 40; round++) {
  const mixed = [];
  for (let i = 0; i < 400; i++) mixed.push(i % 3 === 0 ? new Other(i) : g.nodes[i]);
  for (let i = 0; i < mixed.length; i++) astar.cleanNode(mixed[i]);
  let sum = 0;
  for (let i = 0; i < mixed.length; i++) {
    const o = mixed[i];
    sum += o.f + o.g + o.h + (o.visited ? 1 : 0) + (o.closed ? 1 : 0) + (o.parent === null ? 0 : 1);
    if (o instanceof Other) sum += o.a === i ? 0 : 1000;
  }
  check("mixed " + round, sum, 0);
}
verify("after mixed");

// a frozen node: the store throws (strict code) and the node keeps its values
const frozen = g.nodes[17];
frozen.f = 9;
Object.freeze(frozen);
g.dirtyNodes.push(g.nodes[16], frozen, g.nodes[18]);
let threw = false;
try { g.cleanDirty(); } catch (e) { threw = e instanceof TypeError; }
g.dirtyNodes = [];
check("frozen throws", threw, true);
check("frozen keeps f", frozen.f, 9);
check("before frozen cleaned", g.nodes[16].f, 0);

// a node whose f becomes an accessor: the setter runs, the others store
let setterCalls = 0;
const acc = g.nodes[30];
Object.defineProperty(acc, "f", { get() { return 42; }, set(v) { setterCalls += 1 + v; }, configurable: true });
for (let round = 0; round < 20; round++) {
  for (let i = 25; i < 35; i++) g.dirtyNodes.push(g.nodes[i]);
  g.cleanDirty();
}
check("setter calls", setterCalls, 20);
check("accessor f", acc.f, 42);
check("neighbour f", g.nodes[31].f, 0);
check("neighbour g", g.nodes[29].g, 0);
console.log(bad === 0 ? "ok" : "FAILED " + bad);
