let depth = 0;
function down(n) { depth = n; const a = n * 2; const b = a + 1; return down(n + 1) + b; }
class Node { constructor(n) { this.n = n; this.next = n > 0 ? new Node(n - 1) : null; } }
const deep = (n) => n === 0 ? 0 : 1 + deep(n - 1);
for (let r = 0; r < 3; r++) {
  try { down(0); } catch (e) { console.log(r + " " + e.constructor.name + " " + depth); }
  try { new Node(100000); } catch (e) { console.log("node " + e.constructor.name); }
  try { console.log("deep " + deep(150)); } catch (e) { console.log("deep " + e.constructor.name); }
}
console.log("done");
