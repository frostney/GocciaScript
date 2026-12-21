let caught = 0;
function f(i) {
  if (i % 11 === 0) { try { use(); let z = 1; function use() { return z; } } catch (e) { caught++; } }
  if (i % 13 === 0) throw new Error("e" + i);
  return i * 2 + 1;
}
let sum = 0;
for (let i = 0; i < 500; i++) {
  try { sum = sum + f(i); } catch (e) { console.log(e.message + " " + sum); }
}
console.log("done " + sum + " " + caught);
