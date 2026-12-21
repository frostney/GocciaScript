// String.prototype.indexOf, lastIndexOf, includes, startsWith and endsWith convert the search argument to a string
// before converting the position argument: a collection inside the position conversion moves a young search string
// (and frees a coerced non-string search result if it was not rooted). Prints ok last.
let sink = null;
const churn = () => {
  GocciaHost.gc();
  for (let i = 0; i < 200; i++) {
    sink = { i, pad: [i, i + 1, i + 2] };
  }
};
const pos = (n) => ({
  valueOf() {
    churn();
    return n;
  },
});

for (let k = 10; k < 30; k++) {
  const h = "abc-s" + k + "-xyz";
  const end = h.length - 4;

  if (h.indexOf("s" + k, pos(0)) !== 4) throw new Error("indexOf string k=" + k);
  if (h.lastIndexOf("s" + k, pos(100)) !== 4) throw new Error("lastIndexOf string k=" + k);
  if (h.includes("s" + k, pos(0)) !== true) throw new Error("includes string k=" + k);
  if (h.startsWith("s" + k, pos(4)) !== true) throw new Error("startsWith string k=" + k);
  if (h.endsWith("s" + k, pos(end)) !== true) throw new Error("endsWith string k=" + k);

  const objSearch = () => ({ toString() { return "s" + k; } });
  if (h.indexOf(objSearch(), pos(0)) !== 4) throw new Error("indexOf object k=" + k);
  if (h.lastIndexOf(objSearch(), pos(100)) !== 4) throw new Error("lastIndexOf object k=" + k);
  if (h.includes(objSearch(), pos(0)) !== true) throw new Error("includes object k=" + k);
  if (h.startsWith(objSearch(), pos(4)) !== true) throw new Error("startsWith object k=" + k);
  if (h.endsWith(objSearch(), pos(end)) !== true) throw new Error("endsWith object k=" + k);

  const numH = "abc-" + k + "-xyz";
  const numEnd = numH.length - 4;
  if (numH.indexOf(k, pos(0)) !== 4) throw new Error("indexOf number k=" + k);
  if (numH.lastIndexOf(k, pos(100)) !== 4) throw new Error("lastIndexOf number k=" + k);
  if (numH.includes(k, pos(0)) !== true) throw new Error("includes number k=" + k);
  if (numH.startsWith(k, pos(4)) !== true) throw new Error("startsWith number k=" + k);
  if (numH.endsWith(k, pos(numEnd)) !== true) throw new Error("endsWith number k=" + k);

  const recv = () => ({ toString() { return "abc-s" + k + "-xyz"; } });
  if (String.prototype.indexOf.call(recv(), objSearch(), pos(0)) !== 4) throw new Error("indexOf recv k=" + k);
  if (String.prototype.includes.call(recv(), objSearch(), pos(0)) !== true) throw new Error("includes recv k=" + k);
  if (String.prototype.startsWith.call(recv(), objSearch(), pos(4)) !== true) throw new Error("startsWith recv k=" + k);
  if (String.prototype.endsWith.call(recv(), objSearch(), pos(end)) !== true) throw new Error("endsWith recv k=" + k);
}

if (sink.i !== 199) throw new Error("churn");
console.log("ok");
