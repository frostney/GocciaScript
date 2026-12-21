let s = "";
const t = { toString() { console.log("ts"); return "x"; } };
for (let i = 0; i < 300; i++) {
  let k = i + 1;
  s = s + k;
  if (i % 50 === 0) { s = s + t; console.log(s.length); }
  let m = (k * 7) % 13;
  s = m > 6 ? s : s + "-";
}
console.log(s.length);
