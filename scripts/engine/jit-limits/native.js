let out = 0;
for (let i = 0; i < 40; i++) {
  const a = new Array(500 + i).fill(i);
  const j = a.join(",");
  out = out + j.length;
  const b = a.map((x, k) => x * k).sort((x, y) => y - x);
  out = out + b[0];
  if (i % 5 === 0) console.log(i + " " + out);
}
console.log("done " + out);
