// String.prototype.split with a regular expression keeps splitting the whole subject when a minor collection
// moves a young subject string during the step's SubString or ArrayPush allocations: without a capture group,
// with a capture group, with a limit, and when the last separator ends the string (so the loop must not step
// past the subject's length). Vary string sizes and nursery padding so every nursery size (16, 64, 128 KiB)
// collects mid-split rather than relying on one layout. Prints ok last.
let checked = 0;

for (let pad = 0; pad < 12; pad++) {
  for (let n = 400; n <= 4400; n += 500) {
    GocciaHost.gc();
    const keep = [];
    for (let k = 0; k < pad * 4; k++) keep.push({ k, s: "p" + k });

    // Without capture group
    const s1 = "ab,".repeat(n) + "z";
    const p1 = s1.split(/,/);
    if (p1.length !== n + 1 || p1[0] !== "ab" || p1[n] !== "z")
      throw new Error("plain pad=" + pad + " n=" + n + " got=" + p1.length);

    // With capture group (1-char pieces use CharAtoms so allocations happen in the capture SubString/ArrayPush)
    GocciaHost.gc();
    const keep2 = [];
    for (let k = 0; k < pad * 4; k++) keep2.push({ k, s: "q" + k });
    const s2 = "a::".repeat(n) + "z";
    const p2 = s2.split(/(::)/);
    if (p2.length !== n * 2 + 1 || p2[1] !== "::" || p2[n * 2] !== "z")
      throw new Error("capture pad=" + pad + " n=" + n + " got=" + p2.length);

    // With a limit
    GocciaHost.gc();
    const keep3 = [];
    for (let k = 0; k < pad * 4; k++) keep3.push({ k, s: "r" + k });
    const s3 = "ab,".repeat(n) + "z";
    const p3 = s3.split(/,/, n);
    if (p3.length !== n || p3[n - 1] !== "ab")
      throw new Error("limit pad=" + pad + " n=" + n + " got=" + p3.length);

    checked++;
  }
}

// Trailing separator with an end-of-string alternative: must not run past the string's end and overwrite RegExp.lastMatch
for (let pad = 0; pad < 25; pad++) {
  GocciaHost.gc();
  const keep = [];
  for (let k = 0; k < pad; k++) keep.push({ k });
  for (let n = 40; n <= 440; n += 40) {
    const s = "ab,".repeat(n);
    const parts = s.split(/,|$/);
    if (parts.length !== n + 1 || parts[n] !== "" || RegExp.lastMatch !== ",")
      throw new Error("trailing pad=" + pad + " n=" + n + " len=" + parts.length + " lastMatch=" + RegExp.lastMatch);
    checked++;
  }
}

if (checked === 0) throw new Error("nothing checked");
console.log("ok");
