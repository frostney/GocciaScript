// String.prototype.split with a trailing separator and an end-of-string alternative must not take an extra step
// past the subject's length when a minor collection moves a young subject string during the last match's ArrayPush.
// The 33-comma subject starts at the beginning of the nursery (96 B) and produces empty pieces (atoms), so the 33rd
// push grows the result's elements array to Cap = 64 (528 B, young at 16, 64 and 128 KiB). Stepping the nursery fill
// in 424 B chunks lands that resize on a collection at every one of those nursery sizes, placing the new elements
// array (Cap = 64 at offset 8, where TStr.Len sits) at the subject's old address even after --gc-verify wipes the
// nursery. A stale length read then sees 33 < 64, matches $ at index 33, and overwrites RegExp.lastMatch ("") and
// RegExp.leftContext (length 33) while still returning all 34 pieces. Prints ok last.
let checked = 0;

for (let count = 0; count <= 330; count++) {
  GocciaHost.gc();
  const s = ",".repeat(33);
  for (let i = 0; i < count; i++) {
    "x".repeat(200);
  }
  const parts = s.split(/,|$/);
  if (parts.length !== 34 || parts[0] !== "" || parts[33] !== "")
    throw new Error("pieces count=" + count + " len=" + parts.length);
  if (RegExp.lastMatch !== "," || RegExp.leftContext.length !== 32)
    throw new Error(
      "legacy count=" +
        count +
        " len=" +
        parts.length +
        " lastMatch=" +
        JSON.stringify(RegExp.lastMatch) +
        " leftContextLen=" +
        RegExp.leftContext.length
    );
  checked++;
}

if (checked === 0) throw new Error("nothing checked");
console.log("ok");
