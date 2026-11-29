// goccia-flags: --gc-stress
// String.prototype.matchAll makes its matcher and RegExp String Iterator natively, and the iterator's next matches
// through it: the iterator holds the matcher and the string, which move with every collection (--gc-stress
// collects at every allocation), so next reads them from the iterator again after building the match array, after
// a custom exec runs and after the lastIndex past an empty match is read. Prints ok last.
let n = 0;
for (let i = 0; i < 50; i++) {
  const subject = "k" + i + "=v" + i + " x=" + (i % 3) + " \u{1F600}";
  const keys = [];
  for (const m of subject.matchAll(/(\w+)=(\w+)/g)) keys.push(m[1] + ":" + m[2] + "@" + m.index);
  if (keys.length !== 2 || keys[0] !== "k" + i + ":v" + i + "@0") throw new Error("regexp " + keys);
  const dots = [...("a.b" + i).matchAll(".")].length;
  if (dots !== 3 + String(i).length) throw new Error("pattern " + dots);
  const empties = [...subject.matchAll(/(?:)/gu)].length;
  if (empties !== subject.length) throw new Error("unicode empty " + empties);
  const re = /\d/g;
  re.exec = { exec(s) { const r = RegExp.prototype.exec.call(this, s); if (r) r.extra = { pad: [i, i] }; return r; } }.exec;
  re.constructor = { [Symbol.species]: class { constructor() { return re; } } };
  const custom = [...re[Symbol.matchAll]("a1b2c3")].map((m) => m[0] + m.extra.pad[0]);
  if (custom.join() !== ["1" + i, "2" + i, "3" + i].join()) throw new Error("custom exec " + custom);
  // a match whose "0" getter and toString allocate: the match and the matcher move before next returns them
  let calls = 0;
  const rx = /x/g;
  rx.exec = {
    exec() {
      if (++calls > 3) return null;
      return { tag: "t" + calls, get 0() { return { toString() { return [[], [calls]].map(() => "").join(""); } }; } };
    },
  }.exec;
  rx.constructor = { [Symbol.species]: class { constructor() { return rx; } } };
  const tags = [...rx[Symbol.matchAll]("xyz")].map((m) => m.tag);
  if (tags.join() !== "t1,t2,t3" || rx.lastIndex !== 3) throw new Error("allocating match " + tags + " " + rx.lastIndex);
  const it = ("q" + i).matchAll(/q/g);
  if (it.next().value.index !== 0 || !it.next().done || !it.next().done) throw new Error("done");
  n++;
}
if (n !== 50) throw new Error("count");
console.log("ok");
