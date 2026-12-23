// A labelled jump leaves the scope of a variable that only a direct eval after the jump reads: the scan for closures
// counts the eval, so the jump closes the variable and each iteration of the outer loop keeps its own.
(function () {
  const readers = [];
  let rounds = 0;
  outer: while (rounds < 2) {
    let own = "own" + ++rounds;
    for (const second of [false, true]) {
      if (second) continue outer;
      readers.push(eval("() => own"));
    }
  }
  { let a = "a", b = "b", c = "c", d = "d", e = "e"; }
  const got = readers.map((read) => read()).join();
  console.log(got === "own1,own2" ? "ok" : "got " + got);
})();
