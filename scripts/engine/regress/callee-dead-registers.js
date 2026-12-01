// a caller's own registers above a call can end past StackTop while the callee runs: the interpreter runs a frame with
// StackTop at the end of that frame's registers, and work's and churn's end below caller's, whose registers above the
// call still hold the young objects it passed to sink. A collection in churn neither scans nor updates them. Once work
// returns, StackTop is back at caller's end, and the next collection scanned the stale pointers left there: with the
// JIT on, churn's second call, which keeps StackTop at caller's end; in the interpreter alone, caller's own loop. That
// faulted in Move under 16, 64 and 128 KB nurseries (#2279; ScanRoots's ClearDeadPastStackTop, #2346, fixes it). Prints
// ok.
function sink() { return arguments.length; }
function churn(n) { const a = []; for (let i = 0; i < n; i++) a.push({ i, s: 'x' + i }); return a.length; }
function work(n) { return churn(n); }
function caller(i) {
  const k = sink({ i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i },
    { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i }, { i });
  const w = work(2000);
  const c = churn(2000);
  let m = 0;
  while (m < 2000) m = [m + 1][0];
  return k + w + c + m;
}
let n = 0;
for (let i = 0; i < 10; i++) n += caller(i);
if (n !== 10 * (30 + 2000 + 2000 + 2000)) throw new Error("bad " + n);
console.log("ok");
