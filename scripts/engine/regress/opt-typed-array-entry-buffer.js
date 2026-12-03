// The optimizing tier reads a typed array view's length and its elements' address once, at the region's entry,
// for a view the region never writes and whose accesses all speculate one kind, when nothing in the region can
// run code, allocate or collect (no call, no embedded instruction, no allocation): no buffer can then be
// detached or resized and no bytes cell moved before the region exits. A view over a detached, resizable,
// shared or immutable buffer, or a length-tracking one, gets length 0, so its accesses take the general path.
// Each case has its own functions, so one case's feedback cannot hide another's. Results must match Node's
// for each, for a view with a byte offset, and for loops that allocate or call a compiled closure that
// detaches or shrinks the buffer (Node has no immutable buffers: that line is GocciaScript's with the JIT off).
let bad = 0;
const out = [];
const IMMUTABLE_NODE = "n/a";
function sum_plain(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_plain(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_plain(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const v = new Uint8Array(80); for (let i = 0; i < 80; i++) v[i] = i * 3;
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_plain(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_plain(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_plain(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("plain " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("plain " + IMMUTABLE_NODE);
}
function sum_offset(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_offset(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_offset(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const ob = new ArrayBuffer(96); new Uint8Array(ob).fill(9); const v = new Uint8Array(ob, 16, 80); v.fill(4, 0, 40);
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_offset(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_offset(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_offset(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("offset " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("offset " + IMMUTABLE_NODE);
}
function sum_detached(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_detached(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_detached(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const db = new ArrayBuffer(80); const v = new Uint8Array(db); v.fill(7); db.transfer();
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_detached(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_detached(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_detached(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("detached " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("detached " + IMMUTABLE_NODE);
}
function sum_resizable(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_resizable(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_resizable(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const v = new Uint8Array(new ArrayBuffer(80, { maxByteLength: 160 })); v.fill(5);
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_resizable(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_resizable(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_resizable(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("resizable " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("resizable " + IMMUTABLE_NODE);
}
function sum_tracking(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_tracking(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_tracking(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const tb = new ArrayBuffer(80, { maxByteLength: 160 }); new Uint8Array(tb).fill(8); const v = new Uint8Array(tb, 8);
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_tracking(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_tracking(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_tracking(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("tracking " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("tracking " + IMMUTABLE_NODE);
}
function sum_shared(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_shared(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_shared(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const v = new Uint8Array(new SharedArrayBuffer(80)); v.fill(2);
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_shared(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_shared(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_shared(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("shared " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("shared " + IMMUTABLE_NODE);
}
function sum_immutable(a, n) { let s = 0; for (let i = 0; i < n; i++) s += a[i] * 2 + a[n - 1 - i]; return s; }
function fill_immutable(a, n, v) { for (let i = 0; i < n; i++) a[i] = v + i; return a[0] + a[n - 1]; }
function copy_immutable(d, s, n) { for (let i = 0; i < n; i++) d[i + 1] = s[i] + 1; return d[1] + d[n]; }
{
  const ib = new ArrayBuffer(80); new Uint8Array(ib).fill(6); const v = typeof ib.transferToImmutable === "function" ? new Uint8Array(ib.transferToImmutable()) : null;
  if (v !== null) {
    let a = 0, b = "", c = "";
    for (let r = 0; r < 60; r++) { const x = sum_immutable(v, 80); a += Number.isNaN(x) ? -1 : x; try { b = String(fill_immutable(v, 80, r)); } catch (e) { b = e.constructor.name; } }
    for (let r = 0; r < 60; r++) { try { c = String(copy_immutable(new Uint8Array(81), v, 80)); } catch (e) { c = e.constructor.name; } }
    out.push("immutable " + a + " " + b + " " + c + " " + v.length + " " + v[0] + " " + v[79]);
  } else out.push("immutable " + IMMUTABLE_NODE);
}
function alloc(a, n) { let s = 0, o; for (let i = 0; i < n; i++) { o = { v: a[i], w: [i, i] }; s += o.v + o.w[1]; a[i] = s & 255; } return s; }
{ let q = 0, h = 0; for (let r = 0; r < 300; r++) { const a = new Uint8Array(400).fill(r & 7); q += alloc(a, 400); for (let i = 0; i < 400; i++) h = (h * 31 + a[i]) % 1000003; } out.push("alloc " + q + " " + h); }
function calls(a, n, f) { let s = 0, t = 1; for (let i = 0; i < n; i++) { const x = a[i]; s += x === undefined ? 1000 : x; t = (t * 3 + i) & 1023; t = (t ^ (t >> 2)) & 1023; s += t & 1; if (i === 3) f(); a[i] = i; } return s; }
const g1 = () => 0, g2 = () => 1;
const holder = { on: false, buf: null, len: 0 };
const det = () => { if (holder.on) holder.buf.transfer(); return 2; };
const res = () => { if (holder.on) holder.buf.resize(holder.len); return 3; };
for (let k = 0; k < 5000; k++) { det(); res(); }
{ let z = 0; for (let r = 0; r < 200; r++) { const b = new ArrayBuffer(64); const v = new Uint8Array(b); v.fill(3);
    holder.on = r % 50 === 48; holder.buf = b;
    z += calls(v, 64, r % 3 === 0 ? det : (r & 1 ? g1 : g2)); } out.push("calls " + z); }
function shrink(a, n, f) { let s = 0, t = 1; for (let i = 0; i < n; i++) { const x = a[i]; s += x === undefined ? 1000 : x; t = (t * 5 + i) & 1023; t = (t ^ (t >> 3)) & 1023; s += t & 1; if (i === 3) f(); a[i] = i; } return s; }
{ let w = 0; for (let r = 0; r < 200; r++) { const b = new ArrayBuffer(64, { maxByteLength: 128 }); const v = new Uint8Array(b); v.fill(1);
    holder.on = r % 40 === 39; holder.buf = b; holder.len = 16;
    w += shrink(v, 64, r % 3 === 0 ? res : (r & 1 ? g1 : g2)); } out.push("resize " + w); }

const got = out.join("\n");
const want = "plain 998400 197 199 80 59 138\noffset 971520 197 199 80 59 138\ndetached -60 NaN 0 0 undefined undefined\nresizable 971160 197 199 80 59 138\ntracking -60 NaN 60 72 59 undefined\nshared 970440 197 199 80 59 138\nimmutable 86400 12 14 80 6 6\nalloc 24356800 743368\ncalls 165640\nresize 114504";
if (got !== want) { bad++; console.log("FAIL", JSON.stringify(got)); }
console.log(bad === 0 ? "ok" : "FAILED " + bad);
