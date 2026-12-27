use std::ffi::{c_char, c_void};
#[repr(C)] #[derive(Clone, Copy)] struct Value { a: u64, b: u64 }
#[cfg_attr(all(windows, target_arch = "x86"), link(name = "handles", kind = "raw-dylib", import_name_type = "undecorated"))]
#[cfg_attr(all(windows, not(target_arch = "x86")), link(name = "handles", kind = "raw-dylib"))]
#[cfg_attr(not(windows), link(name = "handles"))]
unsafe extern "C" {
  fn v2(e: u64, v: Value, r: *mut u64) -> i32;
  fn v3(e: u64, v: Value, w: Value, x: Value, t: *const c_char, n: usize, r: *mut u64) -> i32;
  fn v5(e: u64, a: i32, b: i32, c: i32, d: i32, v: Value, f: i32, r: *mut u64) -> i32;
  fn r1(e: u64, s: u32, t: u32) -> Value;
  fn c1(f: extern "C" fn(u64, *mut c_void, Value, Value, usize, *mut Value) -> i32, d: *mut c_void) -> i32;
  fn c3(f: extern "C" fn(u64, *mut c_void, *const Value, *const Value, usize, *mut Value) -> i32, d: *mut c_void) -> i32;
}
extern "C" fn host_v(_: u64, _: *mut c_void, t: Value, a: Value, n: usize, r: *mut Value) -> i32 { unsafe { *r = Value { a: a.a, b: (a.b >> 32 << 32) | (t.b as u32 as u64) } }; (n != 5) as i32 }
extern "C" fn host_p(_: u64, _: *mut c_void, t: *const Value, a: *const Value, n: usize, r: *mut Value) -> i32 { unsafe { let l = *a.add(2); *r = Value { a: l.a, b: ((*t).b >> 32 << 32) | (l.b as u32 as u64) } }; (n != 3) as i32 }
fn mix(h: u64, v: u64) -> u64 { (h ^ v).wrapping_mul(1099511628211) }
fn mixh(h: u64, v: Value) -> u64 { mix(mix(mix(h, v.a), v.b as u32 as u64), v.b >> 32) }
fn main() { let e = 0xF1F2F3F4F5F6F7F8u64; let mut bad = 0; let mut r = 0u64;
  for i in 0..1_000_000u64 { unsafe {
    let a = Value { a: 0x8182838485868788 + i, b: 0x9192939495969798 - i }; let b = Value { a: i, b: !i }; let c = Value { a: !5, b: 0xA000000B };
    v2(e, a, &mut r); bad += (r != mixh(mix(2, e), a)) as i32;
    v3(e, a, b, c, c"x".as_ptr(), 77, &mut r); bad += (r != mix(mix(mixh(mixh(mixh(mix(3, e), a), b), c), 120), 77)) as i32;
    v5(e, 1, -2, 3, -4, c, -9, &mut r); bad += (r != mix(mixh(mix(mix(mix(mix(mix(5, e), 1), -2i64 as u64), 3), -4i64 as u64), c), -9i64 as u64)) as i32;
    bad += (mixh(0, r1(e, i as u32, 4)) != mixh(0, Value { a: e, b: (4 << 32) | i })) as i32;
    bad += (c1(host_v, std::ptr::null_mut()) != 0) as i32 + (c3(host_p, std::ptr::null_mut()) != 0) as i32;
  } }
  println!("{}: Rust, {}-bit", if bad == 0 { "agree".into() } else { format!("DISAGREE {bad}") }, usize::BITS); std::process::exit((bad != 0) as i32) }
