//! Shows that `checkout` in examples/libgoccia/rust leaves no memory behind, over many engines on one thread and on many
//! threads that end, and that a panic in a function of the program's reaches the script as an error. languages-test.sh
//! runs it and gives it what the program prints.

#[path = "../../../examples/libgoccia/rust/src/main.rs"]
#[allow(dead_code)]
mod program;

use program::{checkout, script::Script};
use std::ffi::c_void;
use std::sync::{Arc, Mutex};
use std::{env, fs, panic, rc::Rc, thread};

/// Kept by a closure that the library owns: it is dropped only when the library calls the clean-up.
struct Counted(Arc<Mutex<i32>>);

impl Drop for Counted {
    fn drop(&mut self) {
        *self.0.lock().unwrap() -= 1;
    }
}

fn run_once(expected: &str) {
    let printed = Rc::new(std::cell::RefCell::new(String::new()));
    let lines = printed.clone();
    checkout(Rc::new(move |line| *lines.borrow_mut() += &(line + "\n"))).unwrap();
    assert_eq!(*printed.borrow(), expected);
}

unsafe extern "C" {
    fn goccia_held_count(engine: u64, count: *mut i64, error: *mut *mut c_void) -> i32;
}

/// An engine takes its values along when it ends, so one that this program does not let go of shows only before that.
fn values_let_go_of() {
    let script = Script::new().unwrap();
    script
        .define("held", |arguments| {
            let mut count = 0;
            assert_eq!(unsafe { goccia_held_count(arguments.engine, &mut count, std::ptr::null_mut()) }, 0);
            Ok(count as f64)
        })
        .unwrap();
    let held = || script.number(&script.run("held.js", "held()").unwrap()).unwrap();
    let before = held();
    script.run("functions.js", "globalThis.same = (x) => x; globalThis.later = async (x) => x").unwrap();
    script.define("other", |_| Ok(1.0)).unwrap();
    script.define("nothing", |_| Ok(())).unwrap();
    assert_eq!(script.text(&script.run("nothing.js", "nothing()").unwrap()).unwrap(), "undefined");
    script.define("first", |arguments| arguments.text(0).map(|_| ())).unwrap();
    let missing = script.run("missing.js", "try { first() } catch (error) { String(error) }").unwrap();
    assert_eq!(script.text(&missing).unwrap(), "TypeError: argument 1 is missing");
    drop(missing);
    let list = script.json("[1, 2]").unwrap();
    assert_eq!(script.text(&script.call(&script.global("same").unwrap(), &list).unwrap()).unwrap(), "1,2");
    assert_eq!(script.text(&script.settled(&script.call(&script.global("later").unwrap(), &list).unwrap()).unwrap()).unwrap(), "1,2");
    assert!(script.run("error.js", "throw {}").is_err());
    for (promise, message) in [
        ("Promise.reject(new Error('no'))", "Error: no"),
        ("new Promise(() => {})", "nothing is left that could settle the promise"),
    ] {
        let failure = script.settled(&script.run("promise.js", promise).unwrap()).err().unwrap();
        assert_eq!(failure.message, message);
    }
    script.run("stuck.js", "await new Promise(() => {}); export {}").unwrap();
    script.finish().unwrap();
    drop(list);
    assert_eq!(held(), before, "values are still held");
}

/// Reads a text and an error of 1 MB each: one that is not freed shows.
fn read_much() {
    let script = Script::new().unwrap();
    let text = script.run("text.js", "'x'.repeat(1 << 20)").unwrap();
    assert_eq!(script.text(&text).unwrap().len(), 1 << 20);
    let thrown = script.run("error.js", "throw new Error('x'.repeat(1 << 20))").err().unwrap();
    assert_eq!(thrown.message.len(), 1 << 20);
}

/// The memory that the process has, in KiB.
fn memory() -> i64 {
    let statm = fs::read_to_string("/proc/self/statm").unwrap();
    statm.split(' ').nth(1).unwrap().parse::<i64>().unwrap() * 4
}

/// What stays behind makes the process grow every time, and what an allocator keeps for later does not. So only a third
/// growth in a row fails.
fn expect_steady(what: &str, first: i32, rounds: i32, round: impl Fn()) {
    const ALLOWED: i64 = 4096;
    for attempt in 1.. {
        (0..first).for_each(|_| round());
        let before = memory();
        (0..rounds).for_each(|_| round());
        let after = memory();
        println!("  {what}: {before} KiB, and {after} KiB after {rounds} more");
        if after - before <= ALLOWED {
            return;
        }
        assert!(attempt < 3, "{what} left {} KiB behind", after - before);
    }
}

fn panic_in_a_callback() {
    let alive = Arc::new(Mutex::new(2));
    let counted = Counted(alive.clone());
    let listening = Counted(alive.clone());
    let script = Script::new().unwrap();
    script
        .on_unhandled_rejection(move |_, _| {
            let _kept = &listening;
        })
        .unwrap();
    script
        .define("fail", move |_| -> Result<(), _> {
            let _kept = &counted;
            panic!("no way out");
        })
        .unwrap();
    let hook = panic::take_hook();
    panic::set_hook(Box::new(|_| {}));
    let text = script.run("panic.js", "try { fail(1) } catch (error) { String(error) }").unwrap();
    panic::set_hook(hook);
    assert_eq!(script.text(&text).unwrap(), "TypeError: the program's function panicked");
    drop(text);
    drop(script);
    assert_eq!(*alive.lock().unwrap(), 0, "a closure outlived its engine");
}

fn main() {
    let expected: &'static str = fs::read_to_string(env::args().nth(1).unwrap()).unwrap().leak();
    panic_in_a_callback();
    values_let_go_of();
    expect_steady("Rust: engines one after another", 40, 200, || run_once(expected));
    expect_steady("Rust: long texts and errors", 10, 40, read_much);
    expect_steady("Rust: engines on threads that end, 4 at a time", 10, 60, || {
        let threads: Vec<_> = (0..4).map(|_| thread::spawn(move || run_once(expected))).collect();
        threads.into_iter().for_each(|thread| thread.join().unwrap());
    });
}
