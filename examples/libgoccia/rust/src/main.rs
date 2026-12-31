//! A small till in Rust whose rules are a script: it gives the script a function, calls the script's functions, reads
//! what they return and throw, and waits for a timer and a promise.
//!
//! On Linux and macOS, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: cargo run
//!
//! `script.rs` has the engine and says who owns what.

mod goccia;
pub mod script;

use goccia::*;
use script::{to_text, Failure, Script};
use std::rc::Rc;

const SCRIPT: &str = r#"globalThis.total = (names) => names.reduce((sum, name) => sum + price(name), 0);
globalThis.checkout = async (names) => {
  await new Promise((done) => setTimeout(done, 10));
  return `${names.length} items, ${total(names).toFixed(2)} euros`;
};
6 * 7;
"#;

/// What the till does, on an engine of its own.
pub fn checkout(print: Rc<dyn Fn(String)>) -> Result<(), Failure> {
    let script = Script::new()?;
    let tell = print.clone();
    script.on_unhandled_rejection(move |engine, reason| {
        tell(format!("nobody handled {}", to_text(engine, reason).unwrap_or_else(|failure| failure.message)));
    })?;
    script.define("price", |arguments| match arguments.text(0)?.as_str() {
        "tea" => Ok(3.25),
        "cup" => Ok(5.5),
        name => Err(format!("no price for {name}").into()),
    })?;

    // run the script, and read the value of its last line
    let last = script.run("checkout.js", SCRIPT)?;
    print(format!("the script ends with {}", script.number(&last)?));

    // call its functions
    let (total, checkout) = (script.global("total")?, script.global("checkout")?);
    let (basket, unknown) = (script.json(r#"["tea", "cup"]"#)?, script.json(r#"["milk"]"#)?);
    print(format!("tea and a cup cost {}", script.number(&script.call(&total, &basket)?)?));

    // what it throws comes back as an error
    if let Err(thrown) = script.call(&total, &unknown) {
        assert_eq!(thrown.status, THROWN);
        print(format!("{}, line {}: {}: {}", thrown.file, thrown.line, thrown.name, thrown.message));
    }

    // an async function returns a promise
    let paid = script.settled(&script.call(&checkout, &basket)?)?;
    print(script.text(&paid)?);

    // nobody waits for this one, so its error goes to the listener above
    script.call(&checkout, &unknown)?;
    script.finish()
}

pub fn main() {
    if let Err(failure) = checkout(Rc::new(|line| println!("{line}"))) {
        eprintln!("libgoccia: {}", failure.message);
        std::process::exit(1);
    }
    // ends the threads that the library made. A program calls it once, when it has no engine left
    unsafe { goccia_shutdown() };
}
