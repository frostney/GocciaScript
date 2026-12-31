//! Three steps in Rust: run a line of JavaScript, give the script a function, and call one of the script's. The first page
//! of gocciascript.dev shows what follows each `step` comment.
//!
//! On Linux and macOS, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: cargo run --bin steps

mod goccia;
mod script;

use script::{Failure, Script};

fn main() -> Result<(), Failure> {
    // step: run
    let script = Script::new()?;

    let answer = script.run("answer.js", "6 * 7")?;
    println!("{}", script.text(&answer)?);

    // step: say
    script.define("say", |arguments| {
        println!("The script says: {}", arguments.text(0)?);
        Ok(())
    })?;

    script.run("say.js", r#"say("good morning")"#)?;

    // step: shout
    let shout = script.run("shout.js",
        "(text) => text.toUpperCase()")?;
    let coffee = script.new_text("coffee")?;
    let loud = script.call(&shout, &coffee)?;
    println!("{}", script.text(&loud)?);

    // step:
    Ok(())
}
