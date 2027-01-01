//! A small till in Rust whose rules are a script: it gives the script a function, calls the script's functions, reads
//! what they return and throw, and waits for a timer and a promise.
//!
//! On Linux, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: cargo run
//!
//! Who owns what:
//! - `Script` owns the engine and frees it when it is dropped, on the thread that made it: it cannot be sent to another.
//! - `Held` is a value that this program holds. The script's garbage collector can have it once `Held` is dropped.
//! - Text and errors that the library gives are copied and freed at once, in `to_text` and `check`.
//! - What a callback is given belongs to the library, and is good until the callback returns.
//! - The library owns each closure from `define` on, and drops it when the script can no longer call it.

mod goccia;

use goccia::*;
use std::ffi::{c_char, c_void};
use std::marker::PhantomData;
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::ptr;
use std::rc::Rc;

const SCRIPT: &str = r#"globalThis.total = (names) => names.reduce((sum, name) => sum + price(name), 0);
globalThis.checkout = async (names) => {
  await new Promise((done) => setTimeout(done, 10));
  return `${names.length} items, ${total(names).toFixed(2)} euros`;
};
6 * 7;
"#;

/// Why a call failed.
#[derive(Debug)]
pub struct Failure {
    pub status: Status,
    pub name: String,
    pub message: String,
    pub file: String,
    pub line: i32,
}

/// Makes a call that gives its error through the pointer it is passed.
fn check(call: impl FnOnce(*mut *mut Error) -> Status) -> Result<(), Failure> {
    let mut error = ptr::null_mut();
    let status = call(&mut error);
    if status == OK {
        return Ok(());
    }
    // SAFETY: these take NULL too, and the text is copied before the error is freed.
    let text = |of: unsafe extern "C" fn(*const Error, *mut usize) -> *const c_char| unsafe {
        let mut length = 0;
        let text = of(error, &mut length);
        String::from_utf8_lossy(std::slice::from_raw_parts(text.cast(), length)).into_owned()
    };
    let failure = Failure {
        status,
        name: text(goccia_error_name),
        message: text(goccia_error_message),
        file: text(goccia_error_file),
        line: unsafe { goccia_error_line(error) },
    };
    unsafe { goccia_error_free(error) };
    Err(failure)
}

/// A value as text.
fn to_text(engine: Engine, value: Value) -> Result<String, Failure> {
    let (mut text, mut length) = (ptr::null_mut(), 0);
    check(|error| unsafe { goccia_to_text(engine, value, &mut text, &mut length, error) })?;
    // SAFETY: the library gave `length` bytes of UTF-8, which are ours to free.
    unsafe {
        let copy = String::from_utf8_lossy(std::slice::from_raw_parts(text.cast(), length)).into_owned();
        goccia_free(text.cast());
        Ok(copy)
    }
}

/// A value that this program holds until it is dropped.
pub struct Held(Value);

impl Drop for Held {
    fn drop(&mut self) {
        unsafe { goccia_unref(self.0) };
    }
}

/// What a script can call: it gets the arguments, and returns a number or the message of the error to throw.
type HostFunction = Box<dyn Fn(Engine, &[Value]) -> Result<f64, String>>;
type Listener = Box<dyn Fn(Engine, Value)>;

/// Calls the closure behind `data`. No panic may cross into the library, so one becomes an error in the script.
extern "C" fn call_closure(
    engine: Engine,
    data: *mut c_void,
    _this: *const Value,
    arguments: *const Value,
    count: usize,
    result: *mut Value,
    error: *mut *mut Error,
) -> Status {
    // SAFETY: `data` is what `define` passed, and the library keeps the arguments until this returns.
    let function = unsafe { &*data.cast::<HostFunction>() };
    let arguments = if count == 0 { &[] } else { unsafe { std::slice::from_raw_parts(arguments, count) } };
    let message = match catch_unwind(AssertUnwindSafe(|| function(engine, arguments))) {
        Ok(Ok(number)) => return unsafe { goccia_new_number(engine, number, result, error) },
        Ok(Err(message)) => message,
        Err(_) => "the program's function panicked".to_owned(),
    };
    let name = "TypeError";
    unsafe {
        goccia_throw_error(engine, name.as_ptr().cast(), name.len(), message.as_ptr().cast(), message.len(), error)
    }
}

extern "C" fn drop_closure(data: *mut c_void) {
    let _ = catch_unwind(|| drop(unsafe { Box::from_raw(data.cast::<HostFunction>()) }));
}

extern "C" fn call_listener(engine: Engine, data: *mut c_void, reason: *const Value, _: *mut *mut Error) -> Status {
    let listener = unsafe { &*data.cast::<Listener>() };
    let _ = catch_unwind(AssertUnwindSafe(|| listener(engine, unsafe { *reason })));
    OK
}

extern "C" fn drop_listener(data: *mut c_void) {
    let _ = catch_unwind(|| drop(unsafe { Box::from_raw(data.cast::<Listener>()) }));
}

/// An engine and its script. The marker keeps it on its thread.
pub struct Script {
    engine: Engine,
    _of_this_thread: PhantomData<*const ()>,
}

impl Script {
    pub fn new() -> Result<Script, Failure> {
        let mut engine = 0;
        check(|error| unsafe { goccia_engine_new(ptr::null(), &mut engine, error) })?;
        Ok(Script { engine, _of_this_thread: PhantomData })
    }

    /// Makes a call that gives a value.
    fn held(&self, call: impl FnOnce(*mut Value, *mut *mut Error) -> Status) -> Result<Held, Failure> {
        let mut value = Value::default();
        check(|error| call(&mut value, error))?;
        Ok(Held(value))
    }

    pub fn run(&self, name: &str, source: &str) -> Result<Held, Failure> {
        let (name, name_length) = (name.as_ptr().cast(), name.len());
        let (source, length) = (source.as_ptr().cast(), source.len());
        self.held(|result, error| unsafe {
            goccia_run(self.engine, name, name_length, source, length, SOURCE_AUTOMATIC, result, error)
        })
    }

    pub fn json(&self, json: &str) -> Result<Held, Failure> {
        self.held(|result, error| unsafe {
            goccia_parse_json(self.engine, json.as_ptr().cast(), json.len(), result, error)
        })
    }

    fn global(&self) -> Result<Held, Failure> {
        self.held(|result, error| unsafe { goccia_global(self.engine, result, error) })
    }

    /// Calls the function of this name that the script put on globalThis.
    pub fn call(&self, name: &str, argument: &Held) -> Result<Held, Failure> {
        let global = self.global()?;
        let function = self.held(|result, error| unsafe {
            goccia_get(self.engine, global.0, name.as_ptr().cast(), name.len(), result, error)
        })?;
        self.held(|result, error| unsafe {
            goccia_call(self.engine, function.0, Value::default(), &argument.0, 1, result, error)
        })
    }

    /// Gives the script a function.
    pub fn define(
        &self,
        name: &str,
        function: impl Fn(Engine, &[Value]) -> Result<f64, String> + 'static,
    ) -> Result<(), Failure> {
        let (text, length) = (name.as_ptr().cast(), name.len());
        let data = Box::into_raw(Box::new(Box::new(function) as HostFunction));
        let made = self.held(|result, error| unsafe {
            goccia_new_function(
                self.engine, text, length, 1, call_closure, data.cast(), Some(drop_closure), result, error,
            )
        });
        if made.is_err() {
            // it is still ours when the call fails
            drop(unsafe { Box::from_raw(data) });
        }
        let (global, function) = (self.global()?, made?);
        check(|error| unsafe { goccia_set(self.engine, global.0, text, length, function.0, error) })
    }

    /// Tells `listener` why a promise was rejected that nothing in the script handles.
    pub fn on_unhandled_rejection(&self, listener: impl Fn(Engine, Value) + 'static) -> Result<(), Failure> {
        let data = Box::into_raw(Box::new(Box::new(listener) as Listener));
        let set = check(|error| unsafe {
            goccia_on_unhandled_rejection(self.engine, call_listener, data.cast(), Some(drop_listener), error)
        });
        if set.is_err() {
            drop(unsafe { Box::from_raw(data) });
        }
        set
    }

    pub fn number(&self, value: &Held) -> Result<f64, Failure> {
        let mut number = 0.0;
        check(|error| unsafe { goccia_to_number(self.engine, value.0, &mut number, error) })?;
        Ok(number)
    }

    pub fn text(&self, value: &Held) -> Result<String, Failure> {
        to_text(self.engine, value.0)
    }

    /// Waits for the next timer or promise, and runs its callbacks. It gives false when there is none to wait for.
    fn run_next(&self) -> Result<bool, Failure> {
        let mut state = PENDING_WORK;
        check(|error| unsafe { goccia_pending_state(self.engine, &mut state, ptr::null_mut(), error) })?;
        if state != PENDING_WORK {
            return Ok(false);
        }
        check(|error| unsafe { goccia_run_pending(self.engine, -1, error) })?;
        Ok(true)
    }

    /// Runs what is left to do until the promise is settled, and gives its value, or what it was rejected with as a
    /// failure.
    pub fn settled(&self, promise: &Held) -> Result<Held, Failure> {
        loop {
            let mut state = PROMISE_PENDING;
            let value = self.held(|result, error| unsafe {
                goccia_promise_result(self.engine, promise.0, &mut state, result, error)
            })?;
            let message = match state {
                PROMISE_FULFILLED => return Ok(value),
                PROMISE_REJECTED => self.text(&value)?,
                _ if self.run_next()? => continue,
                _ => "nothing is left that could settle the promise".to_owned(),
            };
            return Err(Failure { status: THROWN, name: String::new(), message, file: String::new(), line: 0 });
        }
    }

    /// Runs everything that is left to do.
    pub fn finish(&self) -> Result<(), Failure> {
        while self.run_next()? {}
        Ok(())
    }
}

impl Drop for Script {
    fn drop(&mut self) {
        unsafe {
            // tells the listener of promises that the program let go of, which goccia_engine_free doesn't
            goccia_run_pending(self.engine, 0, ptr::null_mut());
            goccia_engine_free(self.engine, ptr::null_mut());
        }
    }
}

/// What the till does, on an engine of its own.
pub fn checkout(print: Rc<dyn Fn(String)>) -> Result<(), Failure> {
    let script = Script::new()?;
    let tell = print.clone();
    script.on_unhandled_rejection(move |engine, reason| {
        tell(format!("nobody handled {}", to_text(engine, reason).unwrap_or_else(|failure| failure.message)));
    })?;
    script.define("price", |engine, arguments| {
        let name = arguments.first().ok_or("price needs a name")?;
        match to_text(engine, *name).map_err(|failure| failure.message)?.as_str() {
            "tea" => Ok(3.25),
            "cup" => Ok(5.5),
            name => Err(format!("no price for {name}")),
        }
    })?;

    // run the script, and read the value of its last line
    let last = script.run("checkout.js", SCRIPT)?;
    print(format!("the script ends with {}", script.number(&last)?));

    // call its functions
    let (basket, unknown) = (script.json(r#"["tea", "cup"]"#)?, script.json(r#"["milk"]"#)?);
    print(format!("tea and a cup cost {}", script.number(&script.call("total", &basket)?)?));

    // what it throws comes back as an error
    if let Err(thrown) = script.call("total", &unknown) {
        assert_eq!(thrown.status, THROWN);
        print(format!("{}, line {}: {}: {}", thrown.file, thrown.line, thrown.name, thrown.message));
    }

    // an async function returns a promise
    let paid = script.settled(&script.call("checkout", &basket)?)?;
    print(script.text(&paid)?);

    // nobody waits for this one, so its error goes to the listener above
    script.call("checkout", &unknown)?;
    script.finish()
}

pub fn main() {
    // a library with another number can have other functions, or the same ones with other parameters
    let version = unsafe { goccia_interface_version() };
    if version != INTERFACE_VERSION {
        eprintln!("this program is made for version {INTERFACE_VERSION} of libgoccia's interface, and the library has version {version}");
        std::process::exit(1);
    }
    if let Err(failure) = checkout(Rc::new(|line| println!("{line}"))) {
        eprintln!("libgoccia: {}", failure.message);
        std::process::exit(1);
    }
    // ends the threads that the library made. A program calls it once, when it has no engine left
    unsafe { goccia_shutdown() };
}
