//! What `script.rs` uses of goccia.h, written by hand. The names, the order and the types are the header's.

// a program needs only some of it
#![allow(dead_code)]

use std::ffi::{c_char, c_void};

pub const INTERFACE_VERSION: u32 = 1;

pub type Status = i32;
pub const OK: Status = 0;
pub const THROWN: Status = 16;

pub const SOURCE_AUTOMATIC: i32 = 0;
pub const PENDING_WORK: i32 = 1;
pub const PROMISE_PENDING: i32 = 0;
pub const PROMISE_FULFILLED: i32 = 1;
pub const PROMISE_REJECTED: i32 = 2;

pub type Engine = u64;

#[repr(C)]
#[derive(Clone, Copy, Default)]
pub struct Value {
    private_a: u64,
    private_b: u64,
}

/// Only the library knows what is in these two.
#[repr(C)]
pub struct Config {
    _private: [u8; 0],
}
#[repr(C)]
pub struct Error {
    _private: [u8; 0],
}

pub type CleanUp = extern "C" fn(data: *mut c_void);
pub type Function = extern "C" fn(
    engine: Engine,
    data: *mut c_void,
    this: *const Value,
    arguments: *const Value,
    arguments_count: usize,
    result: *mut Value,
    error: *mut *mut Error,
) -> Status;
pub type Rejection =
    extern "C" fn(engine: Engine, data: *mut c_void, reason: *const Value, error: *mut *mut Error) -> Status;

#[link(name = "goccia")]
unsafe extern "C" {
    pub fn goccia_interface_version() -> u32;
    pub fn goccia_free(memory: *mut c_void);
    pub fn goccia_error_free(error: *mut Error);
    pub fn goccia_error_name(error: *const Error, length: *mut usize) -> *const c_char;
    pub fn goccia_error_message(error: *const Error, length: *mut usize) -> *const c_char;
    pub fn goccia_error_file(error: *const Error, length: *mut usize) -> *const c_char;
    pub fn goccia_error_line(error: *const Error) -> i32;
    pub fn goccia_engine_new(config: *const Config, engine: *mut Engine, error: *mut *mut Error) -> Status;
    pub fn goccia_engine_free(engine: Engine, error: *mut *mut Error) -> Status;
    pub fn goccia_shutdown() -> Status;
    pub fn goccia_run(
        engine: Engine,
        name: *const c_char,
        name_length: usize,
        source: *const c_char,
        source_length: usize,
        kind: i32,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_pending_state(engine: Engine, state: *mut i32, due_ms: *mut i64, error: *mut *mut Error) -> Status;
    pub fn goccia_run_pending(engine: Engine, timeout_ms: i64, error: *mut *mut Error) -> Status;
    pub fn goccia_unref(value: Value) -> Status;
    pub fn goccia_new_number(engine: Engine, number: f64, result: *mut Value, error: *mut *mut Error) -> Status;
    pub fn goccia_new_string(
        engine: Engine,
        text: *const c_char,
        text_length: usize,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_parse_json(
        engine: Engine,
        json: *const c_char,
        json_length: usize,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_to_number(engine: Engine, value: Value, result: *mut f64, error: *mut *mut Error) -> Status;
    pub fn goccia_to_text(
        engine: Engine,
        value: Value,
        text: *mut *mut c_char,
        text_length: *mut usize,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_global(engine: Engine, result: *mut Value, error: *mut *mut Error) -> Status;
    pub fn goccia_get(
        engine: Engine,
        object: Value,
        name: *const c_char,
        name_length: usize,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_set(
        engine: Engine,
        object: Value,
        name: *const c_char,
        name_length: usize,
        value: Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_call(
        engine: Engine,
        function: Value,
        this: Value,
        arguments: *const Value,
        arguments_count: usize,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_new_function(
        engine: Engine,
        name: *const c_char,
        name_length: usize,
        length: i32,
        callback: Function,
        data: *mut c_void,
        clean_up: Option<CleanUp>,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_throw_error(
        engine: Engine,
        name: *const c_char,
        name_length: usize,
        message: *const c_char,
        message_length: usize,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_promise_result(
        engine: Engine,
        promise: Value,
        state: *mut i32,
        result: *mut Value,
        error: *mut *mut Error,
    ) -> Status;
    pub fn goccia_on_unhandled_rejection(
        engine: Engine,
        callback: Rejection,
        data: *mut c_void,
        clean_up: Option<CleanUp>,
        error: *mut *mut Error,
    ) -> Status;
}
