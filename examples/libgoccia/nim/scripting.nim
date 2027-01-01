## A script engine for a Nim program, on top of goccia.nim. Copy both files into your own.
##
## Who owns what:
## - `Script` owns the engine and frees it when it goes out of scope. Use it on the thread that made it only.
##   A function that you give to `define` must not use the `Script` itself: each would keep the other, and the engine
##   would never be freed.
## - `Held` is a value that your program holds until the end of the scope it is in, a call's unnamed result too.
## - Text and errors that the library gives are copied and freed at once, in `text` and `check`.
## - What a callback is given belongs to the library, and is good until the callback returns.
## - The library owns a reference to each closure from `define` on, and gives it back when no script can call it.

import std/unicode
import goccia

type
  ScriptError* = object of CatchableError ## why a call failed
    status*: Status
    kind*, file*: string
    line*: int
  Held* = object
    value: Value
  Script* = object
    engine: Engine
  Arguments* = object ## what the script passed to a function of yours: use it only until the function returns
    engine*: Engine
    values: ptr UncheckedArray[Value]
    len*: int
  HostFunction* = proc (arguments: Arguments) {.gcsafe.}
  NumberFunction* = proc (arguments: Arguments): float {.gcsafe.}
  Listener* = proc (engine: Engine, reason: Value) {.gcsafe.}
  Closure[T] = ref object ## what the library's `data` points to
    call: T

proc `=destroy`(held: Held) = discard goccia_unref(held.value)
proc `=copy`(target: var Held, source: Held) {.error.}
proc `=destroy`(script: Script) =
  # tells the listener of promises that the program let go of, which goccia_engine_free doesn't
  discard goccia_run_pending(script.engine, 0, nil)
  discard goccia_engine_free(script.engine, nil)
proc `=copy`(target: var Script, source: Script) {.error.}

proc copied(text: cstring, length: csize_t): string =
  result = newString(length)
  if length > 0: copyMem(addr result[0], text, length)

proc fail(status: Status, error: ptr Error) =
  template read(part: untyped): string =
    var length: csize_t
    let text = part(error, addr length)
    copied(text, length)
  let failure = (ref ScriptError)(status: status, msg: read(goccia_error_message), kind: read(goccia_error_name),
                                  file: read(goccia_error_file), line: goccia_error_line(error))
  goccia_error_free(error)
  raise failure

template check(call: untyped) =
  ## Makes a call that gives its error through `error`.
  block:
    var error {.inject.}: ptr Error
    let status = call
    if status != GOCCIA_OK: fail(status, error)

proc text*(engine: Engine, value: Value): string =
  var
    text: cstring
    length: csize_t
  check goccia_to_text(engine, value, addr text, addr length, addr error)
  result = copied(text, length)
  goccia_free(text)

proc text*(arguments: Arguments, index: int): string =
  ## An argument as text. A script that left it out gets an error.
  if index notin 0 ..< arguments.len: raise newException(ValueError, "argument " & $(index + 1) & " is missing")
  arguments.engine.text(arguments.values[index])

proc callFunction[T](engine: Engine, data: pointer, self, arguments: ptr ConstValue, count: csize_t, output: ptr Value,
                  error: ptr ptr Error): Status {.cdecl, raises: [].} =
  ## Calls the closure behind `data`. No exception may cross into the library, so one becomes an error in the script:
  ## a TypeError with its message, whatever was raised.
  ## A Nim string can hold any bytes, and the library takes only UTF-8.
  const name = "TypeError"
  try:
    let
      function = cast[Closure[T]](data).call
      arguments = Arguments(engine: engine, values: cast[ptr UncheckedArray[Value]](arguments), len: count.int)
    when T is NumberFunction:
      goccia_new_number(engine, function(arguments), output, error)
    else:
      function(arguments)
      GOCCIA_OK
  except Exception as thrown:
    let message = if validateUtf8(thrown.msg) < 0: thrown.msg else: "the program's error is not UTF-8"
    goccia_throw_error(engine, name, name.len.csize_t, message.cstring, message.len.csize_t, error)

proc callListener(engine: Engine, data: pointer, reason: ptr ConstValue, error: ptr ptr Error): Status {.cdecl,
                  raises: [].} =
  try:
    cast[Closure[Listener]](data).call(engine, cast[ptr Value](reason)[])
  except Exception as thrown:
    try: stderr.writeLine(thrown.msg)
    except IOError: discard
  GOCCIA_OK

proc release[T](data: pointer) {.cdecl, raises: [].} =
  try: GC_unref(cast[Closure[T]](data))
  except Exception: discard

proc newScript*(): Script =
  # a library with another number can have other functions, or the same ones with other parameters
  if goccia_interface_version() != GOCCIA_INTERFACE_VERSION:
    raise newException(ScriptError, "goccia.h is for version " & $GOCCIA_INTERFACE_VERSION &
                       " of the interface, not " & $goccia_interface_version())
  check goccia_engine_new(nil, addr result.engine, addr error)

proc run*(script: Script, name, source: string): Held =
  check goccia_run(script.engine, name, name.len.csize_t, source, source.len.csize_t, GOCCIA_SOURCE_AUTOMATIC,
                   addr result.value, addr error)

proc json*(script: Script, json: string): Held =
  check goccia_parse_json(script.engine, json, json.len.csize_t, addr result.value, addr error)

proc newText*(script: Script, text: string): Held =
  check goccia_new_string(script.engine, text, text.len.csize_t, addr result.value, addr error)

proc globalObject(script: Script): Held =
  check goccia_global(script.engine, addr result.value, addr error)

proc global*(script: Script, name: string): Held =
  ## What the script put on globalThis under this name.
  let global = script.globalObject
  check goccia_get(script.engine, global.value, name, name.len.csize_t, addr result.value, addr error)

proc call*(script: Script, function, argument: Held): Held =
  ## Calls a function of the script's.
  var
    self: Value
    argument = argument.value
  check goccia_call(script.engine, function.value, self, addr argument, 1, addr result.value, addr error)

proc defineClosure[T](script: Script, name: string, function: T) =
  let
    closure = Closure[T](call: function)
    global = script.globalObject
  var made: Held
  check goccia_new_function(script.engine, name, name.len.csize_t, 1, callFunction[T], cast[pointer](closure),
                            release[T], addr made.value, addr error)
  GC_ref(closure) # the library's, which `release` gives back
  check goccia_set(script.engine, global.value, name, name.len.csize_t, made.value, addr error)

proc define*(script: Script, name: string, function: HostFunction) =
  ## Gives the script a function that returns nothing.
  script.defineClosure(name, function)

proc define*(script: Script, name: string, function: NumberFunction) =
  ## Gives the script a function that returns a number.
  script.defineClosure(name, function)

proc onUnhandledRejection*(script: Script, listener: Listener) =
  ## Tells `listener` why a promise was rejected that nothing in the script handles.
  let closure = Closure[Listener](call: listener)
  check goccia_on_unhandled_rejection(script.engine, callListener, cast[pointer](closure), release[Listener],
                                      addr error)
  GC_ref(closure)

proc number*(script: Script, value: Held): float =
  check goccia_to_number(script.engine, value.value, addr result, addr error)

proc text*(script: Script, value: Held): string = script.engine.text(value.value)

proc runNext(script: Script): bool =
  ## Waits for the next timer or promise, and runs its callbacks. It gives false when there is none to wait for.
  var state: int32
  check goccia_pending_state(script.engine, addr state, nil, addr error)
  if state == GOCCIA_PENDING_WORK:
    check goccia_run_pending(script.engine, -1, addr error)
    result = true

proc settled*(script: Script, promise: Held): Held =
  ## Runs what is left to do until the promise is settled, and gives its value. It raises what it was rejected with.
  while true:
    var state: int32
    check goccia_promise_result(script.engine, promise.value, addr state, addr result.value, addr error)
    if state == GOCCIA_PROMISE_FULFILLED:
      return
    elif state == GOCCIA_PROMISE_REJECTED:
      let message = script.text(result) # not in the next line: Nim loses an exception whose fields fail
      raise (ref ScriptError)(status: GOCCIA_THROWN, msg: message)
    elif not script.runNext():
      raise (ref ScriptError)(status: GOCCIA_THROWN, msg: "nothing is left that could settle the promise")

proc finish*(script: Script) =
  ## Runs everything that is left to do.
  while script.runNext(): discard
