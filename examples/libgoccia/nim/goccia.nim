## What `scripting.nim` uses of goccia.h. Nim compiles to C and includes the header, so the constants are the header's, and
## a wrong number of parameters does not compile. GCC before 14 lets a wrong pointer pass: Nim turns its warnings off.

import std/os

const package = getEnv("GOCCIA_DIR")
when package == "":
  {.error: "GOCCIA_DIR names the unpacked package of libgoccia".}
{.passC: quoteShell("-I" & package / "include").}
# a program that you give to others looks beside itself instead: -Wl,-rpath,$ORIGIN
{.passL: quoteShell("-L" & package / "lib") & " -lgoccia " & quoteShell("-Wl,-rpath," & package / "lib").}

type
  Engine* = uint64
  Status* = int32
  Value* {.importc: "goccia_value", header: "goccia.h".} = object
  Error* {.importc: "goccia_error", header: "goccia.h", incompleteStruct.} = object
  Config* {.importc: "goccia_config", header: "goccia.h", incompleteStruct.} = object
  ConstValue* {.importc: "const goccia_value", header: "goccia.h".} = object ## Nim has no const of its own
  CleanUp* = proc (data: pointer) {.cdecl, raises: [].}
  Function* = proc (engine: Engine, data: pointer, self, arguments: ptr ConstValue, count: csize_t, output: ptr Value,
                    error: ptr ptr Error): Status {.cdecl, raises: [].}
  Rejection* = proc (engine: Engine, data: pointer, reason: ptr ConstValue, error: ptr ptr Error): Status {.cdecl,
                     raises: [].}

let
  GOCCIA_INTERFACE_VERSION* {.importc, header: "goccia.h", nodecl.}: uint32
  GOCCIA_OK* {.importc, header: "goccia.h", nodecl.}: Status
  GOCCIA_THROWN* {.importc, header: "goccia.h", nodecl.}: Status
  GOCCIA_SOURCE_AUTOMATIC* {.importc, header: "goccia.h", nodecl.}: int32
  GOCCIA_PENDING_WORK* {.importc, header: "goccia.h", nodecl.}: int32
  GOCCIA_PROMISE_FULFILLED* {.importc, header: "goccia.h", nodecl.}: int32
  GOCCIA_PROMISE_REJECTED* {.importc, header: "goccia.h", nodecl.}: int32

{.push importc, header: "goccia.h", cdecl, raises: [], gcsafe.}
proc goccia_interface_version*(): uint32
proc goccia_free*(memory: pointer)
proc goccia_error_free*(error: ptr Error)
proc goccia_error_name*(error: ptr Error, length: ptr csize_t): cstring
proc goccia_error_message*(error: ptr Error, length: ptr csize_t): cstring
proc goccia_error_file*(error: ptr Error, length: ptr csize_t): cstring
proc goccia_error_line*(error: ptr Error): int32
proc goccia_engine_new*(config: ptr Config, engine: ptr Engine, error: ptr ptr Error): Status
proc goccia_engine_free*(engine: Engine, error: ptr ptr Error): Status
proc goccia_shutdown*(): Status
proc goccia_run*(engine: Engine, name: cstring, nameLength: csize_t, source: cstring, sourceLength: csize_t,
                 kind: int32, output: ptr Value, error: ptr ptr Error): Status
proc goccia_pending_state*(engine: Engine, state: ptr int32, dueMs: ptr int64, error: ptr ptr Error): Status
proc goccia_run_pending*(engine: Engine, timeoutMs: int64, error: ptr ptr Error): Status
proc goccia_unref*(value: Value): Status
proc goccia_new_number*(engine: Engine, number: cdouble, output: ptr Value, error: ptr ptr Error): Status
proc goccia_new_string*(engine: Engine, text: cstring, textLength: csize_t, output: ptr Value,
                        error: ptr ptr Error): Status
proc goccia_parse_json*(engine: Engine, json: cstring, jsonLength: csize_t, output: ptr Value,
                        error: ptr ptr Error): Status
proc goccia_to_number*(engine: Engine, value: Value, output: ptr cdouble, error: ptr ptr Error): Status
proc goccia_to_text*(engine: Engine, value: Value, text: ptr cstring, textLength: ptr csize_t,
                     error: ptr ptr Error): Status
proc goccia_global*(engine: Engine, output: ptr Value, error: ptr ptr Error): Status
proc goccia_get*(engine: Engine, target: Value, name: cstring, nameLength: csize_t, output: ptr Value,
                 error: ptr ptr Error): Status
proc goccia_set*(engine: Engine, target: Value, name: cstring, nameLength: csize_t, value: Value,
                 error: ptr ptr Error): Status
proc goccia_call*(engine: Engine, function, self: Value, arguments: ptr Value, count: csize_t, output: ptr Value,
                  error: ptr ptr Error): Status
proc goccia_new_function*(engine: Engine, name: cstring, nameLength: csize_t, length: int32, callback: Function,
                          data: pointer, cleanUp: CleanUp, output: ptr Value, error: ptr ptr Error): Status
proc goccia_throw_error*(engine: Engine, name: cstring, nameLength: csize_t, message: cstring,
                         messageLength: csize_t, error: ptr ptr Error): Status
proc goccia_promise_result*(engine: Engine, promise: Value, state: ptr int32, output: ptr Value,
                            error: ptr ptr Error): Status
proc goccia_on_unhandled_rejection*(engine: Engine, callback: Rejection, data: pointer, cleanUp: CleanUp,
                                    error: ptr ptr Error): Status
{.pop.}
