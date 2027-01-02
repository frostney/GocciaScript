## Shows that `checkout` in examples/libgoccia/nim leaves no memory behind, over many engines on one thread and on many
## threads that end, and that an exception in a function of the program's reaches the script as an error.
## languages-test.sh runs it and gives it what the program prints.

import std/[os, strutils]
import ../../../examples/libgoccia/nim/[checkout, goccia, scripting]

type Counted = object ## kept by a closure that the library owns: destroyed only when the library calls the clean-up
  alive: ptr int

proc `=destroy`(counted: Counted) =
  if counted.alive != nil: dec counted.alive[]

var expected: cstring # on the shared heap, for every thread to read

proc runOnce() =
  var printed = ""
  checkout(proc (line: string) = printed.add line & "\n")
  doAssert printed == $expected, printed

proc goccia_held_count(engine: Engine, count: ptr int64, error: ptr ptr Error): Status {.importc, header: "goccia.h",
                       cdecl, raises: [], gcsafe.}

proc useValues(script: Script) =
  discard script.run("functions.js", "globalThis.same = (x) => x; globalThis.later = async (x) => x")
  script.define "other", proc (arguments: Arguments): float = 1
  script.define "nothing", proc (arguments: Arguments) = discard
  doAssert script.text(script.run("nothing.js", "nothing()")) == "undefined"
  script.define "first", proc (arguments: Arguments) = discard arguments.text(0)
  script.define "before", proc (arguments: Arguments) = discard arguments.text(-1)
  for (call, missing) in {"first()": "1", "before('a')": "0"}:
    let thrown = script.text(script.run("missing.js", "try { " & call & " } catch (error) { String(error) }"))
    doAssert thrown == "TypeError: argument " & missing & " is missing", thrown
  let list = script.json("[1, 2]")
  doAssert script.text(script.call(script.global("same"), list)) == "1,2"
  doAssert script.text(script.settled(script.call(script.global("later"), list))) == "1,2"
  doAssertRaises(ScriptError): discard script.run("error.js", "throw {}")
  for (promise, message) in {"Promise.reject(new Error('no'))": "Error: no",
                             "new Promise(() => {})": "nothing is left that could settle the promise"}:
    try:
      discard script.settled(script.run("promise.js", promise))
      doAssert false, promise
    except ScriptError as failure:
      doAssert failure.msg == message, failure.msg
  discard script.run("stuck.js", "await new Promise(() => {}); export {}")
  script.finish()

proc reasonsWithoutText(script: Script) =
  let before = getOccupiedMem()
  for _ in 1 .. 20:
    doAssertRaises(ScriptError): discard script.settled(script.run("symbol.js", "Promise.reject(Symbol())"))
  doAssert getOccupiedMem() == before, "an exception was not freed"

proc held(script: Script): float = script.number(script.run("held.js", "held()"))

proc valuesLetGoOf() =
  ## An engine takes its values along when it ends, so one that this program does not let go of shows only before that.
  ## Nim lets go of what a procedure made when the procedure ends.
  let script = newScript()
  script.define "held", proc (arguments: Arguments): float =
    var count: int64
    doAssert goccia_held_count(arguments.engine, addr count, nil) == GOCCIA_OK
    float(count)
  let before = script.held
  script.useValues()
  script.reasonsWithoutText()
  script.reasonsWithoutText()
  doAssert script.held == before, "values are still held"

proc readMuch() =
  ## Reads a text and an error of 1 MB each: one that is not freed shows.
  let script = newScript()
  doAssert script.text(script.run("text.js", "'x'.repeat(1 << 20)")).len == 1 shl 20
  try:
    discard script.run("error.js", "throw new Error('x'.repeat(1 << 20))")
    doAssert false
  except ScriptError as thrown:
    doAssert thrown.msg.len == 1 shl 20

proc memory(): int =
  ## The memory that the process has, in KiB.
  readFile("/proc/self/statm").splitWhitespace[1].parseInt * 4

proc expectSteady(what: string, first, rounds: int, round: proc ()) =
  ## What stays behind makes the process grow every time, and what an allocator keeps for later does not. So only a third
  ## growth in a row fails.
  const allowed = 4096
  for attempt in 1 .. 3:
    for _ in 1 .. first: round()
    let before = memory()
    for _ in 1 .. rounds: round()
    let after = memory()
    echo "  ", what, ": ", before, " KiB, and ", after, " KiB after ", rounds, " more"
    if after - before <= allowed: return
  doAssert false, what & " left memory behind"

proc defineFailing(script: Script, alive: ptr int) =
  let
    counted = new Counted
    listening = new Counted
  counted.alive = alive
  listening.alive = alive
  script.onUnhandledRejection proc (engine: Engine, reason: Value) = doAssert listening.alive != nil
  script.define "fail", proc (arguments: Arguments): float =
    doAssert counted.alive[] == 2
    let nothing: seq[float] = @[]
    nothing[arguments.len] # an IndexDefect

proc exceptionInACallback() =
  var alive = 2
  block:
    let script = newScript()
    script.defineFailing(addr alive)
    let text = script.run("fail.js", "try { fail(1) } catch (error) { String(error) }")
    doAssert script.text(text).startsWith("TypeError: index out of bounds"), script.text(text)
    script.define "latin1", proc (arguments: Arguments): float =
      raise newException(ValueError, "caf\xe9")
    let other = script.run("latin1.js", "try { latin1() } catch (error) { String(error) }")
    doAssert script.text(other) == "TypeError: the program's error is not UTF-8"
  doAssert alive == 0, "a closure outlived its engine"

proc onAThread() {.thread.} = runOnce()

let text = readFile(paramStr(1))
expected = cast[cstring](allocShared0(text.len + 1))
copyMem(expected, text.cstring, text.len)
exceptionInACallback()
valuesLetGoOf()
expectSteady("Nim: engines one after another", 40, 200, proc () = runOnce())
expectSteady("Nim: long texts and errors", 10, 40, proc () = readMuch())
expectSteady("Nim: engines on threads that end, 4 at a time", 10, 60, proc () =
  var threads: array[4, Thread[void]]
  for thread in threads.mitems: createThread(thread, onAThread)
  joinThreads(threads))
doAssert goccia_shutdown() == GOCCIA_OK
