## Shows that the program in examples/libgoccia/nim leaves no memory behind, over many engines on one thread and on many
## threads that end, and that an exception in a function of the program's reaches the script as an error.
## languages-test.sh runs it and gives it what the program prints.

import std/[os, strutils]
import ../../../examples/libgoccia/nim/[checkout, goccia]

type Counted = object ## kept by a closure that the library owns: destroyed only when the library calls the clean-up
  alive: ptr int

proc `=destroy`(counted: Counted) =
  if counted.alive != nil: dec counted.alive[]

var expected: cstring # on the shared heap, for every thread to read

proc runOnce() =
  var printed = ""
  checkout(proc (line: string) = printed.add line & "\n")
  doAssert printed == $expected, printed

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
  ## growth in a row fails, as in library-test.c.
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
  let counted = new Counted
  counted.alive = alive
  script.define "fail", proc (engine: Engine, arguments: openArray[Value]): float =
    doAssert counted.alive[] == 1
    let nothing: seq[float] = @[]
    nothing[arguments.len] # an IndexDefect

proc exceptionInACallback() =
  var alive = 1
  block:
    let script = newScript()
    script.defineFailing(addr alive)
    let text = script.run("fail.js", "try { fail(1) } catch (error) { String(error) }")
    doAssert script.text(text).startsWith("TypeError: index out of bounds"), script.text(text)
  doAssert alive == 0, "the closure outlived its engine"

proc onAThread() {.thread.} = runOnce()

let text = readFile(paramStr(1))
expected = cast[cstring](allocShared0(text.len + 1))
copyMem(expected, text.cstring, text.len)
exceptionInACallback()
expectSteady("Nim: engines one after another", 40, 200, proc () = runOnce())
expectSteady("Nim: long texts and errors", 10, 40, proc () = readMuch())
expectSteady("Nim: engines on threads that end, 4 at a time", 10, 60, proc () =
  var threads: array[4, Thread[void]]
  for thread in threads.mitems: createThread(thread, onAThread)
  joinThreads(threads))
doAssert goccia_shutdown() == GOCCIA_OK
