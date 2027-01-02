## A small till in Nim whose rules are a script: it gives the script a function, calls the script's functions, reads
## what they return and throw, and waits for a timer and a promise.
##
## On Linux, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: nim c -r checkout.nim
##
## `scripting.nim` has the engine and says who owns what.

import goccia, scripting

const Rules = """
globalThis.total = (names) => names.reduce((sum, name) => sum + price(name), 0);
globalThis.checkout = async (names) => {
  await new Promise((done) => setTimeout(done, 10));
  return `${names.length} items, ${total(names).toFixed(2)} euros`;
};
6 * 7;
"""

proc checkout*(print: proc (line: string) {.gcsafe.}) =
  ## What the till does, on an engine of its own.
  let script = newScript()
  script.onUnhandledRejection proc (engine: Engine, reason: Value) =
    print("nobody handled " & engine.text(reason))
  script.define "price", proc (arguments: Arguments): float =
    let name = arguments.text(0)
    case name
    of "tea": 3.25
    of "cup": 5.5
    else: raise newException(ValueError, "no price for " & name)

  # run the script, and read the value of its last line
  print("the script ends with " & $script.number(script.run("checkout.js", Rules)).int)

  # call its functions
  let
    total = script.global("total")
    checkout = script.global("checkout")
    basket = script.json("""["tea", "cup"]""")
    unknown = script.json("""["milk"]""")
  print("tea and a cup cost " & $script.number(script.call(total, basket)))

  # what it throws comes back as an error
  try:
    discard script.call(total, unknown)
  except ScriptError as thrown:
    doAssert thrown.status == GOCCIA_THROWN
    print(thrown.file & ", line " & $thrown.line & ": " & thrown.kind & ": " & thrown.msg)

  # an async function returns a promise
  let promise = script.call(checkout, basket)
  print(script.text(script.settled(promise)))

  # nobody waits for this one, so its error goes to the listener above
  discard script.call(checkout, unknown)
  script.finish()

when isMainModule:
  checkout(proc (line: string) = echo line)
  # ends the threads that the library made. A program calls it once, when it has no engine left
  discard goccia_shutdown()
