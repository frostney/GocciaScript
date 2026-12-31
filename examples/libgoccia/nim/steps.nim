## Three steps in Nim: run a line of JavaScript, give the script a function, and call one of the script's. The first page
## of gocciascript.dev shows what follows each `step` comment.
##
## On Linux, with the package of libgoccia unpacked in $GOCCIA_DIR, an absolute path: nim c -r steps.nim

import scripting

# step: run
let script = newScript()

let answer = script.run("answer.js", "6 * 7")
echo script.text(answer)

# step: say
script.define "say", proc (arguments: Arguments) =
  echo "The script says: ", arguments.text(0)

discard script.run("say.js", """say("good morning")""")

# step: shout
let shout = script.run("shout.js",
  "(text) => text.toUpperCase()")
let coffee = script.newText("coffee")
echo script.text(script.call(shout, coffee))
