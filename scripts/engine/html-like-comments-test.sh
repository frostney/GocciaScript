#!/bin/bash
# scripts/engine/html-like-comments-test.sh [GOCCIA]: ES2026 B.1.1 HTML-like comments in the engine host's Script code
# (ADR 0222). Under --compat-annex-b the entry, a body the pre-parse leaves to be compiled on its first call, direct
# and indirect eval code and a Function's parameters and body read them; without it none does, and <!-- is the
# operators <, ! and --. Each case runs lazily and with GOCCIA_LAZY=0. Prints one line per failing case and exits 1
# when any fails.
set -u
ENGINE=${1:-build/engine/goccia}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
fails=0

cat > "$D/html.js" <<'JS'
let y = 1;
const entry = 2 <!--y
;
function lazyBody(b) {
  return 2 <!--b
  ;
}
const direct = eval("let q = 1; 2 <!--q\n");
const indirect = (0, eval)("var r = 1; 2 <!--r\n");
let close;
try { close = eval("1\n--> a close comment\n"); } catch (e) { close = e.name; }
const body = Function("b", "return 2 <!--b\n")(1);
let params;
try { params = Function("a <!-- a comment", "return a")(7); } catch (e) { params = e.name; }
console.log([entry, lazyBody(1), direct, indirect, close, body, params].join(" "));
JS

# check FLAGS EXPECTED: the output of html.js, lazily and eagerly compiled
check() {
  local flags=$1 want=$2 lazy got status
  for lazy in 1 0; do
    got=$(GOCCIA_LAZY=$lazy "$ENGINE" $flags "$D/html.js" 2>&1)
    status=$?
    if [ "$got" != "$want" ] || [ $status -ne 0 ]; then
      echo "FAIL flags '$flags' GOCCIA_LAZY=$lazy: got '$got' (exit $status), want '$want'"
      fails=$((fails + 1))
    fi
  done
}

# entry, lazy body, direct eval, indirect eval, --> in eval, Function body, Function parameters
check --compat-annex-b '2 2 2 2 1 2 7'
check '' 'false false false false SyntaxError false SyntaxError'

if [ $fails -ne 0 ]; then exit 1; fi
echo "html-like-comments-test: all cases passed"
