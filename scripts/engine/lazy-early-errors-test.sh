#!/bin/bash
# scripts/engine/lazy-early-errors-test.sh [GOCCIA]: early errors inside functions that are never called. Lazily, the
# engine host compiles a function at its first call, so only the pre-parse (Goccia.PreParse) sees such a body before the
# script runs; each case below is refused before anything runs, lazily and with GOCCIA_LAZY=0, and each valid
# neighbour runs. The cases:
# - a cover-initialized name ({y = 1}) in the object of a member or call that is assigned to (#3700): ES2026 13.2.5.1
#   makes CoverInitializedName an early error outside a pattern, and an object literal followed by .x or [k] is no
#   longer one;
# - a rest element or rest property with an initializer (#2710): ES2026 13.15.5 gives neither an Initializer;
# - a regular expression literal whose pattern is invalid, whatever words it holds (#3122); a repetition count beyond
#   the RegExp compiler's limit is no early error and throws when the literal is evaluated;
# - the value of an assignment to a call in non-strict code (#3724): the assignment itself is no early error there
#   (ES2026 B.3.9) and its value is never evaluated, but what is an early error elsewhere is one in the value too.
# Prints one line per failing case and exits 1 when any fails.
set -u
ENGINE=${1:-build/engine/goccia}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
fails=0

SHORTHAND='compile error: Invalid shorthand property initializer'
COVER='parse error: Cover initialized names are only valid in destructuring patterns'
TARGET='parse error: Invalid destructuring target'
REST='parse error: Rest element may not have a default initializer'
QUANT='compile error: Invalid regular expression: /(quantifier bound too large/: Unterminated capturing group'
QUANT_THEN='compile error: Invalid regular expression: /a{99999999}(/: Unterminated capturing group'

# refused NAME BODY EXPECTED: BODY, inside each kind of function that is never called, is the error EXPECTED
refused() {
  local name=$1 body=$2 want=$3 wrap i got lazy
  local wraps=(
    'function f() { %s }'
    'const f = () => { %s };'
    'class C { m() { %s } }'
    'class C { static m() { %s } }'
    'class C { x = () => { %s }; }'
    'function* g() { %s }'
    'async function h() { %s }'
    'const f = async () => { %s };'
    'function f(a = () => { %s }) {}'
    'function f() { function g() { %s } }'
    'const p = { get m() { %s } };'
  )
  i=0
  for wrap in "${wraps[@]}"; do
    printf "var o = {}, k = 0;\n$wrap\nconsole.log(\"ran\");\n" "$body" > "$D/$name-$i.js"
    for lazy in 1 0; do
      got=$(GOCCIA_LAZY=$lazy timeout 20 "$ENGINE" "$D/$name-$i.js" 2>&1); rc=$?
      if [ "$got" != "$want" ] || [ $rc -ne 1 ]; then
        echo "FAIL $name in '$wrap' GOCCIA_LAZY=$lazy: exit $rc, output: $got (want exit 1: $want)"
        fails=$((fails + 1))
      fi
    done
    i=$((i + 1))
  done
}

# refused_file NAME SOURCE EXPECTED: the whole file SOURCE is the error EXPECTED, lazily and eagerly
refused_file() {
  local name=$1 src=$2 want=$3 got lazy
  printf '%s\n' "$src" > "$D/$name.js"
  for lazy in 1 0; do
    got=$(GOCCIA_LAZY=$lazy timeout 20 "$ENGINE" "$D/$name.js" 2>&1); rc=$?
    if [ "$got" != "$want" ] || [ $rc -ne 1 ]; then
      echo "FAIL $name GOCCIA_LAZY=$lazy: exit $rc, output: $got (want exit 1: $want)"
      fails=$((fails + 1))
    fi
  done
}

# runs NAME SOURCE EXPECTED: SOURCE runs and prints EXPECTED, lazily and eagerly
runs() {
  local name=$1 src=$2 want=$3 got lazy
  printf '%s\n' "$src" > "$D/$name.js"
  for lazy in 1 0; do
    got=$(GOCCIA_LAZY=$lazy timeout 20 "$ENGINE" "$D/$name.js" 2>&1); rc=$?
    if [ "$got" != "$want" ] || [ $rc -ne 0 ]; then
      echo "FAIL $name GOCCIA_LAZY=$lazy: exit $rc, output: $got (want exit 0: $want)"
      fails=$((fails + 1))
    fi
  done
}

# #3700: the object literal is the object of the target, so it is never read again as a pattern
refused cover-array '[{y = 1}.x = 1];' "$SHORTHAND"
refused cover-paren '({y = 1}).x = 1;' "$SHORTHAND"
refused cover-compound '[{y = 1}.x += 1];' "$SHORTHAND"
refused cover-computed '[{a, y = 1}[k] = 1];' "$SHORTHAND"
refused cover-chain '[{y = 1}.x.y = 1];' "$SHORTHAND"
refused cover-nested '[[{y = 1}.x = 1]];' "$SHORTHAND"
refused cover-inner '[{a: {y = 1}}.x = 1];' "$SHORTHAND"
refused cover-default '(a = [{y = 1}.x = 1]) => a;' "$SHORTHAND"
refused cover-comma '0, {y = 1}.x = 1;' "$SHORTHAND"
refused cover-pattern-member '[{y = 1}.x] = [];' "$COVER"
refused cover-object-pattern-member '({a: {y = 1}.x} = {});' "$COVER"
refused cover-for-of 'for ({y = 1}.x of []);' "$COVER"
refused cover-for-of-pattern 'for ([{y = 1}.x] of []);' "$COVER"
refused cover-call-target '[{y = 1}.x()] = [];' "$TARGET"

# #2710: an initializer on a rest element or rest property, whatever its target
refused rest-member '[...o.x = 1] = [];' "$REST"
refused rest-computed '[...o["x"] = 1] = [];' "$REST"
refused rest-name 'let r; [...r = 1] = [];' "$REST"
refused rest-pattern '[...[r] = []] = [];' "$REST"
refused rest-for-of 'for ([...o.x = 1] of [[]]);' "$REST"
refused rest-object-member '({...o.x = 1} = {});' "$REST"
refused rest-object-name 'let r; ({...r = 1} = {});' "$REST"
# a private target, one form per file: the first error stops the parse
refused_file rest-private-array 'class C {
  #x;
  m() { [...this.#x = 1] = []; }
}
console.log("ran");' "$REST"
refused_file rest-private-object 'class C {
  #x;
  n() { ({ ...this.#x = 1 } = {}); }
}
console.log("ran");' "$REST"

# #3122: the pattern's own words do not decide whether its error is early
refused regexp-words '/(quantifier bound too large/;' "$QUANT"
refused regexp-words-dead 'if (false) { /(quantifier bound too large/; }' "$QUANT"
refused regexp-words-try 'try { /(quantifier bound too large/; } catch (e) {}' "$QUANT"
refused_file regexp-top 'if (false) { /(quantifier bound too large/; }
console.log("ran");' "$QUANT"
# a count beyond the limit does not hide a syntax error after it
refused regexp-limit-then-error '/a{99999999}(/;' "$QUANT_THEN"

# #3724: the value of an assignment to a call, at the top level and in a function that is never called
CTOR='compile error: A class may only have one constructor'
JUMP='compile error: Illegal break or continue statement: no such target'
NEW_IMPORT='compile error: Cannot use new with import'
ARGS="compile error: 'arguments' is not allowed in class field initializer or static initialization block"
YIELD="compile error: Unexpected reserved word 'yield'"
SUPER="compile error: 'super' keyword unexpected here"
GROUP='compile error: Invalid regular expression: /(/: Unterminated capturing group'
# refused_value NAME VALUE EXPECTED
refused_value() {
  local n=0 op
  for op in = += '**='; do
    refused_file "$1-top-$n" "function g() {}
if (false) g() $op $2;
console.log(\"ran\");" "$3"
    refused_file "$1-body-$n" "function g() {}
const f = () => { g() $op $2; };
console.log(\"ran\");" "$3"
    n=$((n + 1))
  done
}
refused_value value-cover '{y = 1}' "$SHORTHAND"
refused_value value-cover-nested '[() => [{y = 1}]]' "$SHORTHAND"
refused_value value-super '() => super.x' "$SUPER"
refused_value value-new-import 'new import("x")' "$NEW_IMPORT"
refused_value value-constructors 'class { constructor() {} constructor() {} }' "$CTOR"
refused_value value-jump 'function () { break; }' "$JUMP"
refused_value value-arguments 'class { x = arguments }' "$ARGS"
refused_value value-yield 'function () { "use strict"; yield; }' "$YIELD"
refused_value value-regexp '/(/' "$GROUP"
refused_file value-new-target 'function g() {}
if (false) g() = new.target;
console.log("ran");' 'compile error: new.target expression is not allowed here'

# the valid neighbours
runs value-not-evaluated 'const log = [];
function g() { log.push("call"); return {}; }
const f = (op) => { try { op(); } catch (e) { log.push(e.name); } };
f(() => { g() = log.push("value"); });
f(() => { g() += class { static x = log.push("value"); }; });
f(function () { g() = [new.target, arguments, ...log.splice(0)]; });
console.log(log.join());' 'call,ReferenceError,call,ReferenceError,call,ReferenceError'
runs cover-pattern 'const f = () => { let y; [{y = 1}] = [{}]; return y; };
console.log(f());' '1'
runs cover-object-pattern 'const f = () => { let y; ({a: {y = 2}} = {a: {}}); return y; };
console.log(f());' '2'
runs cover-arrow-param 'const f = () => (({y = 3}) => y)({});
console.log(f());' '3'
runs cover-for-of-head 'const f = () => { let y; for ({y = 4} of [{}]); return y; };
console.log(f());' '4'
runs cover-member-read 'const f = () => [{y: 5}.y];
console.log(f()[0]);' '5'
runs rest-member-target 'const f = () => { const o = {}; [...o.x] = [1, 2]; return o.x.length; };
console.log(f());' '2'
runs rest-object-target 'const f = () => { let r; ({...r} = {a: 6}); return r.a; };
console.log(f());' '6'
runs rest-plain-expressions 'const f = () => { let r; const a = [...r = [8]]; const b = ({...r = {c: 9}}); return a[0] + b.c; };
console.log(f());' '17'
runs rest-pattern-target 'const f = () => { let a; [...[a]] = [7]; return a; };
console.log(f());' '7'
# the repetition-count limit: no early error, thrown when the literal is evaluated
runs regexp-limit 'function f() { return /a{99999999}/; }
if (false) { /a{99999999}/; }
let r;
try { f(); r = "made"; } catch (e) { r = e.name; }
console.log(r);' 'SyntaxError'

if [ $fails -ne 0 ]; then exit 1; fi
echo "lazy-early-errors-test: all cases passed"
