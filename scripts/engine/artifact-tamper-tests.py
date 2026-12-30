#!/usr/bin/env python3
"""A class field's and an enum member's definition in a tampered bytecode file, in every tier of the engine.

opDefField trusts its receiver register to hold an object, and in code read from a file (Goccia.Artifact) every
tier checks that instead of handing the instruction to Execute: Execute, FastLoop, the baseline JIT (inline and
in JH_DefField) and the optimizing tier (its receiver guard, which deoptimizes to Execute). Each case compiles a
small program with GocciaBundler, points the receiver of the class's first field definition at the register that
holds the field's value, and runs the file with GocciaRunner. The value is an object for a while, so the code
gets hot in the tier the case names, and then a number: the run must end in Execute's TypeError ("Invalid
bytecode: ...") at that point, not a crash or a write through a number.

opDefEnumMember is checked the same way (Execute, FastLoop, and JH_DefField for the baseline JIT; the optimizing
tier does not take it). Its cases point the receiver of an enum's first member definition at the register that
holds the member's value: while that is an object the member lands on it, and the next initializer defines the
member on the enum, so the declaration still finishes.

In code read from a file an enum member's definition also never takes or fills its inline cache, which is right
only for the compiler's code. A case holds that in each tier: the member is named prototype and its receiver is
pointed at its value, ordinary objects with a function's shape for a while, which would fill the cache, and then a
function, whose own prototype property must refuse the member with a TypeError.

No two instructions share an inline cache in a file, except the two pairs the compiler makes for one reference
(#3435). Two enums declared in one function, with one's first member definition turned into a class field's
(opDefField) and both pointed at one cache, must be refused. So must a store pointed at a read's cache: a global
store, an assignment's store (opSetGlobalRef) and a property store at a global read's, a property store at a
string's property read's, and at a class field's define, and a global store at the read of a global const; a global
read pointed at the pair of a store to a global name resolved before its value (opHasGlobalRef, opSetGlobalRef),
before that pair in the code and, as a third instruction on its cache whose refusal names the pair, after it; and a
property read pointed at a super compound assignment's pair (opGetSuperB, opSetSuperB), whose refusal names the pair
too. Each of these programs runs as compiled with the loop count of a tier, and is then tampered with: on a build
without the check, a store pointed at a read's or define's cache writes a read-only global or property, defines an
own property past an inherited setter, or, in the baseline JIT, writes the const. The compiler's own pairs, found in
the file by their caches' keys, must load and run in each tier.

Three cases tamper with a module's import reads (opModGetC, and opModGetUC in a nested function): one points a read
at an array the module made, which must be refused as a cell table; one turns every read into a copy of the table,
which must hand JavaScript only an inert object, with no array, property or cell to reach (#2421); and one points
a read's cache register, then a nested read's cache and table upvalues, outside what the function has, which the
verifier must refuse (#2384).

A case drops the name of a Script's typed global var (strict-types) from the file: the verifier must refuse the
file rather than declare a var with no name.

The last case tampers with the operands that keep flags beside a register or an index (#3000): opRegExp's flags in
B (a bit past the eight flags, or u and v together), opDefGetterC's and opAddPriv's C (a flag bit they do not
have), opDefGetter's C (a name index past the constants, with its enumerable flag set, which must name that index
and not one with the flag's bit in it), and opAddPriv's accessor pair (getter and setter in R[B] and R[B + 1], with
B the last register). It also moves the operands that changed place: opRegExp's pattern index in C past the
constants and onto a number, and the register in the low 16 bits of opDefGetterC's and opAddPriv's C past the
function's registers. The verifier must refuse each, with its own message.

Another case gives a closure 66,001 upvalue descriptors and points its opGetUpv at one after another: an index up to
66,000 must read the binding, interpreted and compiled, though 16 bits do not hold it, and the verifier must refuse one past them,
in whichever of the operand's 40 bits it is (#3000, #3120).

A case rewrites a module's requests, written as the type's length in decimal digits, U+0001, the type and the
specifier since bytecode version 211 (#3116), into text in no such form: the verifier must refuse each.

Another case edits a module's record so that its parts disagree, one rule at a time (#3605): an import, an indirect
export, a star export and the evaluation order each naming a request the module does not have, a request named
twice, named by nothing or with no place, the evaluation order naming a request twice in one phase, deferring one an import needs eagerly or
one no deferred namespace import names, or leaving out the request of a deferred namespace import or evaluating it
eagerly, an import in another's cell, under a name another import has, with an export name, with no place, half a
place or a negative one, with a name that is not well-formed UTF-16 or with the mark of a name that spells a kind
of import before a text that is no kind, a local export of an imported binding, in an import's cell, with
a place or with an ill-formed name, an indirect export with a cell or a local name, an export name declared twice, a
cell no declaration has, a negative cell count, and top-level await the module's function does not have: the
verifier must refuse each with its own message. Two edits agree with themselves but name a cell the module's code
does not make (an import added with the cells moved up, an export added): linking must refuse them before a
namespace or an importer reads the cell.

A case compiles imports and re-exports of the string names "*namespace*", "*defernamespace*" and "*source*" (#3660):
the file must hold each with its mark before it and the kinds as their texts, and must give the names' bindings
when it runs. Edited to hold one such name as a kind's text, as a file written before names were told apart from
kinds holds it, it must read as that kind; edited to hold a kind in the form a module record holds it in memory,
it must be refused.

One more turns the kind of a throw (opThrowConst's B) into 2, which no compiler writes since bytecode version 210:
the verifier must refuse it.

Prints "OK <case>" or "BAD <case>: <what>" per case and exits 1 when one is BAD.

Usage: artifact-tamper-tests.py <GocciaBundler> <GocciaRunner>   (run from the repository root)"""
import concurrent.futures, os, re, struct, subprocess, sys, tempfile

BUNDLER, RUNNER = sys.argv[1], sys.argv[2]
FLAGS = ['--compat-traditional-for-loop']
EXPECT = "TypeError: Invalid bytecode: an instruction's operand is not the kind it requires at "


def opcode(name):
    # comments go first: one may hold "));", which would end the enumeration early
    src = open(os.path.join('source', 'engine', 'Goccia.Instructions.pas')).read()
    src = re.sub(r'//[^\n]*', '', re.sub(r'\{.*?\}', '', src, flags=re.S))
    body = re.search(r'TOp\s*=\s*\((.*?)\);', src, re.S).group(1)
    return [x.strip() for x in body.split(',') if x.strip()].index(name)


OP_DEFFIELD = opcode('opDefField')
OP_DEFENUMMEMBER = opcode('opDefEnumMember')
OP_MODGET = opcode('opModGet')
OP_MODGETC = opcode('opModGetC')
OP_MODGETUC = opcode('opModGetUC')
OP_MOV = opcode('opMov')
OP_GETUPV = opcode('opGetUpv')
OP_REGEXP = opcode('opRegExp')
OP_DEFGETTERC = opcode('opDefGetterC')
OP_ADDPRIV = opcode('opAddPriv')
OP_DEFGETTER = opcode('opDefGetter')
OP_THROWCONST = opcode('opThrowConst')
OP_GETGLOBAL = opcode('opGetGlobal')
OP_SETGLOBAL = opcode('opSetGlobal')
OP_HASGLOBALREF = opcode('opHasGlobalRef')
OP_SETGLOBALREF = opcode('opSetGlobalRef')
OP_GETPROP = opcode('opGetProp')
OP_SETPROP = opcode('opSetProp')
OP_GETSUPERB = opcode('opGetSuperB')
OP_SETSUPERB = opcode('opSetSuperB')

# (case, switch point, program): the field x's value comes from g() or G, an object until the switch point
CASES = []
for tier, n in (('interpreter', 50), ('baseline JIT', 3000), ('hot loop', 60000)):
    CASES.append((tier, n, '''let n = 0;
const g = () => { n++; return n < %d ? { k: n } : 5; };
class C { x = g(); y = 1; }
let last;
try { for (let i = 0; i < %d; i++) last = new C(); console.log("no throw", n); }
catch (e) { console.log(e.constructor.name + ": " + e.message + " at " + n); }
''' % (n, n + 10)))
# the optimizing tier inlines V's constructor and field initializer into plus; G turns into a number on run j
for j in (20, 99):
    CASES.append(('optimizing tier, run %d' % j, j, '''let G = { k: 1 };
class V {
  x = G;
  y = 1;
  constructor(a, b, c) { this.a = a; this.b = b; this.c = c; }
  plus(o) { return new V(this.a + o.a, this.b + o.b, this.c + o.c); }
}
const one = new V(1, 2, 3);
const run = (k) => { let acc = new V(0, 0, 0); for (let i = 0; i < k; i++) acc = acc.plus(one); return acc.a; };
let j = 0;
try { for (j = 0; j < 100; j++) { if (j === %d) G = 5; run(3000); } console.log("no throw", j); }
catch (e) { console.log(e.constructor.name + ": " + e.message + " at " + j); }
''' % j))

# (case, switch point, program): the member x's value comes from g(), an object until the switch point; the
# member y's initializer defines x on the enum as the member it would have been
ENUM_CASES = []
for tier, n in (('interpreter', 50), ('baseline JIT', 3000), ('hot loop', 60000)):
    ENUM_CASES.append(('enum member, ' + tier, n, '''let n = 0;
const g = () => { n++; return n < %d ? { k: n } : 5; };
const make = () => {
  enum E { x = g(), y = (Object.defineProperty(E, "x", { value: 1, enumerable: true }), 2) }
  return E;
};
let last;
try { for (let i = 0; i < %d; i++) last = make(); console.log("no throw", n); }
catch (e) { console.log(e.constructor.name + ": " + e.message + " at " + n); }
''' % (n, n + 10)))

# (case, switch point, program): the member named prototype gets g()'s value, an ordinary object with the shape of
# a function until the switch point and then a function, whose own prototype property is not configurable
ENUM_FUNCTION_FLAGS = FLAGS + ['--compat-function']
ENUM_FUNCTION_CASES = []
for tier, n in (('interpreter', 50), ('baseline JIT', 3000), ('hot loop', 60000)):
    ENUM_FUNCTION_CASES.append(('enum member on a function, ' + tier, n, '''let n = 0;
const shaped = () => {
  const o = Object.setPrototypeOf({}, Function.prototype);
  Object.defineProperty(o, "length", { value: 0, configurable: true });
  Object.defineProperty(o, "name", { value: "", configurable: true });
  return o;
};
const g = () => { n++; return n < %d ? shaped() : function () {}; };
const make = () => {
  enum E { prototype = g(), y = (Object.defineProperty(E, "prototype", { value: 1, enumerable: true }), 2) }
  return E;
};
let last;
try { for (let i = 0; i < %d; i++) last = make(); console.log("no throw", n); }
catch (e) { console.log(e.constructor.name + ": " + e.message + " at " + n); }
''' % (n, n + 10)))

# two enums in one function; d is the descriptor of F's member a while F is being declared
SHARED_CACHE_PROGRAM = '''let d, readOnly = 0, writable = 0;
const make = () => {
  enum E { a = 1, b = 2 }
  enum F { a = 1, b = (d = Object.getOwnPropertyDescriptor(F, "a"), 2) }
  return F;
};
for (let i = 0; i < %d; i++) {
  make();
  if (!d.writable && !d.configurable) readOnly++;
  if (d.writable && d.configurable) writable++;
}
console.log("read-only", readOnly, "writable", writable);
'''
SHARED_CACHE_RUNS = 50


def defines(data, op):
    """the file offsets of the instructions of opcode op, DefField or DefEnumMember (A, B registers and a small IC
    index): an instruction is a little-endian u64, opcode | A << 8 | B << 24 | C << 40"""
    hits = []
    for off in range(len(data) - 8):
        if data[off] != op:
            continue
        (ins,) = struct.unpack_from('<Q', data, off)
        a, b, c = (ins >> 8) & 0xFFFF, (ins >> 24) & 0xFFFF, ins >> 40
        if a < 32 and b < 32 and c < 8 and a != b:
            hits.append((off, b, c))
    return hits


def run_case(tmp, name, n, program, op=OP_DEFFIELD,
             what='DefField instructions, expected the two fields x and y', flags=FLAGS, want=None):
    js = os.path.join(tmp, 'case.js')
    gbc = os.path.join(tmp, 'case.gbc')
    open(js, 'w').write(program)
    p = subprocess.run([BUNDLER] + flags + [js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = bytearray(open(gbc, 'rb').read())
    hits = defines(data, op)
    if len(hits) != 2:
        return 'found %d %s (has the encoding changed?)' % (len(hits), what)
    off, b, c = hits[0]
    struct.pack_into('<Q', data, off, op | (b << 8) | (b << 24) | (c << 40))
    open(gbc, 'wb').write(data)
    p = subprocess.run(['bash', '-c', 'ulimit -v 4000000; exec "$@"', 'goccia', RUNNER] + flags + [gbc],
                       capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace').splitlines()
    lines = [l for l in out if not l.startswith('Running ') and 'Lex:' not in l]
    if want is None:
        want = EXPECT + str(n)
    if p.returncode != 0 or lines != [want]:
        return 'rc %d, got %r, expected %r' % (p.returncode, (lines + [p.stderr.decode('utf-8', 'replace')])[:3], want)
    return None


def run_shared_cache_case(tmp, n, field_first):
    """two enums' first member definitions pointed at one inline cache, one of them turned into a class field's
    define (opDefField): E's when field_first, so the field's define comes before F's member, else F's, so E's
    member comes before the field. The verifier refuses the file: a cache has one instruction (#3435). Before it
    did, the file ran, and Execute's uncached enum member define (Goccia.VM) kept each define's own attributes."""
    js = os.path.join(tmp, 'shared.js')
    gbc = os.path.join(tmp, 'shared.gbc')
    open(js, 'w').write(SHARED_CACHE_PROGRAM % n)
    p = subprocess.run([BUNDLER] + FLAGS + [js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = bytearray(open(gbc, 'rb').read())
    hits = defines(data, OP_DEFENUMMEMBER)
    if len(hits) != 4:
        return ('found %d DefEnumMember instructions, expected the members a and b of E and of F '
                '(has the encoding changed?)' % len(hits))
    off_e, off_f = hits[0][0], hits[2][0]
    (ins_e,), (ins_f,) = struct.unpack_from('<Q', data, off_e), struct.unpack_from('<Q', data, off_f)
    cache = ins_e >> 40
    op_e, op_f = (OP_DEFFIELD, OP_DEFENUMMEMBER) if field_first else (OP_DEFENUMMEMBER, OP_DEFFIELD)
    struct.pack_into('<Q', data, off_e, (ins_e & ~0xFF) | op_e)
    struct.pack_into('<Q', data, off_f, (ins_f & 0xFFFFFFFF00) | op_f | (cache << 40))
    open(gbc, 'wb').write(data)
    p = subprocess.run(['bash', '-c', 'ulimit -v 4000000; exec "$@"', 'goccia', RUNNER] + FLAGS + [gbc],
                       capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
    m = SHARED_IC_REFUSAL.search(out)
    if p.returncode == 0 or not m or int(m.group(1)) != cache:
        return 'rc %d, expected the verifier to refuse the shared cache %d, got %r' % (p.returncode, cache, out[-300:])
    return None


# Inline caches one instruction fills and another trusts (#3435). Each program uses one key in a loop through two
# instructions with caches of their own, a read or a define and then a store. A case points one instruction's cache
# at another's in the same function, which the compiler never does, and the verifier must refuse the file. Each
# program runs with the loop count of a tier once the shared cache is filled (Execute, the baseline JIT, FastLoop):
# on a build without the check, the store writes a read-only global or property, or defines an own property past an
# inherited setter, in every tier, and the global const's store writes the const in the baseline JIT, which compiles
# the loop after a few runs whatever the count.
SHARED_IC_TIERS = (('interpreter', 50), ('baseline JIT', 3000), ('hot loop', 60000))
SHARED_IC_PREFIX = 'Object.defineProperty(globalThis, "zqRO", { value: 1, writable: false, configurable: true });\n'
SHARED_IC_GLOBAL = SHARED_IC_PREFIX + '''const two = () => 2;
let seen = 0, refused = 0;
for (let i = 0; i < %d; i++) {
  seen = zqRO;
  try { zqRO = 2; } catch (e) { refused++; }
  try { zqRO = two(); } catch (e) { refused++; }
}
console.log("zqRO", zqRO, "refused", refused);
'''
SHARED_IC_GLOBAL_PROP = SHARED_IC_PREFIX + '''const g = globalThis;
let seen = 0, refused = 0;
for (let i = 0; i < %d; i++) {
  seen = zqRO;
  try { g.zqRO = 2; } catch (e) { refused++; }
}
console.log("zqRO", zqRO, "refused", refused);
'''
SHARED_IC_STRING = '''Object.defineProperty(String.prototype, "zqRO", { value: 1, writable: false, configurable: true });
const sp = String.prototype, s = "s";
let seen = 0, refused = 0;
for (let i = 0; i < %d; i++) {
  seen = s.zqRO;
  try { sp.zqRO = 2; } catch (e) { refused++; }
}
console.log("zqRO", sp.zqRO, "refused", refused);
'''
SHARED_IC_FIELD = '''let calls = 0, own = 0, o;
class P { set zqF(v) { calls++; } }
class C extends P {
  zqF = 1;
  zqG = (o = Object.create(C.prototype), o.zqF = 2, Object.hasOwn(o, "zqF") ? own++ : 0);
}
for (let i = 0; i < %d; i++) new C();
console.log("setter", calls, "own", own);
'''
# a global const: the read and the store are compiled for the unresolved name zqJ, and the file's keys are renamed
# zqK, the const's name. As compiled every store throws; with the store pointed at the read's cache, which holds the
# const's index (Depth -2 - the index), the baseline JIT's store took it as a binding it may write
SHARED_IC_CONST = '''const zqK = 1;
let seen = 0, refused = 0;
for (let i = 0; i < %d; i++) {
  seen = zqJ;
  try { zqJ = 2; } catch (e) { refused++; }
}
console.log("zqK", zqK, "refused", refused);
'''
# the pairs the compiler shares a cache between on purpose: a store to a global name resolved before a value that runs
# code (opHasGlobalRef, opSetGlobalRef) and a super property's compound assignment and update (opGetSuperB,
# opSetSuperB)
COMPILER_PAIRS_PROGRAM = '''globalThis.zqW = 0;
const two = () => 2;
class A { constructor() { this.v = 0; } get x() { return this.v; } set x(v) { this.v = v; } }
class B extends A { bump() { super.x += two(); super.x++; return this.v; } }
let sum = 0;
for (let i = 0; i < %d; i++) { zqW = zqW + two(); sum += new B().bump(); }
console.log("zqW", zqW, "sum", sum);
'''


def rename_key(data):
    return data.replace('zqJ'.encode('utf-16-le'), 'zqK'.encode('utf-16-le'))


IDENT = re.compile(r'[A-Za-z_$][A-Za-z0-9_$]*$')


def cache_tables(data):
    """each function's inline cache keys and where they start: a count, then each key as a length and UTF-16 code
    units (an internal key as -2 - its index), then the kind of the global declarations (0 to 2)"""
    tables = []
    off = 0
    while off < len(data) - 8:
        (n,) = struct.unpack_from('<i', data, off)
        if not 1 <= n <= 4096:
            off += 1
            continue
        p, keys = off + 4, []
        for _ in range(n):
            if p + 4 > len(data):
                break
            (k,) = struct.unpack_from('<i', data, p)
            if -4 <= k <= -2:
                keys.append(None)
                p += 4
                continue
            if not 1 <= k <= 64 or p + 4 + 2 * k > len(data):
                break
            try:
                key = data[p + 4:p + 4 + 2 * k].decode('utf-16-le')
            except UnicodeDecodeError:
                break
            if not IDENT.match(key):
                break
            keys.append(key)
            p += 4 + 2 * k
        if len(keys) == n and p < len(data) and data[p] <= 2:
            tables.append((off, keys))
            off = p
        else:
            off += 1
    return tables


def ic_users(data, op, flag_b=False):
    """the instructions of opcode op with small register operands (B a flag of 0 or 1 when flag_b) and a small cache
    index: their file offsets, words, cache indices, and the key of that cache in the first cache table after them
    (their function's, which follows its code) with that table's offset"""
    tables = cache_tables(data)
    hits = []
    for off in range(len(data) - 8):
        if data[off] != op:
            continue
        (ins,) = struct.unpack_from('<Q', data, off)
        a, b, c = (ins >> 8) & 0xFFFF, (ins >> 24) & 0xFFFF, ins >> 40
        if a < 64 and (b < 2 if flag_b else b < 64) and c < 64:
            table = next((t for t in tables if t[0] > off), None)
            if table and c < len(table[1]):
                hits.append((off, ins, c, table[1][c], table[0]))
    return hits


def nth_user(data, op, key, nth, flag_b=False):
    """the nth instruction of opcode op, in file order, whose cache's key is key"""
    hits = [h for h in ic_users(data, op, flag_b) if h[3] == key]
    return hits[nth] if nth < len(hits) else None


# (case, program, the instruction to tamper with and the one whose cache it takes, each as (opcode, its cache's key,
# which of them in file order), the output as compiled for n runs, the patch of the compiled file, and whether the
# tampered instruction is a third on a pair's cache, whose refusal names the pair)
SHARED_IC_CASES = [
    ('a global store sharing a global read\'s cache', SHARED_IC_GLOBAL,
     (OP_SETGLOBAL, 'zqRO', 0), (OP_GETGLOBAL, 'zqRO', 0), lambda n: 'zqRO 1 refused %d' % (2 * n), None, False),
    ('an assignment\'s store sharing a global read\'s cache', SHARED_IC_GLOBAL,
     (OP_SETGLOBALREF, 'zqRO', 0), (OP_GETGLOBAL, 'zqRO', 0), lambda n: 'zqRO 1 refused %d' % (2 * n), None, False),
    ('a global read sharing an assignment\'s pair of instructions', SHARED_IC_GLOBAL,
     (OP_GETGLOBAL, 'zqRO', 0), (OP_HASGLOBALREF, 'zqRO', 0), lambda n: 'zqRO 1 refused %d' % (2 * n), None, False),
    # the read after the loop: the verifier meets it after the pair, as a third instruction on the pair's cache
    ('a global read after an assignment\'s pair, on its cache', SHARED_IC_GLOBAL,
     (OP_GETGLOBAL, 'zqRO', 1), (OP_HASGLOBALREF, 'zqRO', 0), lambda n: 'zqRO 1 refused %d' % (2 * n), None, True),
    ('a property store sharing a global read\'s cache', SHARED_IC_GLOBAL_PROP,
     (OP_SETPROP, 'zqRO', 0), (OP_GETGLOBAL, 'zqRO', 0), lambda n: 'zqRO 1 refused %d' % n, None, False),
    ('a property store sharing a string\'s property read\'s cache', SHARED_IC_STRING,
     (OP_SETPROP, 'zqRO', 0), (OP_GETPROP, 'zqRO', 0), lambda n: 'zqRO 1 refused %d' % n, None, False),
    ('a property store sharing a class field\'s cache', SHARED_IC_FIELD,
     (OP_SETPROP, 'zqF', 0), (OP_DEFFIELD, 'zqF', 0), lambda n: 'setter %d own 0' % n, None, False),
    ('a global store sharing a global const\'s read\'s cache', SHARED_IC_CONST,
     (OP_SETGLOBAL, 'zqK', 0), (OP_GETGLOBAL, 'zqK', 0), lambda n: 'zqK 1 refused %d' % n, rename_key, False),
    ('a property read on a super compound assignment\'s pair of instructions', COMPILER_PAIRS_PROGRAM,
     (OP_GETPROP, 'v', 1), (OP_GETSUPERB, 'x', 0), lambda n: 'zqW %d sum %d' % (2 * n, 3 * n), None, True),
]
SHARED_IC_REFUSAL = re.compile(
    r"invalid bytecode in .* at instruction \d+: inline cache (\d+) is instruction \d+'s (and its pair's )?too")


def run_bytecode(gbc):
    p = subprocess.run(['bash', '-c', 'ulimit -v 4000000; exec "$@"', 'goccia', RUNNER] + FLAGS + [gbc],
                       capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace')
    lines = [l for l in out.splitlines() if not l.startswith('Running ') and 'Lex:' not in l]
    return p.returncode, lines, out + p.stderr.decode('utf-8', 'replace')


def compile_case(tmp, program, n):
    js = os.path.join(tmp, 'sharedic.js')
    gbc = os.path.join(tmp, 'sharedic.gbc')
    open(js, 'w').write(program % n)
    p = subprocess.run([BUNDLER] + FLAGS + [js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return gbc, None, 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    return gbc, open(gbc, 'rb').read(), None


def run_shared_ic_case(tmp, n, program, tamper, partner, want, patch, third):
    """the file runs as compiled (after patch); with the first instruction's cache pointed at the second's, it is
    refused, as a third instruction on a pair's cache if third"""
    gbc, data, why = compile_case(tmp, program, n)
    if why:
        return why
    if patch:
        data = patch(data)
        open(gbc, 'wb').write(data)
    rc, lines, out = run_bytecode(gbc)
    if rc != 0 or lines != [want(n)]:
        return 'as compiled: rc %d, got %r, expected %r' % (rc, (lines + [out])[:3], want(n))
    user, other = nth_user(data, *tamper), nth_user(data, *partner)
    if not user or not other or user[4] != other[4]:
        return 'found no %r and %r in one function (has the encoding changed?)' % (tamper, partner)
    tampered = bytearray(data)
    struct.pack_into('<Q', tampered, user[0], (user[1] & ((1 << 40) - 1)) | (other[2] << 40))
    open(gbc, 'wb').write(tampered)
    rc, lines, out = run_bytecode(gbc)
    m = SHARED_IC_REFUSAL.search(out)
    if rc == 0 or not m or int(m.group(1)) != other[2] or bool(m.group(2)) != third:
        return 'tampered: rc %d, expected the verifier to refuse the shared cache %d%s, got %r' % (
            rc, other[2], ' as its pair\'s' if third else '', (lines + [out])[:3])
    return None


def run_compiler_pairs_case(tmp, n):
    """the compiler's own pairs load and run: each shares its cache (one cache, its key the reference's) as compiled"""
    gbc, data, why = compile_case(tmp, COMPILER_PAIRS_PROGRAM, n)
    if why:
        return why
    for first, second, key in ((OP_HASGLOBALREF, OP_SETGLOBALREF, 'zqW'), (OP_GETSUPERB, OP_SETSUPERB, 'x')):
        a, b = nth_user(data, first, key, 0), nth_user(data, second, key, 0)
        if not a or not b or (a[2], a[4]) != (b[2], b[4]):
            return 'found no pair of opcodes %d and %d on one cache keyed %s (has the encoding changed?)' % (
                first, second, key)
    want = 'zqW %d sum %d' % (2 * n, 3 * n)
    rc, lines, out = run_bytecode(gbc)
    if rc != 0 or lines != [want]:
        return 'rc %d, got %r, expected %r' % (rc, (lines + [out])[:3], want)
    return None


MODGET_EXPECT = "TypeError: Invalid bytecode: an instruction's operand is not the kind it requires"


def run_modget_case(tmp):
    """an import's read (opModGetC: R[A] := the value of cell R[B][C], its cache empty) pointed at the register of an array the
    module made, whose element C is an object: Execute must refuse it as a cell table rather than read the object
    as a cell. Each of the module function's registers is tried in place of the read's own: one that
    holds the module's cell table reads f, and any other, the array's among them, must be refused."""
    lib = os.path.join(tmp, 'modget-lib.mjs')
    js = os.path.join(tmp, 'modget.mjs')
    gbc = os.path.join(tmp, 'modget.gbc')
    open(lib, 'w').write('export const f = 1;\n')
    open(js, 'w').write('const arr = [{ a: 1, b: 2 }];\nimport { f } from "./modget-lib.mjs";\n'
                        'const g = f;\nconsole.log("read", typeof g, arr.length);\n')
    p = subprocess.run([BUNDLER, js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    hits = []
    for off in range(len(data) - 8):
        if data[off] != OP_MODGETC:
            continue
        (ins,) = struct.unpack_from('<Q', data, off)
        a, b, c = (ins >> 8) & 0xFFFF, (ins >> 24) & 0xFFFF, ins >> 40
        if a < 32 and b < 32 and (c & 0xFFF) < 8 and (c >> 12) < 32:
            hits.append((off, ins, b))
    if len(hits) != 1:
        return 'found %d opModGetC instructions, expected the read of f (has the encoding changed?)' % len(hits)
    off, ins, b = hits[0]
    refused = 0
    for reg in range(256):
        if reg == b:
            continue
        tampered = bytearray(data)
        struct.pack_into('<Q', tampered, off, (ins & ~(0xFFFF << 24)) | (reg << 24))
        open(gbc, 'wb').write(tampered)
        p = subprocess.run(['bash', '-c', 'ulimit -v 4000000; exec "$@"', 'goccia', RUNNER, gbc],
                           capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace').splitlines()
        lines = [l for l in out if not l.startswith('Running ') and 'Lex:' not in l]
        if lines and lines[0].startswith('Error: invalid bytecode') and 'outside' in lines[0]:
            break      # past the function's registers: the verifier refuses the file
        if p.returncode == 0 and lines == ['read number 1']:
            continue   # a register that holds the module's cell table too (the %modcells parameter)
        if p.returncode != 1 or not lines or not lines[0].startswith(MODGET_EXPECT):
            return 'table register %d: rc %d, got %r, expected %r' % (
                reg, p.returncode, (lines + [p.stderr.decode('utf-8', 'replace')])[:3], MODGET_EXPECT)
        refused += 1
    if refused == 0:
        return 'no register was refused (has the encoding changed?)'
    return None


LEAK_PROGRAM = '''import { f } from "./leak-lib.mjs";
const tryIt = (fn) => { try { return fn(); } catch (e) { return e.constructor.name; } };
const look = (g) => [Array.isArray(g), typeof g, String(Object.getPrototypeOf(g)), JSON.stringify(Reflect.ownKeys(g)),
  typeof g[0], Object.isExtensible(g), tryIt(() => { new WeakMap().set(g[0], 1); return "weak key"; }),
  tryIt(() => { g[0] = 5; return "wrote"; }), tryIt(() => { Object.defineProperty(g, "0", { value: 5 }); return "defined"; }),
  JSON.stringify(g)].join(" ");
const top = f;
const inner = () => f;
console.log("top", look(top));
console.log("inner", look(inner()));
'''
LEAK_EXPECT = ['%s false object null [] undefined false TypeError TypeError TypeError {}' % w for w in ('top', 'inner')]


def run_leak_case(tmp):
    """every import read turned into a copy of the table: the module's own (opModGetC A, B) into opMov A, B, which
    copies its %modcells parameter, and the arrow's (opModGetUC A, cache, slot | table << 12) into opGetUpv A, table. JavaScript then holds the cell table,
    which must be an empty object of its own kind: no array, no own property, no cell to index (a WeakMap key), and
    neither a write nor a definition can replace a cell."""
    lib = os.path.join(tmp, 'leak-lib.mjs')
    js = os.path.join(tmp, 'leak.mjs')
    gbc = os.path.join(tmp, 'leak.gbc')
    open(lib, 'w').write('export const f = 1;\n')
    open(js, 'w').write(LEAK_PROGRAM)
    p = subprocess.run([BUNDLER, js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = bytearray(open(gbc, 'rb').read())
    hits = []
    for off in range(len(data) - 8):
        if data[off] not in (OP_MODGETC, OP_MODGETUC):
            continue
        (ins,) = struct.unpack_from('<Q', data, off)
        a, b, c = (ins >> 8) & 0xFFFF, (ins >> 24) & 0xFFFF, ins >> 40
        if a < 32 and b < 32 and (c & 0xFFF) < 8 and (c >> 12) < 32:
            hits.append((off, data[off], a, b, c >> 12))
    if sorted(h[1] for h in hits) != sorted([OP_MODGETC, OP_MODGETUC]):
        return 'found %r import reads, expected the module\'s and the arrow\'s reads of f (has the encoding changed?)' % (
            [h[1] for h in hits],)
    for off, op, a, b, table in hits:
        if op == OP_MODGETC:
            struct.pack_into('<Q', data, off, OP_MOV | (a << 8) | (b << 24))
        else:
            struct.pack_into('<Q', data, off, OP_GETUPV | (a << 8) | (table << 24))
    open(gbc, 'wb').write(data)
    p = subprocess.run(['bash', '-c', 'ulimit -v 4000000; exec "$@"', 'goccia', RUNNER, gbc],
                       capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace').splitlines()
    lines = [l for l in out if not l.startswith('Running ') and 'Lex:' not in l]
    if p.returncode != 0 or lines != LEAK_EXPECT:
        return 'rc %d, got %r, expected %r' % (p.returncode, (lines + [p.stderr.decode('utf-8', 'replace')])[:3],
                                               LEAK_EXPECT)
    return None


def run_cache_operand_case(tmp):
    """opModGetC's cache register (C >> 12) past the module function's registers, and opModGetUC's cache upvalue
    (B) and table upvalue (C >> 12) past the arrow's upvalues: the verifier refuses each file before it runs"""
    lib = os.path.join(tmp, 'cache-lib.mjs')
    js = os.path.join(tmp, 'cache.mjs')
    gbc = os.path.join(tmp, 'cache.gbc')
    open(lib, 'w').write('export const f = 1;\n')
    open(js, 'w').write('import { f } from "./cache-lib.mjs";\nconst top = f;\nconst inner = () => f;\n'
                        'console.log(top, inner());\n')
    p = subprocess.run([BUNDLER, js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    hits = {}
    for off in range(len(data) - 8):
        if data[off] not in (OP_MODGETC, OP_MODGETUC):
            continue
        (ins,) = struct.unpack_from('<Q', data, off)
        a, b, c = (ins >> 8) & 0xFFFF, (ins >> 24) & 0xFFFF, ins >> 40
        if a < 32 and b < 32 and (c & 0xFFF) < 8 and (c >> 12) < 32:
            hits.setdefault(data[off], []).append((off, ins))
    if sorted(hits) != sorted([OP_MODGETC, OP_MODGETUC]) or any(len(v) != 1 for v in hits.values()):
        return 'found %r, expected one opModGetC and one opModGetUC (has the encoding changed?)' % hits
    (offc, insc), = hits[OP_MODGETC]
    (offu, insu), = hits[OP_MODGETUC]
    slot_c, slot_u = (insc >> 40) & 0xFFF, (insu >> 40) & 0xFFF
    tampers = [
        ('cache register', offc, (insc & ((1 << 40) - 1)) | ((slot_c | (4000 << 12)) << 40), 'register 4000 outside'),
        ('cache upvalue', offu, (insu & ~(0xFFFF << 24)) | (999 << 24), 'upvalue 999 outside'),
        ('table upvalue', offu, (insu & ((1 << 40) - 1)) | ((slot_u | (999 << 12)) << 40), 'upvalue 999 outside'),
    ]
    for what, off, ins, want in tampers:
        tampered = bytearray(data)
        struct.pack_into('<Q', tampered, off, ins)
        open(gbc, 'wb').write(tampered)
        p = subprocess.run(['bash', '-c', 'ulimit -v 4000000; exec "$@"', 'goccia', RUNNER, gbc],
                           capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
        if p.returncode == 0 or want not in out:
            return '%s: rc %d, expected the verifier to refuse it (%r), got %r' % (what, p.returncode, want, out[-300:])
    return None


TYPED_NAME = 'qzxTypedGlobal'
TYPED_FLAGS = ['--strict-types', '--compat-var']


def body_lengths(data, at, end):
    """where the lengths of the function bodies stand that hold the byte at and end at end: a body's length, an i32,
    is written right before it"""
    return [off for off in range(at - 3) if off + 4 + struct.unpack_from('<i', data, off)[0] == end]


def with_part(data, at, old, new, lengths):
    """data with the bytes old at at replaced by new, and the lengths of the bodies around them set to match"""
    grown = bytearray(data)
    for off in lengths:
        struct.pack_into('<i', grown, off, struct.unpack_from('<i', data, off)[0] + len(new) - len(old))
    return bytes(grown[:at]) + new + bytes(grown[at + len(old):])


def run_typed_global_case(tmp):
    """a typed global var's entry (count u32, name as a u32 length and UTF-16 code units, type code u8) with its
    name replaced by none (length -1)"""
    js = os.path.join(tmp, 'typed.js')
    gbc = os.path.join(tmp, 'typed.gbc')
    open(js, 'w').write('var %s: number = 1;\nconsole.log(%s);\n' % (TYPED_NAME, TYPED_NAME))
    p = subprocess.run([BUNDLER] + TYPED_FLAGS + [js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    # the var names (count, then the name), then the typed vars (count, then the name and its code 1: number)
    name = struct.pack('<I', len(TYPED_NAME)) + TYPED_NAME.encode('utf-16-le')
    entry = struct.pack('<I', 1) + name + struct.pack('<I', 1) + name + bytes([1])
    if data.count(entry) != 1:
        return 'found the global var tables %d times, expected once (has the encoding changed?)' % data.count(entry)
    # after the tables: no functions, declared or nested, and the script's body ends
    at = data.index(entry)
    end = at + len(entry) + 2 * 4
    lengths = body_lengths(data, at, end)
    if data[at + len(entry):end] != bytes(8) or len(lengths) != 1:
        return 'found the lengths of %d bodies around the tables, expected 1 (has the encoding changed?)' % len(lengths)
    nameless = struct.pack('<I', 1) + name + struct.pack('<Ii', 1, -1) + bytes([1])
    open(gbc, 'wb').write(with_part(data, at, entry, nameless, lengths))
    p = subprocess.run([RUNNER] + TYPED_FLAGS + [gbc], capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
    if p.returncode == 0 or 'typed global var without a name' not in out:
        return 'rc %d, expected the verifier to refuse the file, got %r' % (p.returncode, out[-300:])
    return None


def run_throw_kind_case(tmp):
    """opThrowConst's kind 4 (an enum member with nothing to count from) made 2, an unknown one; the program's other
    kind 4, a's check that its value is a Number, String, Symbol or BigInt, comes after every member's definition"""
    ts = os.path.join(tmp, 'throw.ts')
    gbc = os.path.join(tmp, 'throw.gbc')
    open(ts, 'w').write('const one = (): number => 1;\nenum E { a = one(), b }\nconsole.log(E.b);\n')
    p = subprocess.run([BUNDLER, ts, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    kind4 = struct.pack('<I', OP_THROWCONST | (4 << 24))
    hits = [m.start() for m in re.finditer(re.escape(kind4), data)]
    if len(hits) != 2:
        return 'found opThrowConst of kind 4 %d times, expected twice' % len(hits)
    for kind, want_ok in ((4, True), (2, False)):
        ins = struct.pack('<I', OP_THROWCONST | (kind << 24))
        open(gbc, 'wb').write(data[:hits[0]] + ins + data[hits[0] + 4:])
        p = subprocess.run([RUNNER, gbc], capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
        if want_ok and (p.returncode != 0 or '2' not in out.split()):
            return 'kind %d: rc %d, expected the file to run and print 2, got %r' % (kind, p.returncode, out[-300:])
        if not want_ok and (p.returncode == 0 or 'unknown throw kind 2' not in out):
            return 'kind %d: rc %d, expected the verifier to refuse it, got %r' % (kind, p.returncode, out[-300:])
    return None


def run_request_key_case(tmp):
    """a module request is written as the type's length in decimal digits, U+0001, the type and the specifier
    (#3116): the file runs as compiled, and is refused when any one copy of a request, in its requests, its imports,
    its indirect exports, its star exports or its evaluation order, is turned into text in no such form: no digits
    first, a type longer than what follows, a length with a leading zero, or nothing"""
    js = os.path.join(tmp, 'request.js')
    gbc = os.path.join(tmp, 'request.gbc')
    open(os.path.join(tmp, 'request-dep.js'), 'w').write('export const v = "dep ran";\n')
    open(os.path.join(tmp, 'request-star.js'), 'w').write('export const s = "star ran";\n')
    open(js, 'w').write('import { v } from "./request-dep.js";\n'
                        'export { v as w } from "./request-dep.js";\n'
                        'export * from "./request-star.js";\n'
                        'console.log(v);\n')
    p = subprocess.run([BUNDLER, js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    def text(t):
        return struct.pack('<I', len(t)) + t.encode('utf-16-le')
    p = subprocess.run([RUNNER, gbc, '--allow-read=' + tmp], capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
    if p.returncode != 0 or 'dep ran' not in out:
        return 'rc %d, expected the file to run as compiled, got %r' % (p.returncode, out[-300:])
    for key, at_least in (('0\x01./request-dep.js', 4), ('0\x01./request-star.js', 3)):
        found = []
        start = data.find(text(key))
        while start >= 0:
            found.append(start)
            start = data.find(text(key), start + 1)
        # the requests, the import, the indirect export, the star export and the evaluation order hold them
        if len(found) < at_least:
            return 'found %r %d times, expected at least %d (has the form changed?)' % (key, len(found), at_least)
        for at in found:
            for form in ('x\x01./request-dep.js', '99\x01/request-dep.js', '00\x01/request-dep.js', ''):
                open(gbc, 'wb').write(data[:at] + text(form) + data[at + len(text(key)):])
                p = subprocess.run([RUNNER, gbc, '--allow-read=' + tmp], capture_output=True, timeout=120)
                out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
                if p.returncode != 1 or 'invalid module request' not in out:
                    return '%r at byte %d as %r: rc %d, expected the verifier to refuse it, got %r' % (
                        key, at, form, p.returncode, out[-300:])
    return None


def module_part(data):
    """the module record of a .gbc file: (bytes before it, its parts, bytes after it), as Goccia.Artifact writes it"""
    p = [4]

    def take(fmt):
        v = struct.unpack_from(fmt, data, p[0])[0]
        p[0] += struct.calcsize(fmt)
        return v

    def text():
        n = take('<i')
        if n <= 0:
            return ''
        s = data[p[0]:p[0] + 2 * n].decode('utf-16-le', 'surrogatepass')
        p[0] += 2 * n
        return s
    take('<H'); text(); take('<Q'); text()
    take('<i'); take('<i'); take('<B'); take('<B'); take('<B'); take('<B')
    for _ in range(take('<i')):
        text()
    take('<i')
    if take('<B') != 1:
        raise ValueError('not a module file')
    start = p[0]
    mi = {'Requests': [[text(), take('<i'), take('<i')] for _ in range(take('<i'))]}
    for t in ('Imports', 'LocalExports', 'IndirectExports'):
        mi[t] = [[text(), text(), text(), text(), take('<i'), take('<i'), take('<i')] for _ in range(take('<i'))]
    mi['StarExports'] = [text() for _ in range(take('<i'))]
    mi['EvalOrder'] = [[text(), take('<B')] for _ in range(take('<i'))]
    mi['HasTLA'] = take('<B')
    mi['SlotCount'] = take('<i')
    return data[:start], mi, data[p[0]:]


def write_module_part(mi):
    def text(s):
        e = s.encode('utf-16-le', 'surrogatepass')
        return struct.pack('<i', len(e) // 2) + e
    out = struct.pack('<i', len(mi['Requests']))
    for k, line, column in mi['Requests']:
        out += text(k) + struct.pack('<ii', line, column)
    for t in ('Imports', 'LocalExports', 'IndirectExports'):
        out += struct.pack('<i', len(mi[t]))
        for e in mi[t]:
            out += text(e[0]) + text(e[1]) + text(e[2]) + text(e[3]) + struct.pack('<iii', e[4], e[5], e[6])
    out += struct.pack('<i', len(mi['StarExports']))
    for k in mi['StarExports']:
        out += text(k)
    out += struct.pack('<i', len(mi['EvalOrder']))
    for k, eager in mi['EvalOrder']:
        out += text(k) + struct.pack('<B', eager)
    return out + struct.pack('<B', mi['HasTLA']) + struct.pack('<i', mi['SlotCount'])


def _swap_request(mi, table, field):
    other = '0\x01./entries-other.js'
    if table == 'StarExports':
        mi[table][0] = other
    elif table == 'EvalOrder':
        mi[table][0][0] = other
    else:
        mi[table][0][field] = other


def _import_twice(mi):
    """the import repeated under a new name: the compiler gives every local binding one import"""
    mi['Imports'].append(list(mi['Imports'][0]))
    mi['Imports'][1][4] = 1


def _import_added(mi):
    """an import added under a new name, with the local export's cell and the cell count moved up to make room: the
    record agrees with itself, but the module's code makes the export's cell where it was"""
    mi['Imports'].append(list(mi['Imports'][0]))
    mi['Imports'][1][1] = 'v2'
    mi['Imports'][1][4] = 1
    mi['LocalExports'][0][4] += 1
    mi['SlotCount'] += 1


def _no_place(mi):
    """an import at line 0, column 0: the compiler places every import at its declaration"""
    mi['Imports'][0][5] = 0
    mi['Imports'][0][6] = 0


def _export_added(mi):
    """a local export of a binding the module does not have, with a cell of its own: the record agrees with itself,
    but no code makes that cell"""
    mi['LocalExports'].append(['zz', 'zz', '', '', mi['SlotCount'], 0, 0])
    mi['SlotCount'] += 1


# entries.js: import { v } from dep; export { v as w } from dep; export * from star; export const own: requests dep,
# star; imports [v in cell 0]; local exports [own in cell 1]; indirect exports [w]; evaluation order [dep, star], both
# eager; two cells. Each case: what is changed, the change, the refusal it must end in, word for word (#3605).
ENTRY_CASES = [
    ('an import names a request the module does not have', lambda mi: _swap_request(mi, 'Imports', 2),
     'module entry names a request the module does not have'),
    ('an indirect export names a request the module does not have', lambda mi: _swap_request(mi, 'IndirectExports', 2),
     'module entry names a request the module does not have'),
    ('a star export names a request the module does not have', lambda mi: _swap_request(mi, 'StarExports', 0),
     'module entry names a request the module does not have'),
    ('the evaluation order names a request the module does not have', lambda mi: _swap_request(mi, 'EvalOrder', 0),
     'module entry names a request the module does not have'),
    ('a request named twice', lambda mi: mi['Requests'].append(list(mi['Requests'][0])), 'module request named twice'),
    ('the evaluation order names a request twice', lambda mi: mi['EvalOrder'].append(list(mi['EvalOrder'][0])),
     'module evaluation order names a request twice in one phase'),
    ('a request an import needs in no phase', lambda mi: mi['EvalOrder'].pop(0),
     'module request missing from the eager evaluation order'),
    ('a request nothing names', lambda mi: mi['Requests'].append(['0\x01./entries-other.js', 1, 1]),
     'module request no entry uses'),
    ('a request with no place', lambda mi: mi['Requests'][0].__setitem__(1, 0) or mi['Requests'][0].__setitem__(2, 0),
     'invalid module declaration location'),
    ('a request an import needs evaluated only as deferred',
     lambda mi: mi['EvalOrder'].__setitem__(0, [mi['EvalOrder'][0][0], 0]),
     'module request missing from the eager evaluation order'),
    ('a request deferred that no deferred namespace import names',
     lambda mi: mi['EvalOrder'].append([mi['EvalOrder'][0][0], 0]),
     'module request deferred without a deferred namespace import'),
    ('an import in another import\'s cell', lambda mi: mi['Imports'][0].__setitem__(4, 1), 'module import 0 in cell 1'),
    ('a name imported twice', _import_twice, 'module binding imported twice'),
    ('an import with an export name', lambda mi: mi['Imports'][0].__setitem__(0, 'x'), 'invalid module import'),
    ('an import with no place', _no_place, 'invalid module declaration location'),
    ('an import with a line and no column', lambda mi: mi['Imports'][0].__setitem__(6, 0),
     'invalid module declaration location'),
    ('an import at a negative line', lambda mi: mi['Imports'][0].__setitem__(5, -1),
     'invalid module declaration location'),
    ('an import name that is not well-formed UTF-16', lambda mi: mi['Imports'][0].__setitem__(3, '\ud800'),
     'module name that is not well-formed UTF-16'),
    ('a local export of an imported binding', lambda mi: mi['LocalExports'][0].__setitem__(1, 'v'),
     'invalid local module export'),
    ('a local export in an import\'s cell', lambda mi: mi['LocalExports'][0].__setitem__(4, 0),
     'local module export in cell 0, expected 1'),
    ('a local export with a place', lambda mi: mi['LocalExports'][0].__setitem__(5, 1) or
     mi['LocalExports'][0].__setitem__(6, 1), 'invalid module declaration location'),
    ('a local export name that is not well-formed UTF-16', lambda mi: mi['LocalExports'][0].__setitem__(0, '\udc00'),
     'module name that is not well-formed UTF-16'),
    ('an indirect export with a local name', lambda mi: mi['IndirectExports'][0].__setitem__(1, 'w'),
     'invalid indirect module export'),
    ('an indirect export with a cell', lambda mi: mi['IndirectExports'][0].__setitem__(4, 0),
     'invalid indirect module export'),
    ('an export name declared twice', lambda mi: mi['IndirectExports'][0].__setitem__(0, mi['LocalExports'][0][0]),
     'module export name declared twice'),
    ('a cell no declaration has', lambda mi: mi.__setitem__('SlotCount', mi['SlotCount'] + 1),
     'module cell count 3, expected 2'),
    ('a negative cell count', lambda mi: mi.__setitem__('SlotCount', -1), 'module cell count'),
    ('top-level await the module\'s function does not have', lambda mi: mi.__setitem__('HasTLA', 1),
     'module function does not match the module\'s top-level await'),
    # the record agrees with itself, so the verifier passes it; the code makes no cell for the export, which linking
    # finds before a namespace or an importer reads it
    ('an import added and the cells moved up', _import_added,
     'the module\'s code makes no cell for its export "own"'),
    ('an export added with a cell of its own', _export_added,
     'the module\'s code makes no cell for its export "zz"'),
]

# phases.js: import defer * as d from dep; import source s from dep: one request, deferred and imported as source
PHASE_CASES = [
    ('a deferred namespace import whose request is in no phase', lambda mi: mi['EvalOrder'].clear(),
     'module request missing from the deferred evaluation order'),
    # the compiler lists the request of every deferred namespace import as deferred; only a string import name that
    # spelled the kind's text made an eager one stand for it, before names were told apart from kinds (#3660)
    ('a deferred namespace import whose request is evaluated eagerly', lambda mi: mi['EvalOrder'][0].__setitem__(1, 1),
     'module request missing from the deferred evaluation order'),
    ('an import name with the escape mark before a text that is no kind',
     lambda mi: mi['Imports'][0].__setitem__(3, '\udc00namespace'), 'module name that is not well-formed UTF-16'),
]


def _refused_edits(tmp, gbc, flags, cases):
    """each edit of gbc's module record in a file of its own, all run at once, so that the cases add little to the
    script's time: None when every edit ends in exit 1 with its refusal"""
    data = open(gbc, 'rb').read()
    head, mi, tail = module_part(data)
    if head + write_module_part(mi) + tail != data:
        return 'the module record did not read back as written (has the layout changed?)'
    stem = os.path.splitext(gbc)[0]

    def refused(k):
        what, edit, refusal = cases[k]
        m = module_part(data)[1]
        edit(m)
        edited = '%s-%d.gbc' % (stem, k)
        open(edited, 'wb').write(head + write_module_part(m) + tail)
        p = subprocess.run([RUNNER, edited, '--allow-read=' + tmp] + flags, capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
        if p.returncode != 1 or 'invalid bytecode' not in out.lower() or refusal not in out:
            return '%s: rc %d, expected the refusal %r, got %r' % (what, p.returncode, refusal, out[-300:])
        return None
    with concurrent.futures.ThreadPoolExecutor(max_workers=len(cases)) as pool:
        for why in pool.map(refused, range(len(cases))):
            if why:
                return why
    return None


def run_entries_case(tmp):
    """a module record whose parts disagree with one another (#3605): each file runs as compiled, and each edit of its
    record that the compiler never writes is refused, by the verifier or, for a cell the code does not make, when
    the module links, never left to crash the linker or a namespace"""
    for name, text in (('entries-dep.js', 'export const v = "dep ran";\n'),
                       ('entries-star.js', 'export const s = "star ran";\n'),
                       ('entries-other.js', 'export const v = "other ran";\n'),
                       ('entries.js', 'import { v } from "./entries-dep.js";\n'
                                      'export { v as w } from "./entries-dep.js";\n'
                                      'export * from "./entries-star.js";\n'
                                      'export const own = 1;\n'
                                      'console.log(v);\n'),
                       ('phases.js', 'import defer * as d from "./entries-dep.js";\n'
                                     'import source s from "./entries-dep.js";\n'
                                     'console.log(d.v, typeof s);\n')):
        open(os.path.join(tmp, name), 'w').write(text)
    source_flag = ['--experimental-js-module-source']
    for name, flags, cases, ran in (('entries', [], ENTRY_CASES, 'dep ran'),
                                    ('phases', source_flag, PHASE_CASES, 'dep ran object')):
        js = os.path.join(tmp, name + '.js')
        gbc = os.path.join(tmp, name + '.gbc')
        p = subprocess.run([BUNDLER, js, '--output=' + gbc] + flags, capture_output=True, timeout=120)
        if p.returncode != 0:
            return '%s: compile failed: %s' % (name, p.stdout.decode('utf-8', 'replace')[-200:])
        p = subprocess.run([RUNNER, gbc, '--allow-read=' + tmp] + flags, capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
        if p.returncode != 0 or ran not in out:
            return '%s: rc %d, expected the file to run as compiled, got %r' % (name, p.returncode, out[-300:])
        why = _refused_edits(tmp, gbc, flags, cases)
        if why:
            return '%s: %s' % (name, why)
    return None


KIND_TEXTS = ('*namespace*', '*defernamespace*', '*source*')


def run_kind_names_case(tmp):
    """an import or re-export of a string name that spells the text a bytecode file holds for a kind of import
    (namespace, deferred namespace, source phase) is of that name, from a .gbc file as from source; the file holds
    such a name with a lone surrogate before it, which no name has, and the kinds as their texts, as a file written
    before names were told apart from kinds holds them (#3660)"""
    for name, text in (('kinds-dep.js', 'const x = 41;\n'
                                        'export { x as "*namespace*", x as "*defernamespace*", x as "*source*" };\n'),
                       ('kinds.js', 'import { "*namespace*" as a, "*defernamespace*" as b, "*source*" as c }'
                                    ' from "./kinds-dep.js";\n'
                                    'import * as ns from "./kinds-dep.js";\n'
                                    'import defer * as dns from "./kinds-dep.js";\n'
                                    'import source src from "./kinds-dep.js";\n'
                                    'export { "*namespace*" as n, "*source*" } from "./kinds-dep.js";\n'
                                    'console.log(typeof a, a === 41, b, c, typeof ns, ns === dns, typeof src);\n')):
        open(os.path.join(tmp, name), 'w').write(text)
    flags = ['--experimental-js-module-source']
    js = os.path.join(tmp, 'kinds.js')
    gbc = os.path.join(tmp, 'kinds.gbc')
    p = subprocess.run([BUNDLER, js, '--output=' + gbc] + flags, capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: %s' % p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    head, mi, tail = module_part(data)
    names = sorted(e[3] for e in mi['Imports'] + mi['IndirectExports'])
    want = sorted(['\udc00' + t for t in KIND_TEXTS] + ['\udc00*namespace*', '\udc00*source*'] + list(KIND_TEXTS))
    if names != want:
        return 'the file holds the import names %r, expected %r' % (names, want)

    def run(path, ran):
        p = subprocess.run([RUNNER, path, '--allow-read=' + tmp] + flags, capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
        if p.returncode != 0 or ran not in out:
            return '%s: rc %d, expected %r, got %r' % (os.path.basename(path), p.returncode, ran, out[-300:])
        return None
    why = run(gbc, 'number true 41 41 object false object')
    if why:
        return why
    # the import of "*namespace*" as a held as a kind: a namespace import, as such a file reads
    for e in mi['Imports']:
        if e[1] == 'a':
            e[3] = '*namespace*'
    edited = os.path.join(tmp, 'kinds-kind.gbc')
    open(edited, 'wb').write(head + write_module_part(mi) + tail)
    why = run(edited, 'object false 41 41 object false object')
    if why:
        return why
    # a kind in the form a module record holds it in memory, a lone U+D800 and its name, is no text a file holds
    for e in mi['Imports']:
        if e[1] == 'a':
            e[3] = '\ud800namespace'
    raw = os.path.join(tmp, 'kinds-raw.gbc')
    open(raw, 'wb').write(head + write_module_part(mi) + tail)
    p = subprocess.run([RUNNER, raw, '--allow-read=' + tmp] + flags, capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
    if p.returncode != 1 or 'module name that is not well-formed UTF-16 in bytecode file' not in out:
        return 'a kind in its in-memory form: rc %d, got %r' % (p.returncode, out[-300:])
    return None


def run_flag_bits_case(tmp):
    """invalid flag bits on opRegExp (out of 0..255 or both u and v), opDefGetterC and opAddPriv must be refused
    by the bytecode verifier"""
    js = os.path.join(tmp, 'flags.js')
    gbc = os.path.join(tmp, 'flags.gbc')
    open(js, 'w').write(
        'const k = "x";\n'
        'const o = { get [k]() { return 1; } };\n'
        'class C { static #m() { return 2; } static run() { return C.#m(); } }\n'
        'const r = /needle/g;\n'
        'const p = { get y() { return 3; } };\n'
        'class D { static get #a() { return 4; } static set #a(v) {} static run() { return D.#a; } }\n'
        'const rx = () => { const half = 1.5; return [half, /second/y]; };\n'
        'console.log(o.x, C.run(), r.source, p.y, D.run(), rx()[1].source);\n'
    )
    p = subprocess.run([BUNDLER, js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()

    def find_single(op, pred):
        hits = []
        for off in range(len(data) - 7):
            if data[off] != op:
                continue
            (ins,) = struct.unpack_from('<Q', data, off)
            a, b, c = (ins >> 8) & 0xFFFF, (ins >> 24) & 0xFFFF, ins >> 40
            if pred(a, b, c):
                hits.append((off, a, b, c))
        return hits

    re_hits = find_single(OP_REGEXP, lambda a, b, c: a < 32 and b == 2 and c < 16)
    if len(re_hits) != 1:
        return 'found %d opRegExp instructions, expected 1' % len(re_hits)
    # rx's literal (flag y, bit 128) follows the number 1.5 in rx's constants: its pattern is constant 1, 1.5 is 0
    sticky_hits = find_single(OP_REGEXP, lambda a, b, c: a < 32 and b == 128 and c == 1)
    if len(sticky_hits) != 1:
        return 'found %d sticky opRegExp instructions with pattern constant 1, expected 1' % len(sticky_hits)
    get_hits = find_single(OP_DEFGETTERC, lambda a, b, c: a < 32 and b < 32 and (c & 0x10000) != 0 and (c & 0xFFFF) < 32)
    if len(get_hits) != 1:
        return 'found %d opDefGetterC instructions, expected 1' % len(get_hits)
    priv_hits = find_single(OP_ADDPRIV, lambda a, b, c: a < 32 and b < 32 and c < 32)
    if len(priv_hits) != 1:
        return 'found %d opAddPriv instructions, expected 1' % len(priv_hits)
    getter_hits = find_single(OP_DEFGETTER, lambda a, b, c: a < 32 and b < 32 and (c & 0x800000) != 0 and (c & 0x7FFFFF) < 64)
    if len(getter_hits) != 1:
        return 'found %d enumerable opDefGetter instructions, expected 1' % len(getter_hits)
    pair_hits = find_single(OP_ADDPRIV, lambda a, b, c: a < 32 and b < 32 and (c & ~0x1FFFF) == 0 and (c & 0x10000) != 0)
    if len(pair_hits) != 1:
        return 'found %d opAddPriv accessor pairs, expected 1' % len(pair_hits)

    re_off, re_a, _, re_c = re_hits[0]
    get_off, get_a, get_b, get_c = get_hits[0]
    priv_off, priv_a, priv_b, priv_c = priv_hits[0]
    getter_off, getter_a, getter_b, _ = getter_hits[0]
    pair_off, pair_a, _, pair_c = pair_hits[0]
    sticky_off, sticky_a, sticky_b, _ = sticky_hits[0]

    def refusal(off, ins):
        tampered = bytearray(data)
        struct.pack_into('<Q', tampered, off, ins)
        open(gbc, 'wb').write(tampered)
        p = subprocess.run([RUNNER, gbc], capture_output=True, timeout=120)
        return p.returncode, p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')

    # the accessor pair's last register: the verifier names the function's register range when B is past it
    rc, out = refusal(pair_off, OP_ADDPRIV | (pair_a << 8) | (0xFFFE << 24) | (pair_c << 40))
    m = re.search(r'registers 65534\.\.65535 outside 0\.\.(\d+)', out)
    if rc == 0 or not m:
        return 'opAddPriv pair past the registers: rc %d, expected the verifier to refuse it, got %r' % (rc, out[-300:])
    last = int(m.group(1))
    tampers = [
        ('opRegExp out-of-range flags', re_off, OP_REGEXP | (re_a << 8) | (0x100 << 24) | (re_c << 40),
         'RegExp flags 256 outside 0..255'),
        ('opRegExp both u and v', re_off, OP_REGEXP | (re_a << 8) | (0x60 << 24) | (re_c << 40),
         'RegExp flags cannot have both u and v'),
        ('opDefGetterC unknown flag', get_off, OP_DEFGETTERC | (get_a << 8) | (get_b << 24) | ((get_c | 0x20000) << 40),
         'unknown accessor flag'),
        ('opAddPriv unknown flag', priv_off, OP_ADDPRIV | (priv_a << 8) | (priv_b << 24) | ((priv_c | 0x20000) << 40),
         'unknown private element flag'),
        ('opDefGetter name past the constants', getter_off,
         OP_DEFGETTER | (getter_a << 8) | (getter_b << 24) | ((0x800000 | 0x7FFFF0) << 40),
         'constant %d outside' % 0x7FFFF0),
        ('opAddPriv pair at the last register', pair_off, OP_ADDPRIV | (pair_a << 8) | (last << 24) | (pair_c << 40),
         'registers %d..%d outside 0..%d' % (last, last + 1, last)),
        ('opRegExp pattern past the constants', re_off, OP_REGEXP | (re_a << 8) | (2 << 24) | (0xFFFFF0 << 40),
         'constant %d outside' % 0xFFFFF0),
        ('opRegExp pattern on a number', sticky_off, OP_REGEXP | (sticky_a << 8) | (sticky_b << 24) | (0 << 40),
         'constant 0 is not a string'),
        ('opDefGetterC key past the registers', get_off,
         OP_DEFGETTERC | (get_a << 8) | (get_b << 24) | ((0x10000 | 0xFFFF) << 40), 'register 65535 outside'),
        ('opAddPriv name past the registers', priv_off, OP_ADDPRIV | (priv_a << 8) | (priv_b << 24) | (0xFFFF << 40),
         'register 65535 outside'),
    ]
    for what, off, ins, want in tampers:
        rc, out = refusal(off, ins)
        if rc == 0 or want not in out:
            return '%s: rc %d, expected the verifier to refuse it (%r), got %r' % (what, rc, want, out[-300:])
    return None


def run_upval_index_case(tmp):
    """a closure given 66,001 upvalue descriptors, each for the binding it captures: opGetUpv's index, B and C read as
    one operand, may name any of them and reads that binding, interpreted and compiled; an index past them, by one, in the bits
    above B alone or in the operand's highest ones, is refused"""
    js = os.path.join(tmp, 'upvals.js')
    gbc = os.path.join(tmp, 'upvals.gbc')
    open(js, 'w').write('const cap = (zqupv) => () => zqupv;\nconst read = cap(5);\nlet sum = 0; let n = 0;\n'
                        'while (n < 3000) { sum += read(); n++; }\nconsole.log(sum);\n')
    p = subprocess.run([BUNDLER, '--compat-while-loops', js, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    # the inner closure's upvalues: the count, then each one's kind (1: a register of its parent), index and name
    name = struct.pack('<I', len('zqupv')) + 'zqupv'.encode('utf-16-le')
    found = [(idx, struct.pack('<IB', 1, 1) + struct.pack('<i', idx) + name) for idx in range(64)]
    found = [(idx, entry) for idx, entry in found if data.count(entry) == 1]
    if len(found) != 1:
        return 'found the closure\'s upvalue table %d times, expected once (has the encoding changed?)' % len(found)
    idx, entry = found[0]
    descriptor = struct.pack('<B', 1) + struct.pack('<i', idx) + name
    # after the table: the source range (its kind, 1, and three numbers), the field initializer's index and the
    # length of the body, which ends the closure. The two functions around it have it as their last child, so
    # their bodies end there too, and the lengths written before those have to grow with the table
    at = data.index(entry)
    after = at + len(entry) + 1 + 3 * 4 + 4
    end = after + 4 + struct.unpack_from('<i', data, after)[0]
    lengths = body_lengths(data, at, end)
    if data[at + len(entry)] != 1 or len(lengths) != 2:
        return 'found the lengths of %d bodies around the closure, expected 2 (has the encoding changed?)' % len(lengths)
    # the closure's read of its only upvalue: R[A], index 0
    reads = [off for off in range(after, end - 8) if data[off] == OP_GETUPV
             and struct.unpack_from('<Q', data, off)[0] >> 24 == 0 and struct.unpack_from('<H', data, off + 1)[0] < 32]
    if len(reads) != 1:
        return 'found %d opGetUpv instructions, expected the read of zqupv (has the encoding changed?)' % len(reads)
    count = 66001
    table = struct.pack('<I', count) + descriptor * count
    grown = with_part(data, at, entry, table, lengths)
    read = reads[0] + len(table) - len(entry)
    # (the optimizing tier takes no function of a file)
    tiers = [{'GOCCIA_JIT': '0'}, {'GOCCIA_JIT_HOT': '1'}]
    for index, want_ok in ((0, True), (65535, True), (65536, True), (66000, True), (66001, False), (65536 * 2, False),
                           (1 << 23, False), (1 << 31, False), (1 << 32, False), ((1 << 40) - 1, False)):
        tampered = bytearray(grown)
        (ins,) = struct.unpack_from('<Q', tampered, read)
        struct.pack_into('<Q', tampered, read, ins | (index << 24))
        open(gbc, 'wb').write(tampered)
        for env in tiers if want_ok else tiers[:1]:
            p = subprocess.run([RUNNER, '--compat-while-loops', gbc], capture_output=True, timeout=120,
                               env={**os.environ, **env})
            out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
            if want_ok and (p.returncode != 0 or '15000' not in out.split()):
                return 'upvalue %d (%r): rc %d, expected the file to run and print 15000, got %r' % (
                    index, env, p.returncode, out[-300:])
            if not want_ok and (p.returncode == 0 or 'upvalue %d outside 0..66000' % index not in out):
                return 'upvalue %d: rc %d, expected the verifier to refuse it, got %r' % (index, p.returncode, out[-300:])
    return None


bad = 0
with tempfile.TemporaryDirectory() as tmp:
    for name, n, program in CASES:
        why = run_case(tmp, name, n, program)
        if why:
            bad += 1
            print('BAD %s: %s' % (name, why))
        else:
            print('OK %s' % name)
    for name, n, program in ENUM_CASES:
        why = run_case(tmp, name, n, program, OP_DEFENUMMEMBER,
                       'DefEnumMember instructions, expected the two members x and y')
        if why:
            bad += 1
            print('BAD %s: %s' % (name, why))
        else:
            print('OK %s' % name)
    for name, n, program in ENUM_FUNCTION_CASES:
        why = run_case(tmp, name, n, program, OP_DEFENUMMEMBER,
                       'DefEnumMember instructions, expected the two members prototype and y',
                       ENUM_FUNCTION_FLAGS, 'TypeError: Cannot redefine property: prototype at %d' % n)
        if why:
            bad += 1
            print('BAD %s: %s' % (name, why))
        else:
            print('OK %s' % name)
    for field_first, order in ((True, 'a class field then an enum member'),
                               (False, 'an enum member then a class field')):
        name = '%s sharing a cache' % order
        why = run_shared_cache_case(tmp, SHARED_CACHE_RUNS, field_first)
        if why:
            bad += 1
            print('BAD %s: %s' % (name, why))
        else:
            print('OK %s' % name)
    for tier, n in SHARED_IC_TIERS:
        for case, program, tamper, partner, want, patch, third in SHARED_IC_CASES:
            name = '%s, %s' % (case, tier)
            why = run_shared_ic_case(tmp, n, program, tamper, partner, want, patch, third)
            if why:
                bad += 1
                print('BAD %s: %s' % (name, why))
            else:
                print('OK %s' % name)
        name = 'the compiler\'s own pairs of instructions sharing a cache, %s' % tier
        why = run_compiler_pairs_case(tmp, n)
        if why:
            bad += 1
            print('BAD %s: %s' % (name, why))
        else:
            print('OK %s' % name)
    why = run_modget_case(tmp)
    if why:
        bad += 1
        print('BAD import read from an array that is no cell table: %s' % why)
    else:
        print('OK import read from an array that is no cell table')
    why = run_leak_case(tmp)
    if why:
        bad += 1
        print('BAD a cell table copied into JavaScript: %s' % why)
    else:
        print('OK a cell table copied into JavaScript')
    why = run_cache_operand_case(tmp)
    if why:
        bad += 1
        print('BAD an import read whose cache is outside its function: %s' % why)
    else:
        print('OK an import read whose cache is outside its function')
    why = run_typed_global_case(tmp)
    if why:
        bad += 1
        print('BAD typed global without a name: %s' % why)
    else:
        print('OK typed global without a name')
    why = run_flag_bits_case(tmp)
    if why:
        bad += 1
        print('BAD invalid flag bits and operands on opRegExp, opDefGetter, opDefGetterC and opAddPriv: %s' % why)
    else:
        print('OK invalid flag bits and operands on opRegExp, opDefGetter, opDefGetterC and opAddPriv')
    why = run_request_key_case(tmp)
    if why:
        bad += 1
        print('BAD a module request in no form the compiler writes: %s' % why)
    else:
        print('OK a module request in no form the compiler writes')
    why = run_entries_case(tmp)
    if why:
        bad += 1
        print('BAD a module record whose parts disagree: %s' % why)
    else:
        print('OK a module record whose parts disagree')
    why = run_kind_names_case(tmp)
    if why:
        bad += 1
        print('BAD import names that spell a kind of import: %s' % why)
    else:
        print('OK import names that spell a kind of import')
    why = run_throw_kind_case(tmp)
    if why:
        bad += 1
        print('BAD a throw of an unknown kind: %s' % why)
    else:
        print('OK a throw of an unknown kind')
    why = run_upval_index_case(tmp)
    if why:
        bad += 1
        print('BAD an upvalue index wider than 16 bits: %s' % why)
    else:
        print('OK an upvalue index wider than 16 bits')
sys.exit(1 if bad else 0)
