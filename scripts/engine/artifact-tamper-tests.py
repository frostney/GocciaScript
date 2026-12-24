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
only for the compiler's code. Two kinds of case hold that, in each tier. In one the member is named prototype and
its receiver is pointed at its value: ordinary objects with a function's shape for a while, which would fill the
cache, and then a function, whose own prototype property must refuse the member with a TypeError. In the other
two enums are declared in one function, one's first member definition is turned into a class field's (opDefField)
and both are pointed at one cache: the member must still be read-only and the field writable, whichever runs first.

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

Another case gives a closure 65,536 and then 65,537 upvalue descriptors: the verifier must accept the first, which
a compiled function can have, and refuse the second (#3000).

One more turns the kind of a throw (opThrowConst's B) into 2, which no compiler writes since bytecode version 210:
the verifier must refuse it.

Prints "OK <case>" or "BAD <case>: <what>" per case and exits 1 when one is BAD.

Usage: artifact-tamper-tests.py <GocciaBundler> <GocciaRunner>   (run from the repository root)"""
import os, re, struct, subprocess, sys, tempfile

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

# (tier, runs): two enums in one function; d is the descriptor of F's member a while F is being declared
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
SHARED_CACHE_TIERS = (('interpreter', 50), ('baseline JIT', 3000), ('hot loop', 60000))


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
    define (opDefField): E's when field_first, so the field's define runs before F's member, else F's, so E's
    member runs before the field. F's a must be the member (read-only) in the first case and the field (writable
    and configurable) in the second, on every run: neither define may take the transition the other would cache."""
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
    out = p.stdout.decode('utf-8', 'replace').splitlines()
    lines = [l for l in out if not l.startswith('Running ') and 'Lex:' not in l]
    want = 'read-only %d writable 0' % n if field_first else 'read-only 0 writable %d' % n
    if p.returncode != 0 or lines != [want]:
        return 'rc %d, got %r, expected %r' % (p.returncode, (lines + [p.stderr.decode('utf-8', 'replace')])[:3], want)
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
    data = data.replace(entry, struct.pack('<I', 1) + name + struct.pack('<Ii', 1, -1) + bytes([1]))
    open(gbc, 'wb').write(data)
    p = subprocess.run([RUNNER] + TYPED_FLAGS + [gbc], capture_output=True, timeout=120)
    out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
    if p.returncode == 0 or 'typed global var without a name' not in out:
        return 'rc %d, expected the verifier to refuse the file, got %r' % (p.returncode, out[-300:])
    return None


def run_throw_kind_case(tmp):
    """opThrowConst's kind 4 (an enum member with nothing to count from) made 2, an unknown one"""
    ts = os.path.join(tmp, 'throw.ts')
    gbc = os.path.join(tmp, 'throw.gbc')
    open(ts, 'w').write('const one = (): number => 1;\nenum E { a = one(), b }\nconsole.log(E.b);\n')
    p = subprocess.run([BUNDLER, ts, '--output=' + gbc], capture_output=True, timeout=120)
    if p.returncode != 0:
        return 'compile failed: ' + p.stdout.decode('utf-8', 'replace')[-200:]
    data = open(gbc, 'rb').read()
    kind4 = struct.pack('<I', OP_THROWCONST | (4 << 24))
    hits = [m.start() for m in re.finditer(re.escape(kind4), data)]
    if len(hits) != 1:
        return 'found opThrowConst of kind 4 %d times, expected once' % len(hits)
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


def run_upval_count_case(tmp):
    """a closure with 65,536 upvalue descriptors loads and runs; with 65,537 the verifier refuses the file"""
    js = os.path.join(tmp, 'upvals.js')
    gbc = os.path.join(tmp, 'upvals.gbc')
    open(js, 'w').write('const cap = (zqupv) => () => zqupv;\nconsole.log(cap(5)());\n')
    p = subprocess.run([BUNDLER, js, '--output=' + gbc], capture_output=True, timeout=120)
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
    for count, want_ok in ((65536, True), (65537, False)):
        open(gbc, 'wb').write(data.replace(entry, struct.pack('<I', count) + descriptor * count))
        p = subprocess.run([RUNNER, gbc], capture_output=True, timeout=120)
        out = p.stdout.decode('utf-8', 'replace') + p.stderr.decode('utf-8', 'replace')
        if want_ok and (p.returncode != 0 or '5' not in out.split()):
            return '%d upvalues: rc %d, expected the file to run and print 5, got %r' % (count, p.returncode, out[-300:])
        if not want_ok and (p.returncode == 0 or 'upvalue count 65537' not in out):
            return '%d upvalues: rc %d, expected the verifier to refuse it, got %r' % (count, p.returncode, out[-300:])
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
    for tier, n in SHARED_CACHE_TIERS:
        for field_first, order in ((True, 'a class field then an enum member'),
                                   (False, 'an enum member then a class field')):
            name = '%s sharing a cache, %s' % (order, tier)
            why = run_shared_cache_case(tmp, n, field_first)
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
    why = run_throw_kind_case(tmp)
    if why:
        bad += 1
        print('BAD a throw of an unknown kind: %s' % why)
    else:
        print('OK a throw of an unknown kind')
    why = run_upval_count_case(tmp)
    if why:
        bad += 1
        print('BAD a closure with more upvalues than a compiled one can have: %s' % why)
    else:
        print('OK a closure with more upvalues than a compiled one can have')
sys.exit(1 if bad else 0)
