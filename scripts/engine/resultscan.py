#!/usr/bin/env python3
"""Finds a function result FPC returns from the wrong place after an early exit (frostney/fpc-toolchain#24).

At -O2 and above FPC keeps a function result in a register (REGVAR) and can move it to another register or a stack
slot partway through the function, which its listing records as a second `# Var $result located ...` comment. The
epilogue then returns the result from the new place. An Exit taken before the move jumps to that epilogue with the
result still in the old place, so the function returns whatever the new place held: a callee-saved register's value
from the caller, or a stack slot never written. FPC 3.2.4 and fpc-toolchain's 3.3.1 before 3.3.1+10 both do this for

    Result := MkPtr(A);
    if not Ready then Exit;      { or Exit(MkPtr(A)) }
    PushRoot(Result);            { inline, the result its value parameter }
    for I := 0 to N - 1 do ...;  { any loop after it }

on x86_64-linux and x86_64-darwin; the aarch64 and win64 builds kept the result in one place for it. A single exit
compiles correctly: put the rest under `if Ready then begin ... end`.

This reads assembler listings (fpc -al) and follows each function's control flow with the places its result is in,
taking the place from each `# Var $result located ...` comment and from each instruction that writes the last place
the listing names, the one the epilogue returns (a path that sets the result there, such as `xorb %al,%al`). A write
to an earlier place (an argument register the result was in before it moved) does not count. It reports each copy of
that last place into the return register (rax, x0) that a path reaches with the result in more than one place, and
each return that does when the last place is the return register itself. The copy comes before the epilogue restores
the callee-saved registers, so a restore (pop, a load from the slot the prologue saved to, ldp, a post-indexed ldr)
cannot hide a finding. An indirect jump (a case statement's table) is taken to reach every label of its function. A
path that writes the last place with an unrelated value would hide a finding; FPC's register allocator does not reuse
that place for another value while it considers the result live there.

`./build.pas listingscan` compiles every engine program for the build's target with listings and runs this on them.
It reads x86 (AT&T syntax) and aarch64 listings.

Usage: resultscan.py <listing directory> ...   prints one line per finding and exits 1 when there is one
       resultscan.py --self-test"""
import os, re, sys

FUNCTION = re.compile(r'^(_?[A-Za-z_$@][^\s:]*):$')
LOCAL_LABEL = re.compile(r'^(\.?L[\w$]+):')
LOCATION = re.compile(r'^# Var \$result located (?:in register (\w+)|in stack \[([^\]]+)\]|at ([^,\s]+), size)')
SOURCE_LINE = re.compile(r'^# \[(\d+)\] ')
SOURCE_FILE = re.compile(r'^# \[([^\]]*[A-Za-z][^\]]*)\]$')
X86_FAMILY = {}
for _n in 'abcd':
    for _r in (_n + 'l', _n + 'h', _n + 'x', 'e' + _n + 'x', 'r' + _n + 'x'):
        X86_FAMILY[_r] = 'r' + _n + 'x'
for _n in ('si', 'di', 'bp', 'sp'):
    for _r in (_n + 'l', _n, 'e' + _n, 'r' + _n):
        X86_FAMILY[_r] = 'r' + _n
for _n in range(8, 16):
    for _s in ('b', 'w', 'd', ''):
        X86_FAMILY['r%d%s' % (_n, _s)] = 'r%d' % _n
# x86 instructions that write no register operand, or only restore one
X86_NO_WRITE = re.compile(r'^(cmp|test|push|pop|j|call|ret|nop|bt[^a-z]|ud2|leave|lock|rep|stos|movs[bwlq]?$)')
# aarch64 instructions whose first operand is not written (stores, compares, branches) or that only restore
RETURN_REGISTER = {'x86': 'rax', 'a64': 'x0'}
# the registers an x86 prologue saves and its epilogue restores (rsi and rdi on win64)
X86_CALLEE_SAVED = {'rbx', 'rbp', 'r12', 'r13', 'r14', 'r15', 'rsi', 'rdi'}
A64_NO_WRITE = re.compile(r'^(st|cmp|cmn|tst|b$|b\.|bl|br|blr|cb|tb|ret|ldp|prfm|nop|dmb|dsb|isb|fcmp|ccmp|ccmn)')


def norm(loc):
    """a place as a key: a register by its family (al, eax and rax are one place; w3 and x3 are one), a stack slot by
    its base and offset"""
    loc = loc.strip().lower()
    m = re.match(r'^([a-z]+)\s*([+-])\s*(\d+)$', loc)
    if m:
        off = int(m.group(3)) * (-1 if m.group(2) == '-' else 1)
        return '%s%+d' % ('sp' if m.group(1) in ('rsp', 'esp', 'sp') else m.group(1).lstrip('re'), off)
    m = re.match(r'^[wx](\d+)$', loc)
    if m:
        return 'x' + m.group(1)
    return X86_FAMILY.get(loc, loc)


def x86_slot(operand):
    m = re.match(r'^(-?\d*)\(%(rsp|esp|rbp|ebp)\)$', operand.strip())
    if not m:
        return None
    off = int(m.group(1)) if m.group(1) not in ('', '-') else 0
    return '%s%+d' % ('sp' if m.group(2) in ('rsp', 'esp') else 'bp', off)


def a64_slot(operand):
    m = re.match(r'^\[(sp|x29)(?:,\s*#(-?\d+))?\]$', operand.strip())
    if not m:
        return None
    return '%s%+d' % ('sp' if m.group(1) == 'sp' else 'x29', int(m.group(2) or 0))


def split_operands(text):
    return [p.strip() for p in re.split(r',(?![^(\[]*[)\]])', text) if p.strip()]


def place_of(operand, arch):
    """the register or stack slot an operand names, or None"""
    operand = operand.strip()
    if arch == 'x86':
        return norm(operand[1:]) if re.match(r'^%[a-z0-9]+$', operand) else x86_slot(operand)
    m = re.match(r'^[wx](\d+)$', operand)
    return 'x' + m.group(1) if m else a64_slot(operand)


def effect(op, args, arch):
    """(the place an instruction writes or None, the places a plain copy reads)"""
    ops = split_operands(args)
    if not ops:
        return None, []
    if arch == 'x86':
        if X86_NO_WRITE.match(op):
            return None, []
        dst = ops[-1]
        reads = [place_of(o, arch) for o in ops[:-1]] if op.startswith('mov') else []
        if dst.startswith('%'):
            return norm(dst[1:]), reads
        return (x86_slot(dst) if op.startswith('mov') else None), reads
    if op in ('str', 'stur', 'strb', 'strh', 'sturb', 'sturh') and len(ops) >= 2:
        return a64_slot(ops[1]), []
    if A64_NO_WRITE.match(op):
        return None, []
    # a post-indexed load from the stack pointer (ldr x24,[sp], #16) restores a register the prologue saved
    if op.startswith('ldr') and len(ops) >= 3 and ops[1] == '[sp]':
        return None, []
    m = re.match(r'^([wxsd])(\d+)$', ops[0])
    reads = [place_of(o, 'a64') for o in ops[1:2]] if op in ('mov', 'ldr', 'ldur') else []
    return ('x' + m.group(2) if m and m.group(1) in 'wx' else None), reads


def functions(lines):
    """(name, first line number, body lines) for each function of a listing"""
    name, start, body = None, 0, []
    for no, line in enumerate(lines, 1):
        line = line.rstrip('\n')
        m = FUNCTION.match(line)
        if m and not re.match(r'^_?\.?L', m.group(1)):
            if name:
                yield name, start, body
            name, start, body = m.group(1), no, []
            continue
        if name is not None:
            body.append(line)
    if name:
        yield name, start, body


def instructions(body):
    """the function as (kind, argument, source line) items: label, loc, jmp, jcc, ijmp, ret, and insn with
    (the place it writes, the places it copies from, the architecture); also the labels' indexes"""
    items, labels, arch, src = [], {}, None, None
    saved = {}   # a register, the stack slots a mov stored it to
    for line in body:
        m = SOURCE_LINE.match(line)
        if m:
            src = int(m.group(1))
            continue
        m = LOCAL_LABEL.match(line)
        if m:
            labels[m.group(1)] = len(items)
            items.append(('label', m.group(1), src))
            continue
        m = LOCATION.match(line)
        if m:
            items.append(('loc', norm(m.group(1) or m.group(2) or m.group(3)), src))
            continue
        text = line.strip()
        if not text or text.startswith(('#', '.')) or not line.startswith((' ', '\t')):
            continue
        parts = text.split(None, 1)
        op, args = parts[0].lower(), parts[1] if len(parts) > 1 else ''
        if arch is None:
            arch = 'x86' if '%' in args or op in ('jmp', 'movq', 'movl', 'pushq', 'leaq') else (
                'a64' if re.search(r'\b[wx]\d+\b|\bsp\b', args) else None)
        if op in ('jmp', 'jmpq'):
            items.append(('ijmp' if args.startswith('*') else 'jmp', args.strip(), src))
        elif op.startswith('j'):
            items.append(('jcc', args.strip(), src))
        elif op in ('ret', 'retq', 'retl'):
            items.append(('ret', None, src))
        elif op == 'b':
            items.append(('jmp', args.strip(), src))
        elif op.startswith('b.') or re.match(r'^b(eq|ne|cs|hs|cc|lo|mi|pl|vs|vc|hi|ls|ge|lt|gt|le)$', op):
            items.append(('jcc', args.strip(), src))
        elif op in ('cbz', 'cbnz', 'tbz', 'tbnz'):
            items.append(('jcc', split_operands(args)[-1], src))
        elif op == 'br':
            items.append(('ijmp', None, src))
        else:
            w, reads = effect(op, args, arch or 'x86')
            # a restore from the slot the prologue saved a callee-saved register to (FastLoop's movq -304(%rbp),%rbx)
            if (arch or 'x86') == 'x86' and w in X86_CALLEE_SAVED and reads and reads[0] in saved.get(w, ()):
                w = None
            if (arch or 'x86') == 'x86' and op.startswith('mov'):
                ops = split_operands(args)
                if len(ops) == 2 and re.match(r'^%[a-z0-9]+$', ops[0]):
                    saved.setdefault(norm(ops[0][1:]), set()).add(x86_slot(ops[1]))
            items.append(('insn', (w, [r for r in reads if r], arch or 'x86'), src))
    return items, labels


def scan_function(body):
    """the epilogue's reads of the result reached with it in more than one place: (source line, places)"""
    items, labels = instructions(body)
    places = [a for k, a, _ in items if k == 'loc']
    if len(set(places)) < 2:
        return []
    final = places[-1]
    every_label = list(labels.values())
    state = {}
    work = [(0, frozenset())]
    while work:
        i, st = work.pop()
        if i >= len(items):
            continue
        old = state.get(i)
        new = st if old is None else old | st
        if old is not None and new == old:
            continue
        state[i] = new
        kind, arg, _ = items[i]
        if kind == 'loc':
            work.append((i + 1, frozenset([arg])))
        elif kind == 'insn' and arg[0] == final:
            work.append((i + 1, frozenset([final])))
        elif kind == 'jmp':
            if arg in labels:
                work.append((labels[arg], new))
        elif kind == 'jcc':
            if arg in labels:
                work.append((labels[arg], new))
            work.append((i + 1, new))
        elif kind == 'ijmp':
            work.extend((t, new) for t in every_label)
        elif kind != 'ret':
            work.append((i + 1, new))
    found = []
    for i, (kind, arg, src) in enumerate(items):
        if i not in state or len(state[i]) < 2:
            continue
        if kind == 'insn' and arg[0] == RETURN_REGISTER[arg[2]] and final in arg[1] and final != arg[0]:
            found.append((src, sorted(state[i])))
        elif kind == 'ret' and final in RETURN_REGISTER.values():
            found.append((src, sorted(state[i])))
    return found


def scan(name, lines):
    """the findings in one listing: (listing, source file, function, its line, return's source line, places)"""
    found = []
    source = None
    for line in lines:
        m = SOURCE_FILE.match(line.rstrip('\n'))
        if m:
            source = m.group(1)
            break
    for fn, start, body in functions(lines):
        for src, places in scan_function(body):
            found.append((name, source or '?', fn, start, src, places))
    return found


def scan_directories(dirs):
    found, listings = [], 0
    for d in dirs:
        for top, _, files in os.walk(d):
            for f in sorted(files):
                if f.endswith('.s'):
                    listings += 1
                    with open(os.path.join(top, f), errors='replace') as h:
                        found.extend(scan(f, h.readlines()))
    return found, listings


SELF_TEST = [
    # TakeRejections on x86_64-linux with 3.3.1+9 -O4: the early Exit reaches the epilogue with the result in r12,
    # which then returns r15
    ('linux: exit before the move', True, """GOCCIA.PROMISE_$$_TAKEREJECTIONS$LONGINT$$QWORD:
# [270] begin
\tpushq\t%r15
\tcall\tGOCCIA.CORE_$$_NEWARRAY$LONGINT$LONGINT$$POBJ
# [272] Result := MkPtr(A);
\torq\t%rdx,%rax
# Var $result located in register r12
\tmovq\t%rax,%r12
# [273] if not SameEngine(RejectedRootedGen) or not IsObject(Rejected) then Exit;
\tcall\tGOCCIA.CORE_$$_SAMEENGINE$LONGINT$$BOOLEAN
\ttestb\t%al,%al
\tje\t.Lj164
# [276] PushRoot(Result);
\tmovq\t%r12,%r15
# Var $result located in register r15
\tmovq\t%r12,(%rax,%rdx,8)
.Lj176:
\tcall\tGOCCIA.CORE_$$_ARRAYPUSH$POBJ$QWORD
\tjnle\t.Lj176
.Lj164:
# [281] end;
\tmovq\t%r15,%rax
\tpopq\t%r15
\tret
"""),
    # the same on x86_64-darwin, the new place a stack slot
    ('darwin: exit before a move to the stack', True, """_GOCCIA.PROMISE_$$_TAKEREJECTIONS$LONGINT$$QWORD:
# Var $result located in register r12
\tmovq\t%rax,%r12
\tje\tLj302
# [276] PushRoot(Result);
\tmovq\t%r12,(%rsp)
# Var $result located in stack [rsp+0]
\tmovq\t%r12,(%rax,%rdx,8)
# [279] Result := RootAt(TempTop - 1);
\tmovq\t(%rax,%r12,8),%rax
\tmovq\t%rax,(%rsp)
Lj302:
# [281] end;
\tmovq\t(%rsp),%rax
\tleaq\t16(%rsp),%rsp
\tret
"""),
    # the result moved, but the other path writes the new place before the join (OEmbeddable on x86_64-linux)
    ('the other path writes the new place', False, """GOCCIA.VM_$$_OEMBEDDABLE$LONGINT$$BOOLEAN:
\tsetneb\t%dl
\tjmp\t.Lj12975
.Lj12977:
\txorb\t%dl,%dl
\tjmp\t.Lj12981
.Lj12975:
\ttestb\t%dl,%dl
\tje\t.Lj12981
\tseteb\t%al
# Var $result located in register al
\tjmp\t.Lj12984
.Lj12981:
\txorb\t%al,%al
.Lj12984:
# [404] end;
\tret
""".replace('\tsetneb\t%dl\n', '# Var $result located in register dl\n\tsetneb\t%dl\n', 1)),
    # an argument written to a register the result was in before it moved: not the result (MakeError on Linux)
    ('a write to an earlier place', False, """F:
# Var $result located in register rdi
\tcall\tG
\tmovq\t(%rdx,%rax,8),%r12
# Var $result located in register r12
\tjnl\t.Lj2503
\tmovl\t$204,%edi
\tcall\tH
.Lj2503:
\tmovq\t%r12,%rax
\tret
"""),
    # one place throughout: nothing to check
    ('one place', False, """F:
# Var $result located in register rbx
\tmovq\t%rax,%rbx
\tje\t.Lj2
\tmovq\t%rbx,%rdi
.Lj2:
\tmovq\t%rbx,%rax
\tret
"""),
    # a structured exit: every path through the move
    ('single exit', False, """F:
# Var $result located in register r12
\tmovq\t%rax,%r12
\tje\t.Lj3
\tmovq\t%r12,%r15
# Var $result located in register r15
\tcall\tG
\tmovq\t%r15,%r12
# Var $result located in register r12
.Lj3:
\tmovq\t%r12,%rax
\tpopq\t%r12
\tret
"""),
    # aarch64: the early exit with the result in x23, the epilogue reading x24
    ('aarch64: exit before the move', True, """_F:
# Var $result located in register x23
\torr\tx23,x22,x0
\tcbz\tw0,Lj91
\tmov\tx24,x23
# Var $result located in register x24
\tbl\t_G
Lj91:
# [62] end;
\tmov\tx0,x24
\tldp\tx23,x24,[sp], #16
\tret
"""),
    # the same with the register restored by a post-indexed ldr (GrowValueCap's epilogue form), not ldp: the restore
    # comes after the copy into x0 and does not hide it
    ('aarch64: a post-indexed ldr restore', True, """_F:
# Var $result located in register x23
\torr\tx23,x22,x0
\tcbz\tw0,Lj91
\tmov\tx24,x23
# Var $result located in register x24
\tbl\t_G
Lj91:
# [62] end;
\tmov\tx0,x24
\tldr\tx24,[sp], #16
\tret
"""),
    # x86 restoring a callee-saved register with a mov from the slot the prologue saved it to (FastLoop's epilogue)
    ('x86: a mov restore', True, """F:
\tmovq\t%r15,-8(%rbp)
# Var $result located in register r12
\tmovq\t%rax,%r12
\tje\t.Lj5
\tmovq\t%r12,%r15
# Var $result located in register r15
\tcall\tG
.Lj5:
\tmovq\t%r15,%rax
\tmovq\t-8(%rbp),%r15
\tret
"""),
    # the result spilled and reloaded on one path: the reload from its own slot is not a new value
    ('a spill and reload', False, """F:
# Var $result located in register r12
\tmovq\t%rax,%r12
\tje\t.Lj6
\tmovq\t%r12,%r15
# Var $result located in register r15
\tmovq\t%r15,8(%rsp)
\tcall\tG
\tmovq\t8(%rsp),%r15
\tjmp\t.Lj7
.Lj6:
\tmovq\t%r12,%r15
.Lj7:
\tmovq\t%r15,%rax
\tret
"""),
    # a case statement's table: the indirect jump reaches every label, here one the result reaches in the new place
    ('an indirect jump', False, """F:
# Var $result located in register r12
\tmovq\t%rax,%r12
\tmovq\t%r12,%r13
# Var $result located in register r13
\tjmp\t*%rdx
.Lj7:
\tmovq\t%r13,%rax
\tret
"""),
]


def self_test():
    failures = 0
    for label, expected, text in SELF_TEST:
        got = bool(scan(label, text.splitlines(True)))
        if got != expected:
            failures += 1
            print('self-test: %s: %s' % (label, 'not reported' if expected else 'reported'))
    if not failures:
        print('resultscan: self-test passed')
    return 1 if failures else 0


def main(argv):
    if argv == ['--self-test']:
        return self_test()
    if not argv:
        print(__doc__.rsplit('Usage: ', 1)[1], file=sys.stderr)
        return 2
    found, listings = scan_directories(argv)
    if listings == 0:
        print('resultscan: no listings (*.s) in %s' % ', '.join(argv), file=sys.stderr)
        return 2
    for name, source, fn, start, src, places in found:
        print('%s (%s, %s): a return at line %s reached with the result in %s' %
              (source, name, fn, src if src is not None else '?', ' or '.join(places)))
    print('resultscan: %d listings, %d return(s) reached with the result in more than one place '
          '(frostney/fpc-toolchain#24)' %
          (listings, len(found)))
    return 1 if found else 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
