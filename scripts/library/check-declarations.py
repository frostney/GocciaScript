#!/usr/bin/env python3
"""Compares declarations of libgoccia that were written by hand with the header.

Usage: check-declarations.py <goccia.h> <file.rs | file.cs>...
       check-declarations.py --self-test <goccia.h> <file.rs | file.cs>...

Rust and C# believe what a program says about a C function, so a wrong width or a missing parameter compiles, and goes
wrong at run time or not even there. This reads every declaration in such a file and compares it with the one of the
same name in the header: a function's parameters and result, a callback's, a struct's fields and a constant's value. It
fails on a difference and on anything in the file that it cannot read, so nothing is passed over.

--self-test breaks each file in every one of these ways, and fails unless each break is found.
"""

import re
import sys

NUMBERS = {
    "h": {"int32_t": "i32", "uint32_t": "u32", "int64_t": "i64", "uint64_t": "u64", "uint16_t": "u16",
          "uint8_t": "u8", "size_t": "size", "double": "f64", "char": "char", "void": "void"},
    "rs": {"i32": "i32", "u32": "u32", "i64": "i64", "u64": "u64", "u16": "u16", "u8": "u8", "usize": "size",
           "f64": "f64", "c_char": "char", "c_void": "void", "()": "void"},
    "cs": {"int": "i32", "uint": "u32", "long": "i64", "ulong": "u64", "ushort": "u16", "byte": "u8",
           "nuint": "size", "double": "f64", "void": "void"},
}


class Problem(Exception):
    pass


def snake(name):
    """CleanUp is goccia_clean_up in the header, InterfaceVersion is GOCCIA_INTERFACE_VERSION."""
    return re.sub(r"(?<=[a-z0-9])(?=[A-Z])", "_", name).lower()


def split(text):
    """The parts between the commas that are in no bracket."""
    parts, depth, part = [], 0, ""
    for character in text:
        depth += (character in "([<") - (character in ")]>")
        if character == "," and depth == 0:
            parts.append(part.strip())
            part = ""
        else:
            part += character
    return [part for part in parts + [part.strip()] if part]


class Once(dict):
    """C# can declare a function twice, with other parameters, and then uses the one that fits a call."""

    def add(self, name, what):
        if name in self:
            raise Problem(f"{name} is declared twice")
        self[name] = what


class Declarations:
    """What a file declares: name -> what it is, where a type is a tuple of pointers, "const" and a base."""

    def __init__(self):
        self.functions, self.callbacks, self.structs, self.constants, self.names = (Once() for _ in range(5))


def take(text, pattern, found):
    """Hands every match to `found` and leaves the rest of the text."""
    def one(match):
        found(*match.groups())
        return ""
    return re.sub(pattern, one, text, flags=re.S | re.M)


def nothing_left(text, path):
    if text.strip():
        raise Problem(f"{path}: cannot read this: {' '.join(text.split())[:200]}")


def read_header(path):
    declared = Declarations()
    text = re.sub(r"/\*.*?\*/", " ", open(path, encoding="utf-8").read(), flags=re.S).replace("\\\n", " ")
    for name, value in re.findall(r"^#define (GOCCIA_\w+) (\d+)\s*$", text, re.M):
        declared.constants.add(name, int(value))
    text = re.sub(r"^\s*#.*$", "", text, flags=re.M)

    def type_of(words):
        base = "".join(words.replace("*", " ").replace("const", " ").split())
        constant = "const" in words.split()
        kind = NUMBERS["h"].get(base) or declared.names.get(base) or base
        for _ in range(words.count("*")):
            kind = ("*const" if constant else "*mut", kind)
            constant = False
        return kind

    def parameters(words):
        words = " ".join(words.split())
        return [] if words == "void" else [type_of(re.sub(r"\w+$", "", part)) for part in split(words)]

    def struct(body, name):
        fields = []
        for line in filter(None, (part.strip() for part in body.split(";"))):
            kind, _, names = line.partition(" ")
            fields += [NUMBERS["h"][kind]] * len(names.split(","))
        declared.structs.add(name, fields)

    text = take(text, r"typedef struct \w+ \{(.*?)\} (\w+);", struct)
    text = take(text, r"typedef struct (\w+) \w+;", lambda name: declared.structs.add(name, []))
    text = take(text, r"typedef (\w+_t) (\w+);", lambda kind, name: declared.names.add(name, NUMBERS["h"][kind]))
    take(text, r"typedef ([\w \n]+?)\(GOCCIA_CALL \*(\w+)\)\((.*?)\);",
         lambda result, name, given: declared.callbacks.add(name, (type_of(result), parameters(given))))
    take(text, r"GOCCIA_API ([^;]*?)GOCCIA_CALL (\w+)\((.*?)\);",
         lambda result, name, given: declared.functions.add(name, (type_of(result), parameters(given))))
    if min(map(len, (declared.functions, declared.callbacks, declared.structs, declared.constants))) == 0:
        raise Problem(f"{path}: this is not the header of libgoccia")
    return declared


def read_rust(text, path):
    declared = Declarations()
    text = re.sub(r"//.*$", "", text, flags=re.M)

    def type_of(words):
        words = " ".join(words.split())
        for pointer in ("*const ", "*mut "):
            if words.startswith(pointer):
                return (pointer.strip(), type_of(words[len(pointer):]))
        # only a function pointer is NULL as None
        optional = re.fullmatch(r"Option<(\w+)>", words)
        if optional and declared.names.get(optional.group(1)) in declared.callbacks:
            return declared.names[optional.group(1)]
        kind = NUMBERS["rs"].get(words) or declared.names.get(words)
        if kind is None:
            raise Problem(f"{path}: it does not say what `{words}` is")
        return kind

    def parameters(words):
        return [type_of(part.split(":", 1)[1]) for part in split(words)]

    def struct(name, body):
        fields = [part.split(":")[1].strip() for part in split(body)]
        declared.names.add(name, "goccia_" + snake(name))
        declared.structs.add("goccia_" + snake(name),
                             [] if fields == ["[u8; 0]"] else [type_of(field) for field in fields])

    def callback(name, given, result):
        declared.callbacks.add("goccia_" + snake(name), (type_of(result or "()"), parameters(given)))
        declared.names.add(name, "goccia_" + snake(name))

    def functions(body):
        nothing_left(take(body, r"pub fn (\w+)\((.*?)\)(?: -> ([^;]+))?;",
                          lambda name, given, result:
                          declared.functions.add(name, (type_of(result or "()"), parameters(given)))), path)

    text = take(text, r"^#!\[allow\(dead_code\)\]$", lambda: None)
    text = take(text, r"^use [^;]+;", lambda: None)
    text = take(text, r"^#\[derive\([\w, ]+\)\]$", lambda: None)
    text = take(text, r"^pub type (\w+) = (\w+);", lambda name, kind: declared.names.add(name, type_of(kind)))
    text = take(text, r"#\[repr\(C\)\]\s*pub struct (\w+) \{(.*?)\}", struct)
    def constant(name, kind, value):
        if type_of(kind) not in ("i32", "u32"):
            raise Problem(f"{path}: GOCCIA_{name} is no 32-bit number")
        declared.constants.add("GOCCIA_" + name, int(value))

    text = take(text, r"^pub const (\w+): (\w+) = (\d+);", constant)
    text = take(text, r"^pub type (\w+) =\s+extern \"C\" fn\((.*?)\)(?: -> (\w+))?;", callback)
    text = take(text, r"^#\[link\(name = \"goccia\"\)\]\s*unsafe extern \"C\" \{(.*?)^\}", functions)
    nothing_left(text, path)
    return declared


def read_csharp(text, path):
    declared = Declarations()
    text = re.sub(r"//.*$", "", text, flags=re.M)

    def type_of(words):
        for word, pointer in (("out ", "*mut"), ("ref ", "*mut"), ("in ", "*const")):
            if words.startswith(word):
                return (pointer, type_of(words[len(word):]))
        array = re.fullmatch(r"(\w+)\[\]\??", words)
        if array:
            return ("*const", type_of(array.group(1)))
        kind = "pointer" if words == "nint" else NUMBERS["cs"].get(words) or declared.names.get(words)
        if kind is None:
            raise Problem(f"{path}: it does not say what `{words}` is")
        return kind

    def parameters(words):
        return [type_of(re.sub(r"\w+$", "", part).strip()) for part in split(words)]

    def callback_parameters(words):
        """.NET makes an array of one element unless it is told which parameter has the count, the one after it here."""
        parts = split(words)
        for index, part in enumerate(parts):
            told = re.match(r"\[MarshalAs\(UnmanagedType\.LPArray, SizeParamIndex = (\d+)\)\] (?=\w+\[\])", part)
            if bool(told) != ("[] " in part or "[]? " in part) or \
                    told and (int(told.group(1)) != index + 1 or not parts[index + 1:][:1][0].startswith("nuint ")):
                raise Problem(f"{path}: .NET does not learn how long this array is: {part}")
            if told:
                parts[index] = part[told.end():]
        return parameters(", ".join(parts))

    def struct(name, body):
        kind, names = re.fullmatch(r"\s*private (\w+) ([\w, ]+);\s*", body).groups()
        declared.structs.add("goccia_" + snake(name), [type_of(kind)] * len(names.split(",")))
        declared.names.add(name, "goccia_" + snake(name))

    def callback(result, name, given):
        declared.callbacks.add("goccia_" + snake(name), (type_of(result), callback_parameters(given)))
        declared.names.add(name, "goccia_" + snake(name))

    text = take(text, r"^(?:using|namespace) [\w.]+;", lambda: None)
    text = take(text, r"\[StructLayout\(LayoutKind\.Sequential\)\]\s*public struct (\w+)\s*\{(.*?)\}", struct)
    text = take(text, r"public const u?int (\w+) = (\d+);",
                lambda name, value: declared.constants.add("GOCCIA_" + snake(name).upper(), int(value)))
    text = take(text, r"private const string Name = \"goccia\";", lambda: None)
    text = take(text, r"\[UnmanagedFunctionPointer\(CallingConvention\.Cdecl\)\]\s*public delegate (\w+) (\w+)\((.*?)\);",
                callback)
    text = take(text, r"\[DllImport\(Name, CallingConvention = CallingConvention\.Cdecl\)\]\s*"
                r"public static extern (\w+) (\w+)\((.*?)\);",
                lambda result, name, given: declared.functions.add(name, (type_of(result), parameters(given))))
    text = take(text, r"public static class Library\s*\{\s*\}", lambda: None)
    nothing_left(text, path)
    return declared


def same(said, true):
    """C# has nint for any pointer, and byte for char."""
    if said == "pointer":
        return isinstance(true, tuple)
    if isinstance(said, tuple) and isinstance(true, tuple):
        return said[0] == true[0] and (same(said[1], true[1]) or (said[1], true[1]) == ("u8", "char"))
    return said == true


def shown(kind):
    return f"{kind[0]} {shown(kind[1])}" if isinstance(kind, tuple) else kind


def compare(header, path, text):
    declared = (read_rust if path.endswith(".rs") else read_csharp)(text, path)
    problems = []
    for what in ("functions", "callbacks"):
        true = getattr(header, what)
        for name, (result, given) in getattr(declared, what).items():
            if name not in true:
                problems.append(f"{name}: the header has none")
                continue
            true_result, true_given = true[name]
            if len(given) != len(true_given):
                problems.append(f"{name}: {len(given)} parameters, and {len(true_given)} in the header")
            for number, (said, is_) in enumerate(zip([result] + given, [true_result] + true_given)):
                if not same(said, is_):
                    place = f"parameter {number}" if number else "the result"
                    problems.append(f"{name}: {place} is {shown(said)}, and {shown(is_)} in the header")
    for what in ("structs", "constants"):
        for name, said in getattr(declared, what).items():
            is_ = getattr(header, what).get(name)
            if said != is_:
                problems.append(f"{name}: {said}, and {is_} in the header")
    if "GOCCIA_INTERFACE_VERSION" not in declared.constants or not declared.functions:
        problems.append("no interface version or no function was found")
    return declared, [f"{path}: {problem}" for problem in problems]


# a break of each kind: what it is in the file, what it becomes, and the name that the report has to give
BREAKS = {
    "rs": [
        ("a number of another width", "timeout_ms: i64", "timeout_ms: i32", "goccia_run_pending"),
        ("a last parameter left out", "engine: *mut Engine, error: *mut *mut Error", "engine: *mut Engine",
         "goccia_engine_new"),
        ("a pointer to something else", "result: *mut f64", "result: *mut i64", "goccia_to_number"),
        ("a pointer for a value", "fn goccia_unref(value: Value)", "fn goccia_unref(value: *const Value)",
         "goccia_unref"),
        ("a function that is not there", "fn goccia_shutdown", "fn goccia_shut_down", "goccia_shut_down"),
        ("a result of another width", "goccia_interface_version() -> u32", "goccia_interface_version() -> u64",
         "goccia_interface_version"),
        ("another constant", "THROWN: Status = 16", "THROWN: Status = 17", "GOCCIA_THROWN"),
        ("a smaller struct", "private_b: u64", "private_b: u32", "goccia_value"),
        ("a struct without its fields", "private_a: u64,\n    private_b: u64", "_private: [u8; 0]", "goccia_value"),
        ("a callback with less", "    arguments_count: usize,\n    result: *mut Value,\n    error: *mut *mut Error,\n)",
         "    result: *mut Value,\n    error: *mut *mut Error,\n)", "goccia_function"),
        ("a constant of another width", "THROWN: Status = 16", "THROWN: u8 = 16", "GOCCIA_THROWN"),
        ("an option that is no pointer", "goccia_shutdown() -> Status", "goccia_shutdown() -> Option<Status>",
         "Option<Status>"),
        ("a pointer that may be written to", "error: *const Error) -> i32", "error: *mut Error) -> i32",
         "goccia_error_line"),
        ("a line it cannot read", "pub type Engine = u64;", "pub type Engine = u64;\nstatic mut X: u8 = 0;",
         "cannot read this"),
    ],
    "cs": [
        ("a number of another width", "long timeoutMs", "int timeoutMs", "goccia_run_pending"),
        ("a last parameter left out", "out ulong engine, out nint error", "out ulong engine", "goccia_engine_new"),
        ("a pointer to something else", "out double result", "out long result", "goccia_to_number"),
        ("a pointer for a value", "goccia_unref(Value value)", "goccia_unref(in Value value)", "goccia_unref"),
        ("a function that is not there", "int goccia_shutdown", "int goccia_shut_down", "goccia_shut_down"),
        ("a result of another width", "uint goccia_interface_version", "ulong goccia_interface_version",
         "goccia_interface_version"),
        ("another constant", "Thrown = 16", "Thrown = 17", "GOCCIA_THROWN"),
        ("a smaller struct", "private ulong privateA", "private uint privateA", "goccia_value"),
        ("a callback with less", "in Value reason, out nint error", "in Value reason", "goccia_rejection"),
        ("an array whose length .NET does not learn", "[MarshalAs(UnmanagedType.LPArray, SizeParamIndex = 4)] ", "",
         "how long this array is"),
        ("an array with another one's length", "SizeParamIndex = 4", "SizeParamIndex = 0", "how long this array is"),
        ("a number that .NET converts", "nuint sourceLength, int kind",
         "nuint sourceLength, [MarshalAs(UnmanagedType.I1)] int kind", "MarshalAs"),
        ("a result that is only read", "out Value result, out nint error);\n\n    [DllImport(Name, CallingConvention = "
         "CallingConvention.Cdecl)]\n    public static extern int goccia_pending_state", "in Value result, out nint "
         "error);\n\n    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]\n    public static extern int "
         "goccia_pending_state", "goccia_run"),
        ("an argument that is written to", "in Value reason", "out Value reason", "goccia_rejection"),
        ("a function declared twice", "    [DllImport(Name, CallingConvention = CallingConvention.Cdecl)]\n    public "
         "static extern void goccia_free(nint memory);\n", "    [DllImport(Name, CallingConvention = "
         "CallingConvention.Cdecl)]\n    public static extern void goccia_free(int memory);\n    [DllImport(Name, "
         "CallingConvention = CallingConvention.Cdecl)]\n    public static extern void goccia_free(nint memory);\n",
         "goccia_free is declared twice"),
        ("a line it cannot read", "public const int Ok = 0;", "public const int Ok = 0;\npublic static byte x;",
         "cannot read this"),
    ],
}


def self_test(header, path, text):
    missed = []
    for what, right, wrong, name in BREAKS[path.rsplit(".", 1)[1]]:
        if text.count(right) != 1:
            missed.append(f"{path}: the self-test for {what} needs `{right}` once")
            continue
        try:
            problems = compare(header, path, text.replace(right, wrong))[1]
        except Problem as problem:
            problems = [str(problem)]
        if not any(name in problem for problem in problems):
            missed.append(f"{path}: {what} was not found")
    return missed


def main():
    arguments = sys.argv[1:]
    testing = arguments[:1] == ["--self-test"]
    if testing:
        arguments = arguments[1:]
    if len(arguments) < 2:
        sys.exit(__doc__)
    try:
        header = read_header(arguments[0])
        problems = []
        for path in arguments[1:]:
            text = open(path, encoding="utf-8").read()
            if testing:
                problems += self_test(header, path, text)
                continue
            declared, found = compare(header, path, text)
            problems += found
            if not found:
                print(f"{path}: {len(declared.functions)} functions, {len(declared.callbacks)} callbacks, "
                      f"{len(declared.structs)} structs and {len(declared.constants)} constants are the header's")
    except Problem as problem:
        problems = [str(problem)]
    if problems:
        sys.exit("\n".join(problems))
    if testing:
        print("every break was found")


main()
