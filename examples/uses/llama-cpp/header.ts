// Reads a C header and gives a library's functions, structures and constants by
// their C names. Clang's library, libclang, reads the header, and FFI calls that
// one as well.
import clang from "./libraries/clang.json" with { type: "json" };

const Cursor = FFI.struct({ kind: "u32", extra: "i32", data: FFI.array("pointer", 3) });
const Type = FFI.struct({ kind: "u32", data: FFI.array("pointer", 2) });
const Text = FFI.struct({ data: "pointer", flags: "u32" });
const VisitCursor = FFI.callback({ args: [Cursor, Cursor, "pointer"], returns: "u32" });
const VisitField = FFI.callback({ args: [Cursor, "pointer"], returns: "u32" });

const libclang = FFI.open(clang.library);
const bind = (name: string, args: unknown[], returns: unknown) => libclang.bind(`clang_${name}`, { args, returns });

const createIndex = bind("createIndex", ["i32", "i32"], "pointer");
const parse = bind("parseTranslationUnit", ["pointer", "utf8string", "pointer", "i32", "pointer", "u32", "u32"], "pointer");
const unitCursor = bind("getTranslationUnitCursor", ["pointer"], Cursor);
const visitChildren = bind("visitChildren", [Cursor, VisitCursor, "pointer"], "u32");
const visitFields = bind("Type_visitFields", [Type, VisitField, "pointer"], "u32");
const characters = bind("getCString", [Text], "utf8string");
const cursorName = bind("getCursorSpelling", [Cursor], Text);
const cursorType = bind("getCursorType", [Cursor], Type);
const constantValue = bind("getEnumConstantDeclValue", [Cursor], "i64");
const argumentCount = bind("Cursor_getNumArguments", [Cursor], "i32");
const argumentAt = bind("Cursor_getArgument", [Cursor, "u32"], Cursor);
const resultType = bind("getCursorResultType", [Cursor], Type);
const canonicalType = bind("getCanonicalType", [Type], Type);
const typeName = bind("getTypeSpelling", [Type], Text);
const typeSize = bind("Type_getSizeOf", [Type], "i64");
const elementType = bind("getArrayElementType", [Type], Type);
const elementCount = bind("getArraySize", [Type], "i64");

const nameOf = (cursor) => characters(cursorName(cursor));

// The numbers that clang-c/Index.h gives the kinds of cursors and types.
const [ENUM, FUNCTION, CONSTANT, TYPEDEF] = [5, 8, 7, 20];
const [NEXT, INTO] = [1, 2];
const [RECORD, ENUM_TYPE, ARRAY] = [105, 106, 112];
const SIMPLE = new Map([[2, "void"], [3, "bool"], [21, "f32"], [22, "f64"], [101, "pointer"]]);
const isUnsigned = (kind: number) => kind >= 4 && kind <= 12;
const isSigned = (kind: number) => (kind >= 13 && kind <= 20) || kind === ENUM_TYPE;

const records = new Map();
const recordOf = (type) => {
  const name = characters(typeName(type)).replace("const ", "");
  if (!records.has(name)) {
    const fields = {};
    visitFields(type, (field) => {
      fields[nameOf(field)] = ffiType(cursorType(field));
      return NEXT;
    }, null);
    const record = name.startsWith("union ") ? FFI.union(fields) : FFI.struct(fields);
    // Bit fields and packed structures are the ones that FFI has no layout for.
    if (BigInt(record.size) !== typeSize(type)) throw new TypeError(`FFI can't lay out ${name}`);
    records.set(name, record);
  }
  return records.get(name);
};

/** What FFI calls a type of C. */
const ffiType = (declared) => {
  const type = canonicalType(declared);
  const { kind } = type;
  if (SIMPLE.has(kind)) return SIMPLE.get(kind);
  if (isUnsigned(kind)) return `u${typeSize(type) * 8n}`;
  if (isSigned(kind)) return `i${typeSize(type) * 8n}`;
  if (kind === ARRAY) return FFI.array(ffiType(elementType(type)), Number(elementCount(type)));
  if (kind === RECORD) return recordOf(type);
  throw new TypeError(`FFI has no type for ${characters(typeName(type))}`);
};

const isText = (type) => characters(typeName(canonicalType(type))) === "const char *";
const argumentType = (type) => (isText(type) ? FFI.nullable("utf8string") : ffiType(type));
const returnType = (type) => (isText(type) ? "utf8string" : ffiType(type));

/** Opens a library in libraries/, and its header. */
export const load = (header: string, library: string) => {
  const prefix = FFI.suffix === ".dll" ? "" : "lib";
  const native = FFI.open(`libraries/${prefix}${library}${FFI.suffix}`);
  const declarations = new Map();
  const unit = parse(createIndex(0, 0), `libraries/${header}`, null, 0, null, 0, 0);
  if (unit.isNull) throw new Error(`clang can't read ${header}`);
  visitChildren(unitCursor(unit), (cursor) => {
    if ([FUNCTION, CONSTANT, TYPEDEF].includes(cursor.kind)) declarations.set(nameOf(cursor), cursor);
    return cursor.kind === ENUM ? INTO : NEXT;
  }, null);

  const find = (name: string) => {
    const cursor = declarations.get(name);
    if (!cursor) throw new TypeError(`${header} declares no ${name}`);
    if (cursor.kind === CONSTANT) return Number(constantValue(cursor));
    if (cursor.kind === TYPEDEF) return ffiType(cursorType(cursor));
    const args = Array.from({ length: argumentCount(cursor) }, (_, i) => argumentType(cursorType(argumentAt(cursor, i))));
    return native.bind(name, { args, returns: returnType(resultType(cursor)) });
  };
  const found = {};
  return new Proxy(found, { get: (_, name: string) => (found[name] ??= find(name)) });
};
