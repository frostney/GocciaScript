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
const messageCount = bind("getNumDiagnostics", ["pointer"], "u32");
const messageAt = bind("getDiagnostic", ["pointer", "u32"], "pointer");
const messageSeverity = bind("getDiagnosticSeverity", ["pointer"], "u32");
const messageText = bind("formatDiagnostic", ["pointer", "u32"], Text);
const unitCursor = bind("getTranslationUnitCursor", ["pointer"], Cursor);
const visitChildren = bind("visitChildren", [Cursor, VisitCursor, "pointer"], "u32");
const visitFields = bind("Type_visitFields", [Type, VisitField, "pointer"], "u32");
const characters = bind("getCString", [Text], "utf8string");
const cursorName = bind("getCursorSpelling", [Cursor], Text);
const cursorType = bind("getCursorType", [Cursor], Type);
const constantValue = bind("getEnumConstantDeclValue", [Cursor], "i64");
const argumentCount = bind("Cursor_getNumArguments", [Cursor], "i32");
const isVariadic = bind("Cursor_isVariadic", [Cursor], "u32");
const argumentAt = bind("Cursor_getArgument", [Cursor, "u32"], Cursor);
const resultType = bind("getCursorResultType", [Cursor], Type);
const canonicalType = bind("getCanonicalType", [Type], Type);
const typeName = bind("getTypeSpelling", [Type], Text);
const typeSize = bind("Type_getSizeOf", [Type], "i64");
const typeAlignment = bind("Type_getAlignOf", [Type], "i64");
const typeDeclaration = bind("getTypeDeclaration", [Type], Cursor);
const fieldOffset = bind("Cursor_getOffsetOfField", [Cursor], "i64");
const isBitField = bind("Cursor_isBitField", [Cursor], "u32");
const isUnnamed = bind("Cursor_isAnonymousRecordDecl", [Cursor], "u32");
const elementType = bind("getArrayElementType", [Type], Type);
const elementCount = bind("getArraySize", [Type], "i64");

const nameOf = (cursor) => characters(cursorName(cursor));

// The numbers that clang-c/Index.h gives the kinds of cursors and types.
const [STRUCT, UNION, ENUM, CONSTANT, FUNCTION, TYPEDEF] = [2, 3, 5, 7, 8, 20];
const [NEXT, INTO] = [1, 2];
const [RECORD, ENUM_TYPE, ARRAY, OPEN_ARRAY] = [105, 106, 112, 114];
const ERROR = 3;
const SIMPLE = new Map([[2, "void"], [3, "bool"], [21, "f32"], [22, "f64"], [101, "pointer"]]);
const isUnsigned = (kind: number) => kind >= 4 && kind <= 12;
const isSigned = (kind: number) => (kind >= 13 && kind <= 20) || kind === ENUM_TYPE;

/** A function that gives what FFI calls a type of C, with the structures of one library. */
const readTypes = () => {
  const records = new Map();
  const recordOf = (type) => {
    const name = characters(typeName(type)).replace("const ", "");
    if (records.has(name)) return records.get(name);
    const fields = {};
    const isUnion = typeDeclaration(type).kind === UNION;
    let end = 0n;
    visitFields(type, (field) => {
      const [size, alignment] = [typeSize(cursorType(field)), typeAlignment(cursorType(field))];
      const start = isUnion ? 0n : ((end + alignment - 1n) / alignment) * alignment;
      // FFI places fields as C does by default. It has no bit fields, no packed ones and none without a name.
      if (isBitField(field) || isUnnamed(typeDeclaration(cursorType(field))) || fieldOffset(field) !== start * 8n) {
        throw new TypeError(`FFI can't lay out ${name}`);
      }
      end = start + size;
      fields[nameOf(field)] = ffiType(cursorType(field));
      return NEXT;
    }, null);
    const record = isUnion ? FFI.union(fields) : FFI.struct(fields);
    if (BigInt(record.size) !== typeSize(type) || BigInt(record.alignment) !== typeAlignment(type)) {
      throw new TypeError(`FFI can't lay out ${name}`);
    }
    records.set(name, record);
    return record;
  };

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
  return ffiType;
};

const isText = (type) => characters(typeName(canonicalType(type))) === "const char *";

/** What clang reads from a header. It goes on after an error, but then with the wrong types. */
const unitOf = (header: string) => {
  const options = clang.options.map((option) => new TextEncoder().encode(`${option}\0`));
  const list = FFI.array("pointer", options.length).create(options);
  const unit = parse(createIndex(0, 0), header, list, options.length, null, 0, 0);
  if (unit.isNull) throw new Error(`clang can't read ${header}`);
  for (const index of Array(messageCount(unit)).keys()) {
    const message = messageAt(unit, index);
    if (messageSeverity(message) >= ERROR) throw new Error(characters(messageText(message, 1)));
  }
  return unit;
};

/** Opens a library in libraries/, and its header. A function with `...` takes `FFI.varargs` for that. */
export const load = (header: string, library: string) => {
  const prefix = FFI.suffix === ".dll" ? "" : "lib";
  const native = FFI.open(`libraries/${prefix}${library}${FFI.suffix}`);
  const ffiType = readTypes();
  const argumentType = (type) => {
    if (isText(type)) return FFI.nullable("utf8string");
    return [ARRAY, OPEN_ARRAY].includes(canonicalType(type).kind) ? "pointer" : ffiType(type); // C passes an array's address.
  };
  const returnType = (type) => (isText(type) ? "utf8string" : ffiType(type));

  const declarations = new Map();
  visitChildren(unitCursor(unitOf(`libraries/${header}`)), (cursor) => {
    const name = nameOf(cursor);
    if ([FUNCTION, CONSTANT, TYPEDEF].includes(cursor.kind)) declarations.set(name, cursor);
    // C lets something else have the name of a structure as well.
    if ([STRUCT, UNION].includes(cursor.kind) && !declarations.has(name)) declarations.set(name, cursor);
    return cursor.kind === ENUM ? INTO : NEXT;
  }, null);

  const find = (name: string) => {
    const cursor = declarations.get(name);
    if (!cursor) throw new TypeError(`${header} declares no ${name}`);
    if (cursor.kind === CONSTANT) {
      const value = constantValue(cursor);
      return Number.isSafeInteger(Number(value)) ? Number(value) : value;
    }
    if (cursor.kind !== FUNCTION) return ffiType(cursorType(cursor));
    const args = Array.from({ length: argumentCount(cursor) }, (_, i) => argumentType(cursorType(argumentAt(cursor, i))));
    return native.bind(name, { args, variadic: isVariadic(cursor) !== 0, returns: returnType(resultType(cursor)) });
  };
  const found = {};
  return new Proxy(found, { get: (_, name: string) => (found[name] ??= find(name)) });
};
