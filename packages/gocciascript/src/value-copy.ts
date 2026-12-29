/**
 * Copies of values as text, between a script and the program that runs it. The
 * engine's side, `source/engine/Goccia.ValueCopy.pas`, lists the forms.
 */

/** Deeper than this, a value is refused, as the engine does. */
const MAX_DEPTH = 1000;
const CHUNK = 8192;
/** What a value costs its reader beside its characters, as the engine counts
 *  it: 1,000,000 empty arrays are few characters and much memory. */
const COST = { value: 8, object: 64, large: 256 };

const float = new Float64Array(1);
const halves = new Uint32Array(float.buffer);
const hex = (half: number) => half.toString(16).padStart(8, "0");

/** A number's bits, one form for every NaN: the engine's values have a use of
 *  their own for the others. */
function toBits(value: number): string {
  if (Number.isNaN(value)) return "7FF8000000000000";
  float[0] = value;
  return hex(halves[1]) + hex(halves[0]);
}

function toText(units: Uint16Array): string {
  let text = "";
  for (let at = 0; at < units.length; at += CHUNK)
    text += String.fromCharCode(...units.subarray(at, at + CHUNK));
  return text;
}

/** The bytes of `text` in UTF-16, low byte first. */
export function toBytes(text: string): Uint8Array {
  const units = new Uint16Array(text.length);
  for (let at = 0; at < text.length; at++) units[at] = text.charCodeAt(at);
  return new Uint8Array(units.buffer);
}

/** The text of such bytes. */
export function fromBytes(bytes: Uint8Array): string {
  return toText(new Uint16Array(bytes.slice().buffer));
}

export const stringForm = (text: string) => `s${text.length}:${text}`;

const tagOf = (value: object) =>
  Object.prototype.toString.call(value).slice("[object ".length, -1);

const isError = (value: unknown, tag: string): value is Error =>
  value instanceof Error || tag === "Error";

/** The form of `value`, whose size is at most `most`: its characters and what
 *  its values cost. Throws a `TypeError` for what a script cannot get. */
export function encodeValue(value: unknown, most: number): string {
  const parts: string[] = [];
  let size = 0;
  const spend = (cost: number) => {
    size += cost;
    if (size > most)
      throw new RangeError(
        `the value is larger than ${most} characters, which maxMemory sets`,
      );
  };
  const put = (part: string) => {
    spend(part.length);
    parts.push(part);
  };
  const refuse = (what: string): never => {
    throw new TypeError(`${what} cannot be passed to a script`);
  };
  /** The objects around the one that is copied. */
  const around = new Set<object>();

  const putBytes = (bytes: Uint8Array) => {
    put(`b${bytes.length}:`);
    spend(COST.large + Math.ceil(bytes.length / 2));
    const padded = new Uint8Array(bytes.length + (bytes.length % 2));
    padded.set(bytes);
    parts.push(toText(new Uint16Array(padded.buffer)));
  };
  const putObject = (object: object) => {
    const tag = tagOf(object);
    spend(COST.object);
    if (isError(object, tag)) {
      spend(COST.large);
      put(
        `e0:${stringForm(String(object.name))}${stringForm(String(object.message))}`,
      );
    } else if (ArrayBuffer.isView(object)) {
      const { buffer, byteOffset, byteLength } = object;
      putBytes(new Uint8Array(buffer, byteOffset, byteLength));
    } else if (tag === "ArrayBuffer" || tag === "SharedArrayBuffer") {
      putBytes(new Uint8Array(object as ArrayBuffer));
    } else if (tag === "Date") {
      put(`D${toBits(Date.prototype.getTime.call(object))}`);
    } else if (Array.isArray(object)) {
      put(`a${object.length}:`);
      // by index, as `for...of` runs an iterator the array may have replaced
      for (let index = 0; index < object.length; index++) putAny(object[index]);
    } else if (tag === "Object") {
      const keys = Object.keys(object);
      put(`o${keys.length}:`);
      for (const key of keys) {
        spend(COST.value);
        put(stringForm(key));
        putAny((object as Record<string, unknown>)[key]);
      }
    } else {
      refuse(`a ${tag}`);
    }
  };
  const putAny = (any: unknown): void => {
    spend(COST.value);
    if (any === undefined) put("u");
    else if (any === null) put("n");
    else if (any === true) put("t");
    else if (any === false) put("f");
    else if (typeof any === "number") put(`d${toBits(any)}`);
    else if (typeof any === "string") put(stringForm(any));
    else if (typeof any === "bigint") {
      const decimal = any.toString();
      put(`i${decimal.length}:${decimal}`);
    } else if (typeof any !== "object") refuse(`a ${typeof any}`);
    else {
      if (around.has(any)) refuse("a cycle");
      if (around.size > MAX_DEPTH) refuse("a value nested too deeply");
      around.add(any);
      putObject(any);
      around.delete(any);
    }
  };

  putAny(value);
  return parts.join("");
}

const INDEX = /^\d{1,10}$/;
const INDEX_GAP = 16;

const ERRORS: Record<string, ErrorConstructor> = {
  EvalError,
  RangeError,
  ReferenceError,
  SyntaxError,
  TypeError,
  URIError,
};

/** Reads forms from `text`, which a script may have had a hand in. */
export function createValueReader(text: string) {
  let at = 0;
  const malformed = (): never => {
    throw new Error("the engine sent a value that cannot be read");
  };
  const take = (length: number): string => {
    if (length > text.length - at) malformed();
    at += length;
    return text.slice(at - length, at);
  };
  /** The digits up to the next `:`, which goes with them. */
  const count = (): number => {
    const colon = text.indexOf(":", at);
    const digits = text.slice(at, colon);
    if (colon < 0 || !/^\d{1,15}$/.test(digits)) malformed();
    at = colon + 1;
    return Number(digits);
  };
  /** A count of values, each of which has a character at least. */
  const countOfValues = (): number => {
    const values = count();
    return values > text.length - at ? malformed() : values;
  };
  const bits = (): number => {
    const digits = take(16);
    if (!/^[\da-f]{16}$/i.test(digits)) malformed();
    halves[1] = Number.parseInt(digits.slice(0, 8), 16);
    halves[0] = Number.parseInt(digits.slice(8), 16);
    return float[0];
  };
  const string = (): string => {
    if (take(1) !== "s") malformed();
    return take(count());
  };
  const bytes = (): Uint8Array => {
    const length = count();
    return toBytes(take(Math.ceil(length / 2))).slice(0, length);
  };
  const error = (): Error => {
    count();
    const name = string();
    const message = string();
    if (Object.hasOwn(ERRORS, name)) return new ERRORS[name](message);
    const made = new Error(message);
    if (name !== "Error")
      Object.defineProperty(made, "name", {
        value: name,
        writable: true,
        configurable: true,
      });
    return made;
  };
  const object = (): object => {
    const made = {};
    let indexes = 0;
    for (let left = countOfValues(); left > 0; left--) {
      const key = string();
      const property = { value: value(), enumerable: true, configurable: true };
      // The first property after a gap in the indexes: JavaScript engines
      // reserve room for all that are missing, up to 12 KB for { 1023: 1 },
      // unless one of them was read-only.
      if (INDEX.test(key) && Number(key) > indexes++ + INDEX_GAP)
        Object.defineProperty(made, key, property);
      // an own property whatever its name: an assignment to __proto__ is none
      Object.defineProperty(made, key, { ...property, writable: true });
    }
    return made;
  };
  const value = (): unknown => {
    switch (take(1)) {
      case "u":
        return undefined;
      case "n":
        return null;
      case "t":
        return true;
      case "f":
        return false;
      case "d":
        return bits();
      case "i":
        return BigInt(take(count()));
      case "s":
        return take(count());
      case "D":
        return new Date(bits());
      case "b":
        return bytes();
      case "e":
        return error();
      case "a": {
        const items: unknown[] = [];
        for (let left = countOfValues(); left > 0; left--) items.push(value());
        return items;
      }
      case "o":
        return object();
      default:
        return malformed();
    }
  };
  return { take, count, string, value, atEnd: () => at === text.length };
}
