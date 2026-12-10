// Web platform globals for the CLI host: DOMException (Web IDL), atob and btoa (HTML forgiving-base64),
// structuredClone (HTML StructuredSerialize / StructuredDeserialize within one realm), and TextEncoder and TextDecoder
// (WHATWG Encoding). Called once per realm with the global object, the host's natives (n) and the preludes' shared
// internals; installs atob, btoa and structuredClone, declares DOMException, TextEncoder and TextDecoder, which deferred
// builds define on their first use (ADR 0269), and gives the other host preludes atob, addCloneProto,
// collectCloneProtos, interfaceObject, makeDOMException, isDOMException and encodingGroup on shared.
(function (G, n, shared) {
  'use strict';
  const defineProperty = Object.defineProperty;
  const getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  const getPrototypeOf = Object.getPrototypeOf;
  const setPrototypeOf = Object.setPrototypeOf;
  const ownKeys = Reflect.ownKeys;
  const ObjectHasOwn = Object.hasOwn;
  const apply = Reflect.apply;
  const reflectConstruct = Reflect.construct;
  const protoFrom = n.protoFrom;
  const makeError = n.newError;
  const nameProxy = n.nameProxy;
  const hidden = (o, k, v) => defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true });
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into these built-ins
  const { TypeError, RangeError, String, Uint8Array, ArrayBuffer, SharedArrayBuffer, DataView, Map, Date, RegExp, Error } = G;
  const ToObject = Object, isView = ArrayBuffer.isView, SetCtor = Set, ArrayCtor = Array, ProxyCtor = Proxy;
  const SymToStringTag = Symbol.toStringTag;
  const lazy = n.lazy, force = lazy.force;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeCharCodeAt = uncurryThis(String.prototype.charCodeAt), StringPrototypeSlice = uncurryThis(String.prototype.slice);
  const RegExpPrototypeExec = uncurryThis(RegExp.prototype.exec);
  const ObjectPrototypeHasOwnProperty = uncurryThis(Object.prototype.hasOwnProperty);
  const ObjectPrototypeToString = uncurryThis(Object.prototype.toString);
  const MapPrototypeHas = uncurryThis(Map.prototype.has), MapPrototypeGet = uncurryThis(Map.prototype.get);
  const MapPrototypeSet = uncurryThis(Map.prototype.set), SetPrototypeHas = uncurryThis(Set.prototype.has);
  const TAP = getPrototypeOf(Uint8Array.prototype);
  const TypedArrayPrototypeSet = uncurryThis(TAP.set);
  const taTagOf = uncurryThis(getOwnPropertyDescriptor(TAP, Symbol.toStringTag).get);
  const taLengthOf = uncurryThis(getOwnPropertyDescriptor(TAP, 'length').get);
  const taBufferOf = uncurryThis(getOwnPropertyDescriptor(TAP, 'buffer').get);
  const taOffsetOf = uncurryThis(getOwnPropertyDescriptor(TAP, 'byteOffset').get);
  const taByteLengthOf = uncurryThis(getOwnPropertyDescriptor(TAP, 'byteLength').get);
  const dvBufferOf = uncurryThis(getOwnPropertyDescriptor(DataView.prototype, 'buffer').get);
  const dvOffsetOf = uncurryThis(getOwnPropertyDescriptor(DataView.prototype, 'byteOffset').get);
  const dvByteLengthOf = uncurryThis(getOwnPropertyDescriptor(DataView.prototype, 'byteLength').get);
  // a typed array's or DataView's buffer, offset and length, read from its internal slots
  const viewBuffer = (v) => (taTagOf(v) !== undefined ? taBufferOf(v) : dvBufferOf(v));
  const viewOffset = (v) => (taTagOf(v) !== undefined ? taOffsetOf(v) : dvOffsetOf(v));
  const viewLength = (v) => (taTagOf(v) !== undefined ? taByteLengthOf(v) : dvByteLengthOf(v));
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { CreateDataPropertyOrThrow(list, list.length, v); };
  // ASCII whitespace (the Infra standard's: tab, LF, FF, CR, space)
  const isASCIIWhitespace = (c) => c === ' ' || c === '\t' || c === '\n' || c === '\f' || c === '\r';
  // s without ASCII whitespace at its ends, or anywhere (everywhere)
  const strip = (s, everywhere) => {
    let a = 0, b = s.length;
    if (!everywhere) {
      while (a < b && isASCIIWhitespace(s[a])) a++;
      while (b > a && isASCIIWhitespace(s[b - 1])) b--;
    }
    let r = '';
    for (let i = a; i < b; i++) if (!everywhere || !isASCIIWhitespace(s[i])) r += s[i];
    return r;
  };

  // Web IDL §3.7.1 / §3.6: interface object for a prelude class. Built as a Proxy over a dedicated target function,
  // never over the implementation class itself, so a script that alters the interface object's prototype does not
  // reach a class's super(). [[Construct]] converts arguments (convert returns Impl's constructor arguments), reads
  // NewTarget.prototype once via n.protoFrom (10.1.14 GetPrototypeFromConstructor), constructs Impl, and updates the
  // instance's prototype only when NewTarget gave a different one; [[Call]] throws a TypeError. parentProto sets the
  // interface object's own [[Prototype]] when it is not Function.prototype. Shared with fetch.js (Blob, File).
  function interfaceObject(Impl, name, length, convert, parentProto = undefined) {
    const implProto = Impl.prototype;
    const target = function () {};
    defineProperty(target, 'name', { __proto__: null, value: name, writable: false, enumerable: false, configurable: true });
    defineProperty(target, 'length', { __proto__: null, value: length, writable: false, enumerable: false, configurable: true });
    defineProperty(target, 'prototype', { __proto__: null, value: implProto, writable: false, enumerable: false, configurable: false });
    if (parentProto !== undefined) setPrototypeOf(target, parentProto);
    // the handler has no prototype: a trap it lacks is not looked up on Object.prototype
    const ctor = new ProxyCtor(target, {
      __proto__: null,
      construct(t, args, newTarget) {
        const implArgs = convert(args);
        const proto = protoFrom(newTarget, implProto);
        const o = reflectConstruct(Impl, implArgs, Impl);
        if (proto !== implProto) setPrototypeOf(o, proto);
        return o;
      },
      apply() {
        throw new TypeError(`Failed to construct '${name}': Please use the 'new' operator, this DOM object constructor cannot be called as a function.`);
      },
    });
    nameProxy(ctor, name);
    hidden(implProto, 'constructor', ctor);
    return ctor;
  }

  // ---------------- DOMException ----------------
  // built on the first use of DOMException, or of an error one is made for (deferred set-up, ADR 0269): the build reads
  // only what the lines above captured
  const ErrorCtor = Error;
  // DOMException's brand, a private field stamped on each one its constructor makes: the brand check reads it without
  // building the group, as structuredClone tests every object it clones
  let hasDOMBrand;
  class BrandStamp { constructor(o) { return o; } }
  class DOMBrand extends BrandStamp {
    #b;
    constructor(o) { super(o); }
    static { hasDOMBrand = (v) => #b in v; }
  }
  const domGroup = lazy.group(() => {
    // Web IDL §4.4 constants and §2.8.1 DOMException names legacy codes: [constantName, code, errorName]
    // Entries with null errorName are legacy constants that no longer have an error name in §2.8.1.
    const LEGACY_CODES = [
      ['INDEX_SIZE_ERR', 1, 'IndexSizeError'],
      ['DOMSTRING_SIZE_ERR', 2, null],
      ['HIERARCHY_REQUEST_ERR', 3, 'HierarchyRequestError'],
      ['WRONG_DOCUMENT_ERR', 4, 'WrongDocumentError'],
      ['INVALID_CHARACTER_ERR', 5, 'InvalidCharacterError'],
      ['NO_DATA_ALLOWED_ERR', 6, null],
      ['NO_MODIFICATION_ALLOWED_ERR', 7, 'NoModificationAllowedError'],
      ['NOT_FOUND_ERR', 8, 'NotFoundError'],
      ['NOT_SUPPORTED_ERR', 9, 'NotSupportedError'],
      ['INUSE_ATTRIBUTE_ERR', 10, 'InUseAttributeError'],
      ['INVALID_STATE_ERR', 11, 'InvalidStateError'],
      ['SYNTAX_ERR', 12, 'SyntaxError'],
      ['INVALID_MODIFICATION_ERR', 13, 'InvalidModificationError'],
      ['NAMESPACE_ERR', 14, 'NamespaceError'],
      ['INVALID_ACCESS_ERR', 15, 'InvalidAccessError'],
      ['VALIDATION_ERR', 16, null],
      ['TYPE_MISMATCH_ERR', 17, 'TypeMismatchError'],
      ['SECURITY_ERR', 18, 'SecurityError'],
      ['NETWORK_ERR', 19, 'NetworkError'],
      ['ABORT_ERR', 20, 'AbortError'],
      ['URL_MISMATCH_ERR', 21, 'URLMismatchError'],
      ['QUOTA_EXCEEDED_ERR', 22, 'QuotaExceededError'],
      ['TIMEOUT_ERR', 23, 'TimeoutError'],
      ['INVALID_NODE_TYPE_ERR', 24, 'InvalidNodeTypeError'],
      ['DATA_CLONE_ERR', 25, 'DataCloneError'],
    ];
    // without a prototype: a name the table lacks has code 0, even one Object.prototype holds (toString)
    const CODES = { __proto__: null };
    for (let i = 0; i < LEGACY_CODES.length; i++) {
      const entry = LEGACY_CODES[i];
      if (entry[2] !== null) CODES[entry[2]] = entry[1];
    }
    // Web IDL §3.2.10 DOMString: ToString, which throws a TypeError for a Symbol
    const toDOMString = (v) => {
      if (typeof v === 'symbol') throw new TypeError('Cannot convert a Symbol value to a string');
      return String(v);
    };
    // returns the object it is given, so super(o) in a class that extends it makes o the instance: DOMException's
    // private fields and own properties land on the error object newError made, the one with [[ErrorData]]
    class Stamp { constructor(o) { return o; } }
    let domExceptionName, domExceptionMessage;
    // Web IDL §3.14.1 / §4.4: an Error by both its prototype chain (%Error.prototype%, §3.7.3) and [[ErrorData]]
    // (so Error.isError holds), with prototype getters for name, message and code, own enumerable copies, and a stack
    // whose first line is built from name and message, followed by the engine's captured frames. Public construction
    // goes through DOMExceptionCtor so arguments convert before NewTarget.prototype is read (Web IDL §3.7.1 / §3.6);
    // internal construction goes through makeDOMException with already-converted strings.
    class DOMException extends Stamp {
      #name;
      #message;
      static {
        domExceptionName = (v) => v.#name;
        domExceptionMessage = (v) => v.#message;
      }
      constructor(message, name) {
        super(new DOMBrand(makeError(DOMExceptionProto, name, message)));
        this.#name = name;
        this.#message = message;
        // GocciaScript keeps name, message and code as own enumerable properties alongside the prototype getters
        const code = CODES[name];
        CreateDataPropertyOrThrow(this, 'name', name);
        CreateDataPropertyOrThrow(this, 'message', message);
        CreateDataPropertyOrThrow(this, 'code', code === undefined ? 0 : code);
      }
      get name() {
        if (this === null || typeof this !== 'object' || !(#name in this)) throw new TypeError('DOMException.prototype.name: not a DOMException');
        return this.#name;
      }
      get message() {
        if (this === null || typeof this !== 'object' || !(#name in this)) throw new TypeError('DOMException.prototype.message: not a DOMException');
        return this.#message;
      }
      get code() {
        if (this === null || typeof this !== 'object' || !(#name in this)) throw new TypeError('DOMException.prototype.code: not a DOMException');
        const c = CODES[this.#name];
        return c === undefined ? 0 : c;
      }
    }
    const DOMExceptionProto = DOMException.prototype;
    setPrototypeOf(DOMExceptionProto, ErrorCtor.prototype);
    const GETTERS = ['name', 'message', 'code'];
    for (let i = 0; i < GETTERS.length; i++) {
      const d = getOwnPropertyDescriptor(DOMExceptionProto, GETTERS[i]);
      defineProperty(DOMExceptionProto, GETTERS[i], { __proto__: null, get: d.get, set: d.set, enumerable: true, configurable: d.configurable });
    }
    defineProperty(DOMExceptionProto, SymToStringTag, { __proto__: null, value: 'DOMException', configurable: true });
    // Web IDL §3.7.1 sets an uninherited interface object's [[Prototype]] to %Function.prototype%; only the interface
    // prototype object takes %Error.prototype% (§3.7.3 / §3.14.1).
    const DOMExceptionCtor = interfaceObject(DOMException, 'DOMException', 0, (args) => {
      // Web IDL §3.6 / §4.4: convert optional DOMString message, then name, once each, before reading prototype
      const msg = args.length > 0 && args[0] !== undefined ? toDOMString(args[0]) : '';
      const errName = args.length > 1 && args[1] !== undefined ? toDOMString(args[1]) : 'Error';
      return [msg, errName];
    });
    for (let i = 0; i < LEGACY_CODES.length; i++) {
      const entry = LEGACY_CODES[i];
      const desc = { __proto__: null, value: entry[1], writable: false, enumerable: true, configurable: false };
      defineProperty(DOMExceptionCtor, entry[0], desc);
      defineProperty(DOMExceptionProto, entry[0], desc);
    }
    addCloneProto(DOMExceptionProto);
    lazy.resolve(G, 'DOMException', DOMExceptionCtor);
    return {
      __proto__: null, name: domExceptionName, message: domExceptionMessage,
      make: (message, name) => new DOMException(message, name),
    };
  });
  // a DOMException (already-converted strings): through the group, whether it has been built or not, so a call counts
  // the same instructions either way; the brand check reads the stamp, which only a built group's constructor makes
  const makeDOMException = (message, name) => force(domGroup).make(message, name);
  const isDOMException = (v) => v !== null && typeof v === 'object' && hasDOMBrand(v);

  // ---------------- atob / btoa ----------------
  const fromBase64 = Uint8Array.fromBase64;
  const toBase64 = Uint8Array.prototype.toBase64;
  const fromCharCode = String.fromCharCode;
  function atob(data) {
    if (arguments.length < 1) throw new TypeError("Failed to execute 'atob': 1 argument required, but only 0 present.");
    let s = String(data);
    if (RegExpPrototypeExec(/[\t\n\f\r ]/, s) !== null) s = strip(s, true);
    // (an empty string has no last character to read: s[-1] would be looked up on Object.prototype)
    if (s.length > 0 && s.length % 4 === 0) s = s[s.length - 1] !== '=' ? s : StringPrototypeSlice(s, 0, s[s.length - 2] === '=' ? -2 : -1);
    if (s.length % 4 === 1 || RegExpPrototypeExec(/[^A-Za-z0-9+/]/, s) !== null)
      throw makeDOMException("Failed to execute 'atob': The string to be decoded is not correctly encoded.", 'InvalidCharacterError');
    const bytes = fromBase64(s, { __proto__: null, lastChunkHandling: 'loose' });
    let out = '';
    // by chunks, each a view of the bytes with an own length (subarray would look up the species, and apply would
    // read the length through %TypedArray%.prototype's getter)
    const length = taLengthOf(bytes), buffer = taBufferOf(bytes), offset = taOffsetOf(bytes);
    for (let i = 0; i < length; i += 8192) {
      const n = length < i + 8192 ? length - i : 8192, chunk = new Uint8Array(buffer, offset + i, n);
      defineProperty(chunk, 'length', { __proto__: null, value: n });
      out += apply(fromCharCode, null, chunk);
    }
    return out;
  }
  function btoa(data) {
    if (arguments.length < 1) throw new TypeError("Failed to execute 'btoa': 1 argument required, but only 0 present.");
    const s = String(data);
    const bytes = new Uint8Array(s.length);
    for (let i = 0; i < s.length; i++) {
      const c = StringPrototypeCharCodeAt(s, i);
      if (c > 255)
        throw makeDOMException("Failed to execute 'btoa': The string to be encoded contains characters outside of the Latin1 range.", 'InvalidCharacterError');
      bytes[i] = c;
    }
    return apply(toBase64, bytes, []);
  }

  // ---------------- structuredClone ----------------
  // brand checks through the intrinsics, captured now so later changes to the prototypes cannot reach them
  const brand = (fn) => (v) => { try { apply(fn, v, []); return true; } catch { return false; } };
  const getter = (proto, k) => getOwnPropertyDescriptor(proto, k).get;
  const dateValue = Date.prototype.getTime;
  const isDate = brand(dateValue);
  const regexpSource = getter(RegExp.prototype, 'source');
  // a RegExp's flags from its internal slot, each flag's own getter (the flags getter would look each one up)
  const FLAG_GETTERS = [['d', 'hasIndices'], ['g', 'global'], ['i', 'ignoreCase'], ['m', 'multiline'], ['s', 'dotAll'],
    ['u', 'unicode'], ['v', 'unicodeSets'], ['y', 'sticky']];
  for (let i = 0; i < FLAG_GETTERS.length; i++) FLAG_GETTERS[i][1] = getter(RegExp.prototype, FLAG_GETTERS[i][1]);
  const regexpFlags = (re) => { let f = ''; for (let i = 0; i < FLAG_GETTERS.length; i++) if (apply(FLAG_GETTERS[i][1], re, [])) f += FLAG_GETTERS[i][0]; return f; };
  const isRegExp = (v) => { try { apply(regexpSource, v, []); return getPrototypeOf(v) !== null && v !== RegExp.prototype; } catch { return false; } };
  const boolValue = Boolean.prototype.valueOf, numValue = Number.prototype.valueOf, strValue = String.prototype.valueOf;
  const bigValue = BigInt.prototype.valueOf, symValue = Symbol.prototype.valueOf;
  const isBool = brand(boolValue), isNum = brand(numValue), isStr = brand(strValue), isBig = brand(bigValue);
  const isSym = brand(symValue);
  const abByteLength = getter(ArrayBuffer.prototype, 'byteLength');
  const abDetached = getter(ArrayBuffer.prototype, 'detached');
  const abResizable = getter(ArrayBuffer.prototype, 'resizable'), abMax = getter(ArrayBuffer.prototype, 'maxByteLength');
  const abResize = ArrayBuffer.prototype.resize;
  // DetachArrayBuffer: transferring to a new zero-length buffer detaches the source without copying its bytes (an
  // immutable buffer cannot be detached: the TypeError, as DetachArrayBuffer throws)
  const abTransferToFixedLength = ArrayBuffer.prototype.transferToFixedLength;
  const isAB = brand(abByteLength);
  const sabByteLength = getter(SharedArrayBuffer.prototype, 'byteLength');
  const isSAB = brand(sabByteLength);
  const TypedArrayProto = getPrototypeOf(Uint8Array.prototype);
  const taTag = getter(TypedArrayProto, Symbol.toStringTag);
  const taBuffer = getter(TypedArrayProto, 'buffer'), taOffset = getter(TypedArrayProto, 'byteOffset');
  const taLength = getter(TypedArrayProto, 'length');
  const dvBuffer = getter(DataView.prototype, 'buffer'), dvOffset = getter(DataView.prototype, 'byteOffset');
  const dvLength = getter(DataView.prototype, 'byteLength');
  const isDV = brand(dvBuffer);
  const mapForEach = Map.prototype.forEach, mapSet = Map.prototype.set, isMap = brand(getter(Map.prototype, 'size'));
  const setForEach = Set.prototype.forEach, setAdd = Set.prototype.add, isSet = brand(getter(Set.prototype, 'size'));
  const isError = Error.isError;
  const isArray = Array.isArray;
  const ERROR_TYPES = { Error, EvalError, RangeError, ReferenceError, SyntaxError, TypeError, URIError };
  const ctors = { Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float16Array,
    Float32Array, Float64Array, BigInt64Array, BigUint64Array };

  function cloneError(what) {
    return makeDOMException(`${what} could not be cloned.`, 'DataCloneError');
  }
  function describe(v) {
    if (typeof v === 'function') return v.name ? `function ${v.name}` : 'function';
    if (typeof v === 'symbol') return String(v);
    return 'value';
  }

  // the nesting a clone follows before it gives up, as a RangeError
  const MAX_DEPTH = 256;
  // the prototypes of the engine's and the host's classes (a prelude's class keeps its internal slots in private
  // fields, so an instance is an ordinary object): an object that inherits from one has no serialization. The values
  // to look at are taken once every host prelude has run (host.js calls shared.collectCloneProtos), before any script
  // can change the globals; the set is made from them by a deferred build on the first clone that needs it (ADR 0269),
  // as reading each class's source is the larger part of the work
  let intrinsicProtos = null;
  let protoGroup = null;
  const fnToString = Function.prototype.toString, nativeSource = /\{\s*\[native code\]\s*\}\s*$/;
  const ObjectProto = Object.prototype, ArrayProto = Array.prototype;
  const SetPrototypeAdd = uncurryThis(Set.prototype.add);
  // the prototypes found before the set exists: a class a deferred build defines (Temporal's, the events'), and the
  // classes behind an interface object (DOMException here, Blob and File in fetch.js), which the scan cannot see
  // through, whose builds add their own
  const laterProtos = [];
  function addCloneProto(p) {
    if (p === null || typeof p !== 'object' || p === ObjectProto || p === ArrayProto) return;
    if (intrinsicProtos !== null) SetPrototypeAdd(intrinsicProtos, p);
    else append(laterProtos, p);
  }
  // a prelude's class: compiled JS whose source reads as native code (a native constructor's instances carry their
  // kind, which plainCloneable sees, and a script's class shows its source)
  const isPreludeClass = (v) => RegExpPrototypeExec(nativeSource, apply(fnToString, v, [])) !== null;
  // v's "prototype" as it is now, when v is compiled JS (a prelude's class or a script's), else undefined
  const ownPrototype = (v) => {
    if (typeof v !== 'function' || !n.isBytecode(v)) return undefined;
    const pd = getOwnPropertyDescriptor(v, 'prototype');
    return pd !== undefined && ObjectHasOwn(pd, 'value') ? pd.value : undefined;
  };
  const check = (v) => {
    const p = ownPrototype(v);
    if (p !== undefined && isPreludeClass(v)) addCloneProto(p);
  };
  // a property a deferred build defines (ADR 0266, ADR 0269) is checked as the build defines it, with only what this
  // prelude captured (the build may run after a script changed the globals). Each other compiled function is kept for
  // the set with its "prototype" read now, as a script may replace a prelude function's "prototype" before the set is
  // made; the set's build tests its source, the costly part, which no script can change
  const scan = (ns, values) => {
    const keys = ownKeys(ns);
    for (let i = 0; i < keys.length; i++) {
      if (n.lazy.whenDefined(ns, keys[i], check)) continue;
      const d = getOwnPropertyDescriptor(ns, keys[i]);
      if (d === undefined || !ObjectHasOwn(d, 'value')) continue;
      if (values === null) { check(d.value); continue; }
      const p = ownPrototype(d.value);
      if (p !== undefined) append(values, [d.value, p]);
    }
  };
  // the global object's values and the hidden prototypes, taken now, and the function that makes the set from them
  // (protoGroup's build)
  function collectIntrinsicProtos() {
    const values = [];
    // (for the deferred namespaces, Temporal and Intl, check finds no class: scanNamespace below reads into them)
    scan(G, values);
    const scanNamespace = (v) => { if (v !== null && typeof v === 'object') scan(v, null); };
    const NAMESPACES = ['Temporal', 'Intl'];
    for (let i = 0; i < NAMESPACES.length; i++) if (!n.lazy.whenDefined(G, NAMESPACES[i], scanNamespace)) scanNamespace(G[NAMESPACES[i]]);
    const hidden = [
      getPrototypeOf([][SymIterator]()), getPrototypeOf(new Map().entries()), getPrototypeOf(new Set().values()),
      getPrototypeOf(''[SymIterator]()), getPrototypeOf('a'.matchAll(/a/g)), getPrototypeOf([].values().map((x) => x)),
      getPrototypeOf(function* () {}.prototype), getPrototypeOf(async function* () {}.prototype),
    ];
    if (typeof Iterator === 'function') append(hidden, Iterator.prototype);
    return () => {
      intrinsicProtos = new SetCtor();
      for (let i = 0; i < laterProtos.length; i++) SetPrototypeAdd(intrinsicProtos, laterProtos[i]);
      for (let i = 0; i < values.length; i++) if (isPreludeClass(values[i][0])) addCloneProto(values[i][1]);
      for (let i = 0; i < hidden.length; i++) addCloneProto(hidden[i]);
      return intrinsicProtos;
    };
  }
  // whether v inherits from one of them: through the group, built or not, so the check counts the same instructions
  // either way (host.js calls collectCloneProtos on every install that has this prelude)
  function hasIntrinsicProto(v) {
    const set = force(protoGroup);
    for (let p = getPrototypeOf(v); p !== null; p = getPrototypeOf(p)) if (SetPrototypeHas(set, p)) return true;
    return false;
  }

  // Web IDL, StructuredSerializeOptions: the dictionary's transfer member as a sequence<object>, read through the
  // iterator method it was looked up with (an absent member is the empty list)
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');
  const SymIterator = Symbol.iterator;
  function transferList(options) {
    const list = [];
    if (options === undefined || options === null) return list;
    if (!isObject(options))
      throw new TypeError("Failed to execute 'structuredClone': The provided value is not of type 'StructuredSerializeOptions'.");
    const transfer = options.transfer;
    if (transfer === undefined) return list;
    const method = isObject(transfer) ? transfer[SymIterator] : undefined;
    if (typeof method !== 'function')
      throw new TypeError("Failed to execute 'structuredClone': Failed to read the 'transfer' property from 'StructuredSerializeOptions': The provided value cannot be converted to a sequence.");
    const it = apply(method, transfer, []);
    if (!isObject(it)) throw new TypeError("Failed to execute 'structuredClone': the transfer list's iterator is not an object");
    const next = it.next;
    for (;;) {
      if (typeof next !== 'function') throw new TypeError("Failed to execute 'structuredClone': the transfer list's iterator.next is not a function");
      const r = apply(next, it, []);
      if (!isObject(r)) throw new TypeError("Failed to execute 'structuredClone': the transfer list's iterator result is not an object");
      if (r.done) return list;
      const v = r.value;
      if (!isObject(v))
        throw new TypeError("Failed to execute 'structuredClone': Failed to read the 'transfer' property from 'StructuredSerializeOptions': Iterator value is not an object.");
      append(list, v);
    }
  }

  function structuredClone(value, options = undefined) {
    if (arguments.length < 1)
      throw new TypeError("Failed to execute 'structuredClone': 1 argument required, but only 0 present.");
    // HTML StructuredSerializeWithTransfer, steps 1 and 2: every transferable an ArrayBuffer (GocciaScript has no
    // transferable platform object), none shared or listed twice, before anything is serialized
    const transfers = transferList(options);
    const transferring = new Map();   // each transferable, to its clone once the value reaches it (else null)
    for (let i = 0; i < transfers.length; i++) {
      const t = transfers[i];
      if (!isAB(t)) {
        throw makeDOMException(isSAB(t) ? 'A SharedArrayBuffer could not be transferred.'
          : `Value at index ${i} does not have a transferable type.`, 'DataCloneError');
      }
      if (MapPrototypeHas(transferring, t)) throw makeDOMException(`ArrayBuffer at index ${i} is a duplicate of an earlier ArrayBuffer.`, 'DataCloneError');
      MapPrototypeSet(transferring, t, null);
    }
    const memory = new Map();
    let depth = 0;
    const clone = (v) => {
      if (++depth > MAX_DEPTH) throw new RangeError('Maximum call stack size exceeded');
      try { return cloneAt(v); } finally { depth--; }
    };
    // the clone of a view's buffer; a transferable's clone first takes the length the source has now (a getter can
    // have resized it since the value reached it), so the view fits it as it would the buffer HTML transfers once
    // serialization has ended
    const viewBufferClone = (buffer) => {
      const b = clone(buffer);
      if (MapPrototypeHas(transferring, buffer) && apply(abResizable, b, [])) {
        const len = apply(abByteLength, buffer, []);
        if (apply(abByteLength, b, []) !== len) apply(abResize, b, [len]);
      }
      return b;
    };
    const cloneAt = (v) => {
      const t = typeof v;
      if (t === 'symbol') throw cloneError(describe(v));
      if (t === 'function') throw cloneError(describe(v));
      if (v === null || t !== 'object') return v;
      if (MapPrototypeHas(memory, v)) return MapPrototypeGet(memory, v);
      let out;
      if (isBool(v)) { out = ToObject(apply(boolValue, v, [])); MapPrototypeSet(memory, v, out); return out; }
      if (isNum(v)) { out = ToObject(apply(numValue, v, [])); MapPrototypeSet(memory, v, out); return out; }
      if (isBig(v)) { out = ToObject(apply(bigValue, v, [])); MapPrototypeSet(memory, v, out); return out; }
      if (isStr(v)) { out = ToObject(apply(strValue, v, [])); MapPrototypeSet(memory, v, out); return out; }
      if (isSym(v)) throw cloneError('Symbol object');
      if (isDate(v)) { out = new Date(apply(dateValue, v, [])); MapPrototypeSet(memory, v, out); return out; }
      if (isRegExp(v)) { out = new RegExp(apply(regexpSource, v, []), regexpFlags(v)); MapPrototypeSet(memory, v, out); return out; }
      if (isSAB(v)) {
        const len = apply(sabByteLength, v, []);
        out = new SharedArrayBuffer(len);
        TypedArrayPrototypeSet(new Uint8Array(out), new Uint8Array(v));
        MapPrototypeSet(memory, v, out);
        return out;
      }
      if (isAB(v) && MapPrototypeHas(transferring, v)) {
        // a transferable: its clone is made now, for the views on it, and gets the bytes once the serialization has
        // succeeded and the source is detached (StructuredSerializeWithTransfer, step 5)
        out = apply(abResizable, v, []) ? new ArrayBuffer(apply(abByteLength, v, []), { maxByteLength: apply(abMax, v, []) })
          : new ArrayBuffer(apply(abByteLength, v, []));
        MapPrototypeSet(memory, v, out);
        MapPrototypeSet(transferring, v, out);
        return out;
      }
      if (isAB(v)) {
        if (apply(abDetached, v, [])) throw makeDOMException('An ArrayBuffer is detached and could not be cloned.', 'DataCloneError');
        if (apply(abResizable, v, [])) {
          out = new ArrayBuffer(apply(abByteLength, v, []), { maxByteLength: apply(abMax, v, []) });
          TypedArrayPrototypeSet(new Uint8Array(out), new Uint8Array(v));
        } else {
          // a copy (slice would look up the species constructor)
          out = new ArrayBuffer(apply(abByteLength, v, []));
          TypedArrayPrototypeSet(new Uint8Array(out), new Uint8Array(v));
        }
        MapPrototypeSet(memory, v, out);
        return out;
      }
      const tag = apply(taTag, v, []);
      if (tag !== undefined) {
        const info = n.viewInfo(v);   // [length-tracking, out of bounds]
        if (info[1]) throw makeDOMException(`${tag} is out of bounds of its ArrayBuffer and could not be cloned.`, 'DataCloneError');
        const b = viewBufferClone(apply(taBuffer, v, []));
        out = info[0] ? new ctors[tag](b, apply(taOffset, v, [])) : new ctors[tag](b, apply(taOffset, v, []), apply(taLength, v, []));
        MapPrototypeSet(memory, v, out);
        return out;
      }
      if (isDV(v)) {
        const dvInfo = n.viewInfo(v);
        if (dvInfo[1]) throw makeDOMException('DataView is out of bounds of its ArrayBuffer and could not be cloned.', 'DataCloneError');
        const len = apply(dvLength, v, []);
        const tracking = dvInfo[0];
        const b = viewBufferClone(apply(dvBuffer, v, []));
        out = tracking ? new DataView(b, apply(dvOffset, v, [])) : new DataView(b, apply(dvOffset, v, []), len);
        MapPrototypeSet(memory, v, out);
        return out;
      }
      if (isDOMException(v)) {
        // HTML §2.7.4 / §2.7.7 and Web IDL §4.4: serialize and deserialize the stored name and message, not own properties
        const dom = force(domGroup);
        out = dom.make(dom.message(v), dom.name(v));
        defineProperty(out, 'stack', { __proto__: null, value: v.stack, writable: true, enumerable: false, configurable: true });
        MapPrototypeSet(memory, v, out);
        return out;
      }
      if (isMap(v)) {
        out = new Map();
        MapPrototypeSet(memory, v, out);
        const entries = [];
        apply(mapForEach, v, [(val, key) => append(entries, [key, val])]);
        for (let i = 0; i < entries.length; i++) apply(mapSet, out, [clone(entries[i][0]), clone(entries[i][1])]);
        return out;
      }
      if (isSet(v)) {
        out = new SetCtor();
        MapPrototypeSet(memory, v, out);
        const items = [];
        apply(setForEach, v, [(val) => append(items, val)]);
        for (let i = 0; i < items.length; i++) apply(setAdd, out, [clone(items[i])]);
        return out;
      }
      if (isError(v)) {
        let name = v.name;
        name = name === undefined ? 'Error' : String(name);
        const Ctor = ObjectPrototypeHasOwnProperty(ERROR_TYPES, name) ? ERROR_TYPES[name] : Error;
        const hasMessage = getOwnPropertyDescriptor(v, 'message') !== undefined;
        const message = hasMessage ? String(v.message) : undefined;
        out = hasMessage ? new Ctor(message) : new Ctor();
        const stack = v.stack;
        if (typeof stack === 'string') defineProperty(out, 'stack', { __proto__: null, value: stack, writable: true, enumerable: false, configurable: true });
        MapPrototypeSet(memory, v, out);
        // the cause, as browsers attach it (HTML leaves "interesting accompanying data" to the user agent): an own data
        // property's value, cloned (after the error is in memory, so a cause that refers back to it is the clone),
        // defined as InstallErrorCause defines it
        const causeDesc = getOwnPropertyDescriptor(v, 'cause');
        if (causeDesc !== undefined && ObjectPrototypeHasOwnProperty(causeDesc, 'value'))
          defineProperty(out, 'cause', { __proto__: null, value: clone(causeDesc.value), writable: true, enumerable: false, configurable: true });
        return out;
      }
      // a Blob or File, a serializable platform object (File API): fetch.js makes its clone
      if (shared.cloneBlob !== undefined) {
        out = shared.cloneBlob(v);
        if (out !== undefined) { MapPrototypeSet(memory, v, out); return out; }
      }
      if (!n.plainCloneable(v) || hasIntrinsicProto(v)) throw cloneError(StringPrototypeSlice(ObjectPrototypeToString(v), 8, -1) + ' object');
      if (isArray(v)) {
        out = new ArrayCtor(v.length);
        MapPrototypeSet(memory, v, out);
      } else {
        out = {};
        MapPrototypeSet(memory, v, out);
      }
      const keys = ownKeys(v);
      for (let i = 0; i < keys.length; i++) {
        const key = keys[i];
        if (typeof key !== 'string') continue;
        const d = getOwnPropertyDescriptor(v, key);
        if (d === undefined || !d.enumerable) continue;
        if (isArray(v) && key === 'length') continue;
        // defined (CreateDataProperty): a setter a script put on Array.prototype or Object.prototype must not see it
        CreateDataPropertyOrThrow(out, key, clone(v[key]));
      }
      return out;
    };
    const result = clone(value);
    // StructuredSerializeWithTransfer, step 5, in list order: a transferable detached by now is a DataCloneError
    // (the ones before it stay detached); each other one's bytes, as they are now, go to its clone, and it is
    // detached. The bytes are copied once rather than moved: the clone has to exist before the detach, for the views
    // the value holds on it.
    for (let i = 0; i < transfers.length; i++) {
      const t = transfers[i];
      if (apply(abDetached, t, [])) throw makeDOMException(`ArrayBuffer at index ${i} is already detached.`, 'DataCloneError');
      const target = MapPrototypeGet(transferring, t);
      if (target !== null) {
        const len = apply(abByteLength, t, []);
        // a resizable source resized since the value reached it: the clone takes its length now
        if (apply(abByteLength, target, []) !== len) apply(abResize, target, [len]);
        TypedArrayPrototypeSet(new Uint8Array(target), new Uint8Array(t));
      }
      apply(abTransferToFixedLength, t, [0]);
    }
    return result;
  }

  // ---------------- TextEncoder / TextDecoder (WHATWG Encoding: UTF-8, and every other encoding to decode) ----------------
  // built on the first use of either (deferred set-up, ADR 0269), from what the lines above captured
  const sabGrowable = getter(SharedArrayBuffer.prototype, 'growable');
  const encodingGroup = lazy.group(() => {
    // Web IDL without [AllowResizable]: a resizable ArrayBuffer or a growable SharedArrayBuffer is refused, whatever
    // has happened to it since
    function resizableBuffer(b) {
      if (isAB(b)) return apply(abResizable, b, []);
      if (isSAB(b)) return apply(sabGrowable, b, []);
      return false;
    }
    class TextEncoder {
      #brand = true;
      constructor() {}
      static #check(e, what) {
        if (e === null || typeof e !== 'object' || !(#brand in e)) throw new TypeError(`TextEncoder.prototype.${what}: Illegal invocation`);
      }
      get encoding() { TextEncoder.#check(this, 'encoding'); return 'utf-8'; }
      // the host encodes (a lone surrogate becomes U+FFFD): the bytes are counted, reserved at once, then written
      encode(input = '') {
        TextEncoder.#check(this, 'encode');
        const s = String(input);
        const out = new Uint8Array(n.utf8Length(s));
        n.utf8Write(s, out, 0);
        return out;
      }
      encodeInto(source, destination) {
        TextEncoder.#check(this, 'encodeInto');
        if (!isView(destination) || taTagOf(destination) !== 'Uint8Array') throw new TypeError("Failed to execute 'encodeInto' on 'TextEncoder': parameter 2 is not of type 'Uint8Array'.");
        const s = String(source);   // converted first, as Web IDL converts the arguments in order
        if (resizableBuffer(taBufferOf(destination))) throw new TypeError("Failed to execute 'encodeInto' on 'TextEncoder': The provided Uint8Array value must not be resizable.");
        const r = n.utf8Write(s, destination, 0);
        return { read: r[0], written: r[1] };
      }
    }
    defineProperty(TextEncoder.prototype, SymToStringTag, { __proto__: null, value: 'TextEncoder', configurable: true });

    const EMPTY_BYTES = new Uint8Array(0);
    // the encodings the host's encodingFor answers: UTF-8 is 0, UTF-16BE and UTF-16LE are named so, the legacy
    // multi-byte encodings are those named in MULTI_BYTE, and every other one is a single-byte encoding
    const UTF8 = 0;
    const MULTI_BYTE = { __proto__: null, gbk: true, gb18030: true, big5: true, 'euc-jp': true, 'iso-2022-jp': true, shift_jis: true, 'euc-kr': true };
    class TextDecoder {
      #encoding;
      #name;
      #utf16;     // 'be' or 'le' for UTF-16BE or UTF-16LE, else undefined
      #multiByte = false;   // a legacy multi-byte encoding
      #state = 0;           // a legacy multi-byte decoder's state a streaming decode left, packed by the host (0: new)
      #fatal;
      #ignoreBOM;
      #pending = EMPTY_BYTES;   // the bytes of an incomplete sequence a streaming decode kept
      #bomSeen = false;
      constructor(label = 'utf-8', options = undefined) {
        // Web IDL converts both arguments before the constructor's steps run: the label as a DOMString (a Symbol is a
        // TypeError), then the options as a TextDecoderOptions dictionary, its members read in order (fatal, ignoreBOM)
        if (typeof label === 'symbol') throw new TypeError("Failed to construct 'TextDecoder': Cannot convert a Symbol value to a string.");
        const l = String(label);
        if (options !== undefined && options !== null && typeof options !== 'object' && typeof options !== 'function')
          throw new TypeError("Failed to construct 'TextDecoder': The provided value is not of type 'TextDecoderOptions'.");
        const o = options === undefined || options === null ? { __proto__: null } : options;
        const fatal = !!o.fatal;
        const ignoreBOM = !!o.ignoreBOM;
        // the host strips ASCII whitespace from the label's ends and lowercases ASCII only, as "get an encoding" does;
        // a label it does not know, the replacement encoding's among them, is refused
        const encoding = n.encodingFor(l);
        if (encoding < 0) throw new RangeError(`The encoding label provided ('${l}') is invalid.`);
        this.#fatal = fatal;
        this.#ignoreBOM = ignoreBOM;
        this.#encoding = encoding;
        this.#name = n.encodingName(encoding);
        if (this.#name === 'utf-16be') this.#utf16 = 'be';
        else if (this.#name === 'utf-16le') this.#utf16 = 'le';
        else this.#multiByte = MULTI_BYTE[this.#name] === true;
      }
      static #check(d, what) {
        if (d === null || typeof d !== 'object' || !(#fatal in d)) throw new TypeError(`TextDecoder.prototype.${what}: Illegal invocation`);
      }
      get encoding() { TextDecoder.#check(this, 'encoding'); return this.#name; }
      get fatal() { TextDecoder.#check(this, 'fatal'); return this.#fatal; }
      get ignoreBOM() { TextDecoder.#check(this, 'ignoreBOM'); return this.#ignoreBOM; }
      decode(input = undefined, options = undefined) {
        TextDecoder.#check(this, 'decode');
        let bytes;
        const buffer = input === undefined ? undefined : isAB(input) || isSAB(input) ? input : isView(input) ? viewBuffer(input) : undefined;
        if (buffer !== undefined && resizableBuffer(buffer))
          throw new TypeError("Failed to execute 'decode' on 'TextDecoder': The provided ArrayBufferView value must not be resizable.");
        if (input === undefined) bytes = new Uint8Array(0);
        // a detached buffer, like a view of one, decodes as nothing
        else if (isAB(input) && apply(abDetached, input, [])) bytes = new Uint8Array(0);
        else if (isAB(input) || isSAB(input)) bytes = new Uint8Array(input);
        else if (isView(input)) {
          // a view of a detached buffer decodes as nothing
          bytes = isAB(buffer) && apply(abDetached, buffer, []) ? new Uint8Array(0)
            : new Uint8Array(buffer, viewOffset(input), viewLength(input));
        }
        else throw new TypeError("Failed to execute 'decode' on 'TextDecoder': The provided value is not of type '(ArrayBuffer or ArrayBufferView)'.");
        const stream = options !== undefined && options !== null && !!options.stream;
        // a legacy multi-byte decoder strips no byte order mark (TextDecoder strips one only for UTF-8 and UTF-16); its
        // state (its leading bytes, and ISO-2022-JP's mode) is kept between the calls of a stream, and a new decoder
        // starts the next call after the stream ends or after a fatal decoder's error (null)
        if (this.#multiByte) {
          const r = n.multiByteDecode(this.#encoding, bytes, this.#state, stream, this.#fatal);
          if (r === null) { this.#state = 0; throw new TypeError("Failed to execute 'decode' on 'TextDecoder': The encoded data was not valid."); }
          this.#state = stream ? r[1] : 0;
          return r[0];
        }
        // a single-byte decoder keeps nothing between calls and strips no byte order mark (TextDecoder strips a leading
        // U+FEFF only for UTF-8 and UTF-16): each byte is one code point, or U+FFFD, or a fatal decoder's error (null)
        if (this.#encoding !== UTF8 && this.#utf16 === undefined) {
          const text = n.singleByteDecode(this.#encoding, bytes, this.#fatal);
          if (text === null) throw new TypeError("Failed to execute 'decode' on 'TextDecoder': The encoded data was not valid.");
          return text;
        }
        // the host decodes the bytes an earlier streaming call kept, then these, after Web IDL has converted the options
        // (a stream getter can write the bytes first): [text, the bytes of an incomplete sequence the stream ends in], or
        // null for a fatal decoder's error. It decodes a copy of a SharedArrayBuffer's bytes (Encoding's decode(), step
        // 3), which another thread can write meanwhile, and takes the kept bytes from that copy. For UTF-16 the kept
        // bytes are a lead surrogate's, perhaps with one byte after it, or one odd byte.
        const r = this.#utf16 === undefined ? n.utf8Decode(this.#pending, bytes, stream, this.#fatal)
          : n.utf16Decode(this.#pending, bytes, stream, this.#fatal, this.#utf16 === 'be');
        this.#pending = EMPTY_BYTES;
        if (r === null) { this.#bomSeen = false; throw new TypeError("Failed to execute 'decode' on 'TextDecoder': The encoded data was not valid."); }
        let out = r[0];
        const rest = r[1];
        if (rest.length > 0) {
          const kept = new Uint8Array(rest.length);
          for (let k = 0; k < rest.length; k++) kept[k] = rest[k];
          this.#pending = kept;
        }
        if (!this.#ignoreBOM && !this.#bomSeen && out.length > 0) {
          if (StringPrototypeCharCodeAt(out, 0) === 0xFEFF) out = StringPrototypeSlice(out, 1);
          this.#bomSeen = true;
        } else if (out.length > 0) this.#bomSeen = true;
        if (!stream) this.#bomSeen = false;
        return out;
      }
    }
    defineProperty(TextDecoder.prototype, SymToStringTag, { __proto__: null, value: 'TextDecoder', configurable: true });
    const ATTRIBUTES = [[TextEncoder, ['encoding']], [TextDecoder, ['encoding', 'fatal', 'ignoreBOM']]];
    for (let i = 0; i < ATTRIBUTES.length; i++) {
      const proto = ATTRIBUTES[i][0].prototype, names = ATTRIBUTES[i][1];
      for (let j = 0; j < names.length; j++) {
        const d = getOwnPropertyDescriptor(proto, names[j]);
        defineProperty(proto, names[j], { __proto__: null, get: d.get, set: d.set, enumerable: true, configurable: d.configurable });
      }
    }
    lazy.resolve(G, 'TextEncoder', TextEncoder);
    lazy.resolve(G, 'TextDecoder', TextDecoder);
    // the methods fetch.js and jsonl.js call, taken before a script can reach the prototypes, and called through the
    // captured Reflect.apply (binding them would read the live Function.prototype.call's length and name)
    const encodeFn = TextEncoder.prototype.encode, decodeFn = TextDecoder.prototype.decode;
    return {
      __proto__: null, TextEncoder, TextDecoder,
      encode: (encoder, s) => apply(encodeFn, encoder, [s]),
      decode: (decoder, bytes) => apply(decodeFn, decoder, [bytes]),
    };
  });

  lazy.property(encodingGroup, G, 'TextEncoder', 5);
  lazy.property(encodingGroup, G, 'TextDecoder', 5);
  lazy.property(domGroup, G, 'DOMException', 5);
  hidden(G, 'atob', atob);
  shared.atob = atob;
  hidden(G, 'btoa', btoa);
  hidden(G, 'structuredClone', structuredClone);
  shared.collectCloneProtos = () => { protoGroup = lazy.group(collectIntrinsicProtos()); };
  shared.addCloneProto = addCloneProto;
  shared.interfaceObject = interfaceObject;
  shared.makeDOMException = makeDOMException;
  shared.isDOMException = isDOMException;
  shared.encodingGroup = encodingGroup;
})
