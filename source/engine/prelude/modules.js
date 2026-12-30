// The CLI host's modules: goccia:* and the other host specifiers, as the preludes register them in
// shared.hostModules (key -> a function returning the module's exports object, or its JavaScript source text).
// Goccia.Modules asks Goccia.HostAPI's hook, which calls shared.loadHostModule(key, filePath): undefined for no host
// module, the source text, or the export names and values interleaved. Called first, with the global object, the
// host's natives (n) and the preludes' shared internals; gives the other preludes Web IDL's conversions of a string
// argument, of a sequence and of a dictionary (shared.toDOMString, toUSVString, sequenceOf and dictionary), and the
// check that an array's iteration and another built-in's are still the built-in ones (shared.iterationIntact).
(function (G, n, shared) {
  'use strict';
  // what the functions below call, captured before any script runs: a module imported after a script changed a
  // prototype method or a global loads as it would have before
  const { TypeError, SyntaxError, Uint8Array } = G;
  const ObjectKeys = Object.keys, ObjectFreeze = Object.freeze, ObjectHasOwn = Object.hasOwn;
  const ArrayIsArray = Array.isArray, JSONParse = JSON.parse, MathMax = Math.max;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeLastIndexOf = uncurryThis(String.prototype.lastIndexOf), StringPrototypeIndexOf = uncurryThis(String.prototype.indexOf);
  const StringPrototypeSlice = uncurryThis(String.prototype.slice), StringPrototypeToLowerCase = uncurryThis(String.prototype.toLowerCase);
  const StringPrototypeStartsWith = uncurryThis(String.prototype.startsWith), StringPrototypeIncludes = uncurryThis(String.prototype.includes);
  const StringPrototypeSplit = uncurryThis(String.prototype.split), StringPrototypeCharCodeAt = uncurryThis(String.prototype.charCodeAt);
  const StringPrototypeIsWellFormed = uncurryThis(String.prototype.isWellFormed);
  const ArrayPrototypeJoin = uncurryThis(Array.prototype.join), ArrayPrototypePop = uncurryThis(Array.prototype.pop);
  // RegExp.prototype.exec that leaves RegExp.$1, lastMatch and the others as the script's last match set them (#2649)
  const RegExpPrototypeExec = n.regexpExec;
  const taBuffer = uncurryThis(Object.getOwnPropertyDescriptor(Object.getPrototypeOf(Uint8Array.prototype), 'buffer').get);
  const transferToImmutable = uncurryThis(ArrayBuffer.prototype.transferToImmutable);
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { CreateDataPropertyOrThrow(list, list.length, v); };
  // whether proto is on o's prototype chain (instanceof would call a Symbol.hasInstance a script defined)
  const getPrototypeOf = Object.getPrototypeOf;
  const inherits = (o, proto) => { if (o === null || typeof o !== 'object') return false; for (let p = getPrototypeOf(o); p !== null; p = getPrototypeOf(p)) if (p === proto) return true; return false; };
  // ---------------- Web IDL conversions ----------------
  // What every web prelude converts an argument with, given to them on shared: this prelude runs first in the full and
  // in the bare profile, before console.js, url.js, web.js, events.js and fetch.js. Built from what is captured here,
  // so a script that replaces String, String.prototype.toWellFormed or a Symbol's methods does not reach them.
  const StringCtor = String, StringPrototypeToWellFormed = uncurryThis(String.prototype.toWellFormed), ReflectApply = Reflect.apply;
  const getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor, MathTrunc = Math.trunc;
  const ArrayPrototype = Array.prototype, ObjectPrototype = Object.prototype, SymIterator = Symbol.iterator;
  const ArrayValues = ArrayPrototype[SymIterator], ArrayIteratorProto = getPrototypeOf([][SymIterator]());
  const ArrayIteratorNext = ArrayIteratorProto.next;
  // Web IDL DOMString: ToString, which throws a TypeError for a Symbol, and for an object whose ToPrimitive gives one
  // (a wrapped Symbol); a string comes back as it is. what, when given, opens the message ("construct 'TextDecoder'").
  // A caller on a hot path may test typeof v === 'string' itself and call this only for the rest, which saves the call
  const toDOMString = (v, what) => {
    if (typeof v === 'string') return v;
    if (typeof v === 'symbol')
      throw new TypeError(what === undefined ? 'Cannot convert a Symbol value to a string' : `Failed to ${what}: Cannot convert a Symbol value to a string.`);
    return StringCtor(v);
  };
  // Web IDL USVString: the DOMString with each lone surrogate replaced by U+FFFD
  const toUSVString = (v) => StringPrototypeToWellFormed(typeof v === 'string' ? v : toDOMString(v));
  // (IsCallable: typeof says "function", or "undefined" for a callable [[IsHTMLDDA]] object, B.3.6)
  const isCallable = (f) => typeof f === 'function' || (typeof f === 'undefined' && f !== undefined);
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');
  // whether an array's iteration is still the built-in one (Array.prototype's @@iterator and %ArrayIteratorPrototype%'s
  // next hold the originals) and, when o is given, o's own k holds v. Each is read as a descriptor, so no getter a
  // script put there runs, and a descriptor's value only once Object.prototype has no value property: an accessor's
  // descriptor has no value of its own, so its value is then undefined rather than one a script put on Object.prototype
  const iterationIntact = (o, k, v) => {
    if (ObjectHasOwn(ObjectPrototype, 'value')) return false;
    const d = getOwnPropertyDescriptor(ArrayIteratorProto, 'next');
    if (d === undefined || d.value !== ArrayIteratorNext) return false;
    const m = getOwnPropertyDescriptor(ArrayPrototype, SymIterator);
    if (m === undefined || m.value !== ArrayValues) return false;
    if (o === undefined) return true;
    const e = getOwnPropertyDescriptor(o, k);
    return e !== undefined && e.value === v;
  };
  // Web IDL "create a sequence from an iterable": the iterator made with method (the @@iterator the caller read once),
  // its next read once, and each value converted as it arrives; a conversion that throws ends it without closing the
  // iterator. what names the call in the messages ("construct 'Headers'"). When method is the built-in values, the
  // iterable an array, and the next read from its iterator the built-in one, the array is read by index instead: the
  // same reads of its length and elements, in the same order, without a call and a result object for each element.
  // The read of next is the standard's own, so a getter a script put there runs once, as it would anyway. One case
  // differs: such a getter sees the iterator as this and may move it, or keep it and move it later, while still giving
  // the built-in next; the index loop then starts at 0 and does not see the move. Telling that case apart needs a
  // descriptor read for every sequence, which made a URLSearchParams of four pairs slower than before this shortcut
  const sequenceOf = (iterable, method, convert, what) => {
    const items = [];
    const it = ReflectApply(method, iterable, []);
    if (!isObject(it)) throw new TypeError(`Failed to ${what}: the iterator is not an object`);
    const next = it.next;
    // (IsArray last: it throws for a revoked Proxy, as the built-in next's read of the length would)
    if (next === ArrayIteratorNext && method === ArrayValues && ArrayIsArray(iterable)) {
      // %ArrayIteratorPrototype%.next reads the length (LengthOfArrayLike) before each element
      for (let i = 0; ; i++) {
        const len = MathTrunc(+iterable.length);
        if (!(i < len)) return items;
        append(items, convert(iterable[i]));
      }
    }
    for (;;) {
      if (!isCallable(next)) throw new TypeError(`Failed to ${what}: iterator.next is not a function`);
      const r = ReflectApply(next, it, []);
      if (!isObject(r)) throw new TypeError(`Failed to ${what}: the iterator result is not an object`);
      if (r.done) return items;
      append(items, convert(r.value));
    }
  };
  // Web IDL dictionary conversion: dictionary(name, layers...) takes the members of a dictionary and of those it
  // inherits from, one object per dictionary and the least derived first, each member's value its conversion
  // (convert(value, what)) or null for an `any` member, and returns the conversion of a value to that dictionary:
  // convert(v, what). Undefined and null are the empty dictionary and any other value that is not an object a TypeError.
  // Each member is then read once and converted before the next is read: the inherited dictionaries' members first,
  // each dictionary's in lexicographic order of their names (code units), as Web IDL orders them. The result has no
  // prototype and holds the members whose value is not undefined; defaults are the caller's. what opens the messages
  // ("construct 'Response'")
  const dictionary = (name, ...layers) => {
    const names = [], converts = [];
    for (let l = 0; l < layers.length; l++) {
      const keys = ObjectKeys(layers[l]), from = names.length;
      // (an insertion sort into place: the members are few, and a script cannot reach it)
      for (let i = 0; i < keys.length; i++) {
        let j = names.length;
        append(names, keys[i]);
        append(converts, layers[l][keys[i]]);
        for (; j > from && names[j - 1] > keys[i]; j--) {
          names[j] = names[j - 1];
          converts[j] = converts[j - 1];
        }
        names[j] = keys[i];
        converts[j] = layers[l][keys[i]];
      }
    }
    const count = names.length;
    return (v, what) => {
      const r = { __proto__: null };
      if (v === undefined || v === null) return r;
      if (!isObject(v)) throw new TypeError(`Failed to ${what}: The provided value is not of type '${name}'.`);
      for (let i = 0; i < count; i++) {
        const k = names[i], x = v[k];
        if (x !== undefined) {
          const c = converts[i];
          r[k] = c === null ? x : c(x, what);
        }
      }
      return r;
    };
  };
  shared.toDOMString = toDOMString;
  shared.toUSVString = toUSVString;
  shared.sequenceOf = sequenceOf;
  shared.dictionary = dictionary;
  shared.iterationIntact = iterationIntact;

  const registry = Object.create(null);
  shared.hostModules = registry;
  // the data and text files a module may import, by extension: each a function from the file's text (and path) to
  // the value the file holds. An object (not an array) exports its properties by name; anything else is the
  // default export. A format may instead return the export names and values itself, interleaved, as an array
  // tagged with shared.EXPORT_LIST.
  const formats = Object.create(null);
  shared.dataFormats = formats;
  // import.meta of a module (its record's id) at path: url (a file: URL, or a virtual module's address) and
  // resolve(specifier), as GocciaScript has them
  shared.initImportMeta = (meta, path, module) => {
    meta.url = n.fileURL(path);
    meta.resolve = { resolve(...args) { return n.metaResolve(path, args.length, args.length > 0 ? args[0] : undefined, module); } }.resolve;
  };
  const EXPORT_LIST = Symbol('export list');
  shared.EXPORT_LIST = EXPORT_LIST;
  // a path's last separator: a slash, or on Windows a backslash
  const lastSlash = (path) => MathMax(StringPrototypeLastIndexOf(path, '/'), StringPrototypeLastIndexOf(path, '\\'));
  const extensionOf = (path) => {
    const slash = lastSlash(path), dot = StringPrototypeLastIndexOf(path, '.');
    return dot > slash ? StringPrototypeToLowerCase(StringPrototypeSlice(path, dot)) : '';
  };
  // looked up by any extension a format exists for: no prototype, so an extension it lacks finds nothing a script
  // put on Object.prototype
  const FORMAT_NAMES = { __proto__: null, '.json': 'JSON', '.json5': 'JSON5', '.jsonc': 'JSON5', '.jsonl': 'JSONL', '.csv': 'CSV',
    '.tsv': 'TSV', '.yaml': 'YAML', '.yml': 'YAML', '.toml': 'TOML' };
  let hasFileVirtualModules = false;
  shared.findHostModule = (key) => {
    if (registry[key] !== undefined) return key;
    if (hasFileVirtualModules && n.isAbsolutePath(key)) {
      const fileKey = n.virtualFileKey(key);
      if (registry[fileKey] !== undefined) return fileKey;
    }
    return undefined;
  };
  shared.loadHostModule = (key, filePath) => {
    const make = filePath === '' ? registry[key] : undefined;
    let exports;
    if (make !== undefined) {
      exports = make();
      if (ArrayIsArray(exports) && exports[EXPORT_LIST] === true) return exports;
    } else {
      if (filePath === '') return undefined;
      const extension = extensionOf(key);
      const format = n.isAbsolutePath(filePath) ? formats[extension] : undefined;
      if (format === undefined) return undefined;
      const text = n.readText(key, filePath);
      if (text === undefined) return undefined;
      // a parse failure names the specifier the module was imported by, not the host path
      const specifier = n.specifierOf(key);
      let value;
      try {
        value = format(text, key, specifier, filePath);
      } catch (e) {
        const kind = FORMAT_NAMES[extension];
        if (kind !== undefined && inherits(e, SyntaxError.prototype))
          throw new SyntaxError(`Failed to parse ${kind} module "${specifier}": ${e.message}`);
        throw e;
      }
      if (ArrayIsArray(value) && value[EXPORT_LIST] === true) return value;
      if (value !== null && typeof value === 'object' && !ArrayIsArray(value)) exports = value;
      else return ['default', value];
    }
    if (typeof exports === 'string') return exports;
    const out = [];
    const keys = ObjectKeys(exports);
    for (let i = 0; i < keys.length; i++) { append(out, keys[i]); append(out, exports[keys[i]]); }
    return out;
  };
  const exportList = (pairs) => { pairs[EXPORT_LIST] = true; return pairs; };
  shared.exportList = exportList;

  // JSON (without a type attribute: its top-level object's properties) and text assets (content, default and
  // frozen metadata)
  // a JSON module, with or without type: 'json': its top-level object's properties, and default the value (unless
  // the object has a default property of its own, which is then the default export)
  shared.jsonExports = (value) => {
    const out = [];
    let ownDefault = false;
    if (value !== null && typeof value === 'object' && !ArrayIsArray(value))
      { const keys = ObjectKeys(value); for (let i = 0; i < keys.length; i++) { const k = keys[i]; append(out, k); append(out, value[k]); if (k === 'default') ownDefault = true; } }
    if (!ownDefault) { append(out, 'default'); append(out, value); }
    return exportList(out);
  };
  formats['.json'] = (text) => shared.jsonExports(JSONParse(text));
  // a text asset's line breaks as LF (a CRLF or a lone CR), as GocciaScript normalizes them: a checkout on
  // Windows writes CRLF
  const toLF = (text) => {
    if (StringPrototypeIndexOf(text, '\r') < 0) return text;
    let out = '';
    for (let i = 0; i < text.length; i++) {
      const c = text[i];
      if (c !== '\r') out += c;
      else {
        out += '\n';
        if (i + 1 < text.length && text[i + 1] === '\n') i++;
      }
    }
    return out;
  };
  const textAsset = (raw, path, _specifier, readPath) => {
    const text = toLF(raw);
    const slash = lastSlash(path);
    const fileName = StringPrototypeSlice(path, slash + 1);
    const metadata = ObjectFreeze({ kind: 'text', path, fileName, extension: extensionOf(path),
      byteLength: n.fileSize(readPath) });
    return exportList(['content', text, 'default', text, 'metadata', metadata]);
  };
  formats['.txt'] = textAsset;
  formats['.md'] = textAsset;

  // ---------------- virtual modules (docs/virtual-modules.md) ----------------
  // a host's module map: { address: { type?, content } }, type javascript (default) or typescript (source), json
  // (any value, exported as a JSON module is), text (the default export) or bytes (base64, an immutable
  // Uint8Array as the default export). A relative address names a file next to base (the directory of the config
  // or manifest that declares it); a definition may replace an earlier virtual one, but not a host module.
  const virtualKeys = Object.create(null);
  const isRelative = (a) => StringPrototypeStartsWith(a, './') || StringPrototypeStartsWith(a, '../');
  const joinPath = (dir, rel) => {
    // a segment with a NUL or an unpaired surrogate names no file, and folding a '..' after it would name the file
    // after it: each '..' that follows such a segment is kept, so the address shadows no file (ADR 0372)
    const malformed = StringPrototypeIncludes(rel, '\0') || !StringPrototypeIsWellFormed(rel);
    // a Windows directory (C:\dir, \\server\share): joined as the host's resolver spells the paths it resolves,
    // so that an import of the file meets this key
    if (!malformed && (StringPrototypeIncludes(dir, '\\') || RegExpPrototypeExec(/^[A-Za-z]:/, dir) !== null)) {
      const expanded = n.expandPath(dir, rel);
      if (expanded !== '') return expanded;
    }
    const parts = StringPrototypeSplit(dir, '/'), segs = StringPrototypeSplit(rel, '/');
    let afterMalformed = false;
    for (let i = 0; i < segs.length; i++) {
      const seg = segs[i];
      if (seg === '..' && !afterMalformed) ArrayPrototypePop(parts);
      else if (seg !== '.' && seg !== '') {
        append(parts, seg);
        if (StringPrototypeIncludes(seg, '\0') || !StringPrototypeIsWellFormed(seg)) afterMalformed = true;
      }
    }
    return ArrayPrototypeJoin(parts, '/') || '/';
  };
  const decodeBase64 = (text, address) => {
    let binary;
    try {
      binary = shared.atob(text);
    } catch {
      throw new TypeError(`Virtual module "${address}" has invalid base64 content`);
    }
    const bytes = new Uint8Array(binary.length);
    for (let i = 0; i < binary.length; i++) bytes[i] = StringPrototypeCharCodeAt(binary, i);
    return new Uint8Array(transferToImmutable(taBuffer(bytes)));
  };
  shared.defineVirtualModules = (map, base) => {
    if (map === null || typeof map !== 'object' || ArrayIsArray(map))
      throw new TypeError('A virtual module map must be an object of module definitions');
    const addresses = ObjectKeys(map);
    for (let i = 0; i < addresses.length; i++) {
      const address = addresses[i], descriptor = map[address];
      if (descriptor === null || typeof descriptor !== 'object' || ArrayIsArray(descriptor) ||
          !ObjectHasOwn(descriptor, 'content'))
        throw new TypeError(`Virtual module "${address}" must be an object with content`);
      // the descriptor's own type, as its content is: a type a script of an earlier run put on Object.prototype is
      // not this module's
      const ownType = ObjectHasOwn(descriptor, 'type') ? descriptor.type : undefined;
      const type = ownType === undefined ? 'javascript' : ownType;
      const content = descriptor.content;
      const path = isRelative(address) && base ? joinPath(base, address) : address;
      const isFile = n.isAbsolutePath(path);
      const key = isFile ? n.virtualFileKey(path) : path;
      if (n.moduleLoaded(key))
        throw new TypeError(`Virtual module "${key}" cannot be replaced after it has been loaded.`);
      const isNative = n.nativeModuleRegistered(key);
      if (isNative || (registry[key] !== undefined && virtualKeys[key] === undefined)) {
        const owner = !isNative && StringPrototypeStartsWith(key, 'goccia:') ? 'runtime' : 'host';
        throw new TypeError(`Virtual module "${address}" conflicts with a registered ${owner} module.`);
      }
      let make;
      switch (type) {
        case 'javascript':
        case 'typescript':
          if (typeof content !== 'string')
            throw new TypeError(`Virtual module "${address}" of type ${type} must have string content`);
          make = () => content;
          break;
        case 'json':
          make = () => shared.jsonExports(content);
          break;
        case 'text':
          if (typeof content !== 'string')
            throw new TypeError(`Virtual module "${address}" of type text must have string content`);
          make = () => exportList(['default', content]);
          break;
        case 'bytes': {
          if (typeof content !== 'string')
            throw new TypeError(`Virtual module "${address}" of type bytes must have base64 string content`);
          const bytes = decodeBase64(content, address);
          make = () => exportList(['default', bytes]);
          break;
        }
        default:
          // a primitive is named as it is; an object, a function or a symbol is not converted, which would run a
          // toString, a join or a Symbol.toPrimitive a script of an earlier run put on a prototype
          if ((type !== null && (typeof type === 'object' || typeof type === 'function')) || typeof type === 'symbol')
            throw new TypeError(`Virtual module "${address}" has a type that is not a string`);
          throw new TypeError(`Virtual module "${address}" has an unknown type "${type}"`);
      }
      registry[key] = make;
      virtualKeys[key] = true;
      if (isFile) hasFileVirtualModules = true;
    }
  };
})
