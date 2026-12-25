// console for the CLI host: every method writes one line through n.writeLine with the method's name, which picks the
// stream (warn, error, info and debug behind a "Warning: ", "Error: ", "Info: " or "Debug: " prefix), indented two
// spaces per open group. Values render in util.inspect's shapes to the depth n.inspectDepth() gives (5 unless
// --inspect-depth sets it): strings quoted when nested, -0 kept, functions, classes and errors in brackets, a cycle as
// [Circular *N]; printing calls no getter and no Proxy trap of the value (see render). Called
// once per realm with the global object, the host's natives (n) and the preludes' shared internals; replaces the
// conformance host's console and sets shared.inspect.
(function (G, n, shared) {
  'use strict';
  const getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  const getPrototypeOf = Object.getPrototypeOf;
  const apply = Reflect.apply;
  const isArray = Array.isArray;
  const defineProperty = Object.defineProperty, ObjectKeys = Object.keys, ObjectIs = Object.is;
  const hidden = (o, k, v) => defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true });
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not change how console renders
  const StringCtor = String, MathRound = Math.round, ErrorIsError = Error.isError, SymbolToStringTag = Symbol.toStringTag;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeSplit = uncurryThis(String.prototype.split), StringPrototypeIncludes = uncurryThis(String.prototype.includes);
  const StringPrototypeStartsWith = uncurryThis(String.prototype.startsWith), StringPrototypeRepeat = uncurryThis(String.prototype.repeat);
  const ArrayPrototypeJoin = uncurryThis(Array.prototype.join), ArrayPrototypeIncludes = uncurryThis(Array.prototype.includes);
  const ObjectPrototypeHasOwnProperty = uncurryThis(Object.prototype.hasOwnProperty);
  const ObjectPrototypePropertyIsEnumerable = uncurryThis(Object.prototype.propertyIsEnumerable);
  const StringPrototypeCharCodeAt = uncurryThis(String.prototype.charCodeAt);
  const getOwnPropertySymbols = Object.getOwnPropertySymbols;
  const MapPrototypeGet = uncurryThis(Map.prototype.get), MapPrototypeSet = uncurryThis(Map.prototype.set);
  const MapPrototypeHas = uncurryThis(Map.prototype.has), MapPrototypeDelete = uncurryThis(Map.prototype.delete);
  const MapCtor = Map, MapPrototypeSize = uncurryThis(getOwnPropertyDescriptor(Map.prototype, 'size').get);
  const StringPrototypeSlice = uncurryThis(String.prototype.slice);
  // what a Date, a RegExp or a boxed primitive holds, each read from its internal slot by a built-in
  const DatePrototypeGetTime = uncurryThis(Date.prototype.getTime), DatePrototypeToISOString = uncurryThis(Date.prototype.toISOString);
  const regexpSource = uncurryThis(getOwnPropertyDescriptor(RegExp.prototype, 'source').get);
  const NumberPrototypeValueOf = uncurryThis(Number.prototype.valueOf), StringPrototypeValueOf = uncurryThis(String.prototype.valueOf);
  const NumberPrototype = Number.prototype, StringPrototype = String.prototype, BooleanPrototype = Boolean.prototype;
  const BooleanPrototypeValueOf = uncurryThis(Boolean.prototype.valueOf), BigIntPrototypeValueOf = uncurryThis(BigInt.prototype.valueOf);
  const SymbolPrototypeValueOf = uncurryThis(Symbol.prototype.valueOf);
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  // a new list of f applied to each element (Array.prototype.map would look up the constructor and Symbol.species)
  const mapList = (list, f) => { const r = []; for (let i = 0; i < list.length; i++) append(r, f(list[i])); return r; };
  // each flag a RegExp can have, in the order RegExp.prototype.flags writes them, with its built-in getter
  const REGEXP_FLAGS = [];
  for (const [name, flag] of [['hasIndices', 'd'], ['global', 'g'], ['ignoreCase', 'i'], ['multiline', 'm'], ['dotAll', 's'],
    ['unicode', 'u'], ['unicodeSets', 'v'], ['sticky', 'y']]) {
    const d = getOwnPropertyDescriptor(RegExp.prototype, name);
    if (d !== undefined && d.get !== undefined) append(REGEXP_FLAGS, [uncurryThis(d.get), flag]);
  }
  // the inspection depth, read from the host when a value's rendering starts (formatArgs sets its own for %s and %o)
  let DEPTH = 5;
  // whether the printing in progress is %o's, which util.inspect does with showHidden and showProxy: every own key,
  // each that is not enumerable in brackets ([length]: 1), and a proxy as Proxy [ target, handler ]
  let HIDDEN = false;
  // the display-form printing in progress: whether an error in it also lists a string name or message that is an
  // own enumerable property (displayFull), how many of those it left to the heading, and its namer: undefined, or a
  // function its caller passes that returns the text of an object the caller prints in a form of its own (the test
  // library's asymmetric matchers) and undefined for any other; it is called with the object, the depth the object is
  // printed at and the depth printing stops at, so the text keeps within the limits a value has there. Each printing
  // has its own, put back when it ends, because the namer prints a matcher's sample with a printing of its own
  let SHOWING = { own: false, hidden: 0, named: undefined };
  const brand = (fn) => (v) => { try { apply(fn, v, []); return true; } catch { return false; } };
  const isMap = brand(getOwnPropertyDescriptor(Map.prototype, 'size').get);
  const isSet = brand(getOwnPropertyDescriptor(Set.prototype, 'size').get);
  const Uint8ArrayCtor = Uint8Array;
  const TypedArrayProto = getPrototypeOf(Uint8Array.prototype);
  const typedArrayTag = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, SymbolToStringTag).get);
  const typedArrayLength = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, 'length').get);
  const typedArrayByteLength = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, 'byteLength').get);
  const typedArrayByteOffset = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, 'byteOffset').get);
  const typedArrayBuffer = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, 'buffer').get);
  const abByteLengthGetter = getOwnPropertyDescriptor(ArrayBuffer.prototype, 'byteLength').get;
  const abByteLength = uncurryThis(abByteLengthGetter);
  const abDetached = uncurryThis(getOwnPropertyDescriptor(ArrayBuffer.prototype, 'detached').get);
  const isArrayBuffer = brand(abByteLengthGetter);
  const sabByteLengthGetter = typeof SharedArrayBuffer === 'function'
    ? getOwnPropertyDescriptor(SharedArrayBuffer.prototype, 'byteLength').get
    : undefined;
  const sabByteLength = sabByteLengthGetter !== undefined ? uncurryThis(sabByteLengthGetter) : undefined;
  const isSharedArrayBuffer = sabByteLengthGetter !== undefined ? brand(sabByteLengthGetter) : () => false;
  const dvBufferGetter = getOwnPropertyDescriptor(DataView.prototype, 'buffer').get;
  const dvBuffer = uncurryThis(dvBufferGetter);
  const dvByteLength = uncurryThis(getOwnPropertyDescriptor(DataView.prototype, 'byteLength').get);
  const dvByteOffset = uncurryThis(getOwnPropertyDescriptor(DataView.prototype, 'byteOffset').get);
  const isDataView = brand(dvBufferGetter);
  const MAX_BINARY_ITEMS = 100;
  const HEX = '0123456789abcdef', HEX_UPPER = '0123456789ABCDEF';
  const mapForEach = Map.prototype.forEach, setForEach = Set.prototype.forEach;
  const fnToString = Function.prototype.toString;
  const symToString = Symbol.prototype.toString;
  // what the format specifiers use (formatArgs)
  const StringPrototypeIndexOf = uncurryThis(String.prototype.indexOf), getOwnPropertyNames = Object.getOwnPropertyNames;
  const NumberCtor = Number, NumberParseInt = Number.parseInt, NumberParseFloat = Number.parseFloat;
  const SymbolToPrimitive = Symbol.toPrimitive, DatePrototypeToString = uncurryThis(Date.prototype.toString);

  function join(prefix, open, close, entries, multi) {
    let s = prefix !== '' ? prefix + ' ' : '';
    s += open;
    if (multi) {
      for (let i = 0; i < entries.length; i++) s += (i > 0 ? ',' : '') + '\n  ' + ArrayPrototypeJoin(StringPrototypeSplit(entries[i], '\n'), '\n  ');
      s += '\n';
    } else {
      for (let i = 0; i < entries.length; i++) s += (i > 0 ? ', ' : ' ') + entries[i];
      s += ' ';
    }
    return s + close;
  }
  const quote = (s) => (!StringPrototypeIncludes(s, "'") ? "'" + s + "'" : !StringPrototypeIncludes(s, '"') ? '"' + s + '"' : '`' + s + '`');

  // Printing runs no script code: no getter, setter or Proxy trap of the value printed is called, in either form. A
  // proxy prints as its innermost target (n.inspectTarget), a revoked one as <Revoked Proxy>; an own accessor prints
  // as Node prints it ([Getter], [Setter] or [Getter/Setter]); a property is read from its descriptor when the object
  // may have an accessor (ownKeyKinds says so), and plainly otherwise, which reads a data property without running code

  // what ownKeyKinds tells (n.ownKeyKinds): which own keys an object has beyond its elements, told without listing
  // them, so an object or a list without such keys costs no list: NAMED_KEYS when it has an enumerable string key that
  // is not an index, SYMBOL_KEYS when it may have a symbol key, PROXY_KEYS for a proxy, ACCESSORS when an own property
  // may be an accessor, INDEX_KEYS when its shape holds an enumerable index (a String object's past its characters),
  // QUOTED_KEYS when a key util.inspect quotes may be there (any object but a plain one without elements whose keys
  // are all ASCII identifiers other than __proto__); and from SLOT_SHIFT up the internal slot it has (its prototype does not count), so an object without one of the
  // built-in kinds below is printed without trying each kind's brand
  const ownKeyKinds = n.ownKeyKinds, NAMED_KEYS = 1, SYMBOL_KEYS = 2, PROXY_KEYS = 4, ACCESSORS = 8, INDEX_KEYS = 16;
  const QUOTED_KEYS = 32, SLOT_SHIFT = 6;
  // (ownKeyKinds(v, KIND_ONLY) leaves the key bits out, at a cost that does not grow with v's keys)
  const KIND_ONLY = true;
  const SLOT_DATE = 1, SLOT_REGEXP = 2, SLOT_NUMBER = 3, SLOT_STRING = 4, SLOT_BOOLEAN = 5, SLOT_BIGINT = 6,
    SLOT_SYMBOL = 7, SLOT_MODULE_NAMESPACE = 8, SLOT_ARGUMENTS = 9, SLOT_MAP_OR_SET = 10, SLOT_BINARY = 11;
  const inspectTarget = n.inspectTarget, denseLength = n.denseLength, ReflectOwnKeys = Reflect.ownKeys;

  // the characters util.inspect escapes in a string it quotes (strEscape): a control character, the quote it uses
  // (quoteCode, or none), a backslash and half of a surrogate pair, the rest as they are
  const ESCAPED = { __proto__: null, 8: '\\b', 9: '\\t', 10: '\\n', 12: '\\f', 13: '\\r', 39: "\\'", 92: '\\\\' };
  const isLead = (c) => c >= 0xd800 && c <= 0xdbff, isTrail = (c) => c >= 0xdc00 && c <= 0xdfff;
  const plainChar = (c, quoteCode) => c >= 32 && c !== quoteCode && c !== 92 && (c < 127 || c > 159) && (c < 0xd800 || c > 0xdfff);
  function escapeChars(text, quoteCode) {
    let i = 0;
    while (i < text.length && plainChar(StringPrototypeCharCodeAt(text, i), quoteCode)) i++;
    if (i === text.length) return text;
    let out = StringPrototypeSlice(text, 0, i);
    for (; i < text.length; i++) {
      const c = StringPrototypeCharCodeAt(text, i);
      if (isLead(c) && i + 1 < text.length && isTrail(StringPrototypeCharCodeAt(text, i + 1))) {
        out += text[i] + text[i + 1];
        i++;
        continue;
      }
      if (plainChar(c, quoteCode)) {
        out += text[i];
        continue;
      }
      const e = c === 39 && quoteCode !== 39 ? "'" : ESCAPED[c];
      out += e !== undefined ? e : c > 0xff
        ? '\\u' + HEX[c >> 12] + HEX[(c >> 8) & 15] + HEX[(c >> 4) & 15] + HEX[c & 15]
        : '\\x' + HEX_UPPER[c >> 4] + HEX_UPPER[c & 15];
    }
    return out;
  }
  // a string in quotes as util.inspect writes it: single quotes, or double quotes or backticks when the string holds
  // a single quote and that spares escaping it
  function strEscape(s) {
    if (StringPrototypeIncludes(s, "'")) {
      if (!StringPrototypeIncludes(s, '"')) return '"' + escapeChars(s, -1) + '"';
      if (!StringPrototypeIncludes(s, '`') && !StringPrototypeIncludes(s, '${')) return '`' + escapeChars(s, -1) + '`';
    }
    return "'" + escapeChars(s, 39) + "'";
  }
  // a symbol key's label in the console form, as Node writes it: Symbol(description), escaped as strEscape escapes a
  // string in single quotes, so the label stays on its line
  const symbolLabel = (sym) => escapeChars(apply(symToString, sym, []), 39);
  // a string key's label in the console form, as Node writes it: an identifier of ASCII letters, digits and
  // underscores as it is, an own __proto__ as ['__proto__'], any other in quotes
  function keyLabel(k) {
    if (k === '__proto__') return "['__proto__']";
    if (k.length === 0) return "''";
    for (let i = 0; i < k.length; i++) {
      const c = StringPrototypeCharCodeAt(k, i);
      if (!((c >= 97 && c <= 122) || (c >= 65 && c <= 90) || c === 95 || (i > 0 && c >= 48 && c <= 57))) return strEscape(k);
    }
    return k;
  }
  // an accessor's text, as Node prints one it does not call
  const accessorText = (d) => (d.get !== undefined ? (d.set !== undefined ? '[Getter/Setter]' : '[Getter]')
    : d.set !== undefined ? '[Setter]' : 'undefined');
  const isData = (d) => ObjectPrototypeHasOwnProperty(d, 'value');
  // a data descriptor of undefined, for a property no object has
  const NO_VALUE = { __proto__: null, value: undefined };
  // the text of o's own property k one level down: a data property's value rendered, an accessor's text; a module
  // namespace's binding that is not initialized yet reads <uninitialized>, as in Node
  function valueText(o, k, depth, consoleForm, kinds) {
    if ((kinds & ACCESSORS) !== 0) {
      const d = getOwnPropertyDescriptor(o, k);
      if (d !== undefined && !isData(d)) return { text: accessorText(d), multi: false };
      return render(d !== undefined ? d.value : undefined, true, depth + 1, consoleForm);
    }
    if ((kinds >> SLOT_SHIFT) === SLOT_MODULE_NAMESPACE) {
      let v;
      try { v = o[k]; } catch { return { text: '<uninitialized>', multi: false }; }
      return render(v, true, depth + 1, consoleForm);
    }
    return render(o[k], true, depth + 1, consoleForm);
  }
  // the descriptor of k found on o or its prototype chain, without calling code: undefined when no object on the
  // chain has it, and BLOCKED when a proxy or a module namespace (whose bindings can throw) ends the walk
  const BLOCKED = { __proto__: null };
  function chainLookup(o, k) {
    while (o !== null) {
      const kinds = ownKeyKinds(o, KIND_ONLY);
      if ((kinds & PROXY_KEYS) !== 0 || (kinds >> SLOT_SHIFT) === SLOT_MODULE_NAMESPACE) return BLOCKED;
      const d = getOwnPropertyDescriptor(o, k);
      if (d !== undefined) return d;
      o = getPrototypeOf(o);
    }
    return undefined;
  }
  // (chainLookup, with a walk a proxy or a module namespace ends taken as finding none)
  const chainDescriptor = (o, k) => { const d = chainLookup(o, k); return d === BLOCKED ? undefined : d; };
  // the value of a data property k on o or its prototype chain, undefined for an accessor or none (chainDescriptor)
  const chainData = (o, k) => { const d = chainDescriptor(o, k); return d !== undefined && isData(d) ? d.value : undefined; };
  // an object's own enumerable symbol keys, in the order they were made
  function enumerableSymbols(o) {
    const all = getOwnPropertySymbols(o), syms = [];
    for (let i = 0; i < all.length; i++) if (ObjectPrototypePropertyIsEnumerable(o, all[i])) append(syms, all[i]);
    return syms;
  }
  // an object's own enumerable symbol keys (syms) after its string keys (out): the console form labels them as Node
  // does (Symbol(s): 1), the display form as Vitest does ([Symbol(s)]: 1)
  function symbolEntries(o, syms, out, depth, consoleForm, kinds) {
    let multi = false;
    for (let i = 0; i < syms.length; i++) {
      const r = valueText(o, syms[i], depth, consoleForm, kinds);
      multi = multi || r.multi;
      append(out, (consoleForm ? symbolLabel(syms[i]) : '[' + apply(symToString, syms[i], []) + ']') + ': ' + r.text);
    }
    return multi;
  }
  // { entries, multi }: the own enumerable string keys after the first skipFirst of them (a String object's indices)
  // and those not in skip, then the symbol keys in the console form, and in the display form when symbols says so.
  // A module namespace's keys come from its own list, since telling a binding's enumerability reads it
  function properties(o, depth, consoleForm, skip, symbols, kinds, skipFirst) {
    if (HIDDEN) {
      const out = [];
      return { entries: out, multi: hiddenEntries(o, getOwnPropertyNames(o), skipFirst, skip, depth, out) };
    }
    const out = [];
    let multi = false;
    const namespace = (kinds >> SLOT_SHIFT) === SLOT_MODULE_NAMESPACE;
    const keys = namespace ? namespaceKeys(o) : ObjectKeys(o);
    // (an object without an accessor is read plainly, which reads a data property without running code)
    const plain = !namespace && (kinds & ACCESSORS) === 0;
    // (and a key util.inspect quotes is labelled only when one may be there)
    const labelled = consoleForm && (namespace || (kinds & QUOTED_KEYS) !== 0);
    for (let i = skipFirst; i < keys.length; i++) {
      const k = keys[i];
      if (skip.length > 0 && ArrayPrototypeIncludes(skip, k)) continue;
      const r = plain ? render(o[k], true, depth + 1, consoleForm) : valueText(o, k, depth, consoleForm, kinds);
      multi = multi || r.multi;
      append(out, (labelled ? keyLabel(k) : k) + ': ' + r.text);
    }
    if ((consoleForm || symbols) && (kinds & SYMBOL_KEYS) !== 0 && (kinds >> SLOT_SHIFT) !== SLOT_MODULE_NAMESPACE) {
      const syms = enumerableSymbols(o);
      if (syms.length > 0) multi = symbolEntries(o, syms, out, depth, consoleForm, kinds) || multi;
    }
    return { entries: out, multi };
  }
  // %o's entries for o's own string keys from the first'th on that are not in skip, then all its own symbols: each read
  // from its descriptor, one that is not enumerable labelled in brackets, as util.inspect's showHidden lists them
  // ([length]: 1); a module namespace's binding that is not initialized yet reads <uninitialized>. Whether one is
  // multi-line
  function hiddenEntries(o, keys, first, skip, depth, out) {
    let multi = false;
    const add = (k, label) => {
      let d;
      try { d = getOwnPropertyDescriptor(o, k); } catch { append(out, label + ': <uninitialized>'); return; }
      const r = isData(d) ? render(d.value, true, depth + 1, true) : { text: accessorText(d), multi: false };
      multi = multi || r.multi;
      append(out, (d.enumerable ? label : '[' + label + ']') + ': ' + r.text);
    };
    for (let i = first; i < keys.length; i++) if (skip.length === 0 || !ArrayPrototypeIncludes(skip, keys[i])) add(keys[i], keyLabel(keys[i]));
    const syms = getOwnPropertySymbols(o);
    for (let i = 0; i < syms.length; i++) add(syms[i], symbolLabel(syms[i]));
    return multi;
  }
  function namespaceKeys(o) {
    const all = ReflectOwnKeys(o), keys = [];
    for (let i = 0; i < all.length; i++) if (typeof all[i] === 'string') append(keys, all[i]);
    return keys;
  }
  // the display form also prints an object's own enumerable symbols, after its string keys and labelled as Vitest
  // labels them, since the test library's equality compares them: a failed toEqual whose sides differ only there
  // would otherwise print alike. As in Vitest's printing, only an object that is not a boxed primitive or a function
  // shows them, nor one whose Object.prototype.toString tag Vitest prints in a form of its own (an array, an error,
  // a typed array, a buffer, a Date, a RegExp, a Promise, a WeakMap or a WeakSet does not). The tag is the one
  // Object.prototype.toString gives, its Symbol.toStringTag read as a data property only (chainDescriptor), so no
  // getter runs for it. Unlike Vitest's printer, which lists only the typed array kinds older than BigInt64Array, no
  // typed array shows them
  const OWN_FORM_TAGS = { __proto__: null };
  const ownFormTags = ['Array', 'Arguments', 'Error', 'Date', 'RegExp', 'Promise', 'WeakMap', 'WeakSet', 'Map', 'Set',
    'Generator', 'DataView', 'ArrayBuffer', 'Int8Array', 'Uint8Array', 'Uint8ClampedArray', 'Int16Array', 'Uint16Array',
    'Int32Array', 'Uint32Array', 'Float32Array', 'Float64Array', 'Function', 'Number', 'String', 'Boolean', 'BigInt',
    'Symbol'];
  for (let i = 0; i < ownFormTags.length; i++) OWN_FORM_TAGS[ownFormTags[i]] = true;
  const BUILTIN_TAGS = { __proto__: null, [SLOT_DATE]: 'Date', [SLOT_REGEXP]: 'RegExp', [SLOT_NUMBER]: 'Number',
    [SLOT_STRING]: 'String', [SLOT_BOOLEAN]: 'Boolean', [SLOT_ARGUMENTS]: 'Arguments' };
  function toStringTag(v, kinds) {
    const tag = chainData(v, SymbolToStringTag);
    if (typeof tag === 'string') return tag;
    const builtin = BUILTIN_TAGS[kinds >> SLOT_SHIFT];
    return builtin !== undefined ? builtin : isArray(v) ? 'Array' : ErrorIsError(v) ? 'Error' : 'Object';
  }
  const boxedSlot = (slot) => slot >= SLOT_NUMBER && slot <= SLOT_SYMBOL;
  const showsSymbols = (v, kinds) => !boxedSlot(kinds >> SLOT_SHIFT) && OWN_FORM_TAGS[toStringTag(v, kinds)] !== true;
  // a function's name: its own name when that is a data property holding a string, else ''
  const ownName = (f) => { const d = getOwnPropertyDescriptor(f, 'name'); return d !== undefined && isData(d) && typeof d.value === 'string' ? d.value : ''; };
  // the first Symbol.toStringTag data property on a function's prototype chain that names a kind of function, or
  // Function
  function functionKind(f) {
    const tag = chainData(f, SymbolToStringTag);
    return tag === 'AsyncFunction' || tag === 'GeneratorFunction' || tag === 'AsyncGeneratorFunction' ? tag : 'Function';
  }
  function functionBase(f) {
    let src = '';
    try { src = apply(fnToString, f, []); } catch {}
    if (StringPrototypeStartsWith(src, 'class')) {
      let name = ownName(f);
      if (name === '') name = '(anonymous)';
      let parent = getPrototypeOf(f);
      if (parent !== null && (ownKeyKinds(parent, KIND_ONLY) & PROXY_KEYS) !== 0) parent = inspectTarget(parent);
      const superName = parent !== null && typeof parent === 'function' ? ownName(parent) : '';
      return '[class ' + name + (superName !== '' ? ' extends ' + superName : '') + ']';
    }
    const kind = functionKind(f), name = ownName(f);
    return name === '' ? '[' + kind + ' (anonymous)]' : '[' + kind + ': ' + name + ']';
  }
  // A function in the display form, as Vitest's failure message prints one: [Function save], [Function] without a
  // name, and AsyncFunction, GeneratorFunction or AsyncGeneratorFunction in place of Function for those kinds; a
  // class reads as a function (Vitest's [Function Foo]). Its own properties are left out, as equality compares a
  // function by identity. The name is an own name that holds a string, and the kind the first Symbol.toStringTag
  // on its prototype chain; neither getter is called. A proxied function prints as its target, and a revoked one as
  // [Function] (render)
  function displayFunction(f) {
    if ((ownKeyKinds(f, KIND_ONLY) & PROXY_KEYS) !== 0) {
      f = inspectTarget(f);
      if (f === null) return '[Function]';
    }
    const name = ownName(f), kind = functionKind(f);
    return name !== '' ? '[' + kind + ' ' + name + ']' : '[' + kind + ']';
  }
  // the value of an error's property from its descriptor d on the prototype chain: a data property's value, and for
  // DOMException.prototype's name or message getter what it would answer, which web.js reads from the exception's
  // internal slot without calling it (shared.domExceptionPart); undefined for any other accessor
  const errorPart = (e, d) => d === undefined ? undefined : isData(d) ? d.value
    : shared.domExceptionPart !== undefined ? shared.domExceptionPart(e, d.get) : undefined;
  // the text of an error's property found on its prototype chain (errorPart), '' when it is not a string
  const errorText = (e, k) => { const v = errorPart(e, chainDescriptor(e, k)); return typeof v === 'string' ? v : ''; };
  // An error in the console form, as Node prints one: its stack, or its name and message when it has none; in
  // brackets when the stack lists no frames; then its own enumerable properties, an own name, message or stack the
  // stack already shows left out, and a cause or an AggregateError's errors that is not enumerable. Each is read as a
  // data property (errorPart), so no getter runs: an accessor cause, or an own accessor errors, prints as one, and an
  // accessor name, message or stack counts as none, DOMException's own name and message aside
  function renderError(e, depth, consoleForm, kinds) {
    let stack = errorText(e, 'stack');
    if (stack === '') {
      const nameValue = errorPart(e, chainDescriptor(e, 'name'));
      const name = nameValue === undefined ? 'Error' : typeof nameValue === 'string' ? nameValue : '';
      const message = errorText(e, 'message');
      stack = name === '' ? message : message === '' ? name : name + ': ' + message;
    }
    if (!StringPrototypeIncludes(stack, '\n    at')) stack = '[' + stack + ']';
    let multi = StringPrototypeIncludes(stack, '\n');
    if (depth >= DEPTH) return { text: stack, multi };
    const skip = [];
    // (%o lists them all, hidden ones in brackets)
    const own = HIDDEN ? [] : ['name', 'message', 'stack'];
    for (let i = 0; i < own.length; i++) {
      const d = getOwnPropertyDescriptor(e, own[i]);
      if (d !== undefined && isData(d) && typeof d.value === 'string' && d.value !== '' && StringPrototypeIncludes(stack, d.value))
        append(skip, own[i]);
    }
    const p = properties(e, depth, consoleForm, skip, false, kinds, 0);
    multi = multi || p.multi;
    const cause = chainDescriptor(e, 'cause');
    if (cause !== undefined && !ObjectPrototypePropertyIsEnumerable(e, 'cause') && !(HIDDEN && ObjectPrototypeHasOwnProperty(e, 'cause'))) {
      const r = isData(cause) ? render(cause.value, true, depth + 1, consoleForm) : { text: accessorText(cause), multi: false };
      multi = multi || r.multi;
      append(p.entries, '[cause]: ' + r.text);
    }
    const errors = chainDescriptor(e, 'errors');
    // (an accessor only when it is the error's own, as Node lists one)
    if (errors !== undefined && (isData(errors) ? listOf(errors.value) : ObjectPrototypeHasOwnProperty(e, 'errors')) &&
        !ObjectPrototypePropertyIsEnumerable(e, 'errors') && !(HIDDEN && ObjectPrototypeHasOwnProperty(e, 'errors'))) {
      const r = isData(errors) ? render(errors.value, true, depth + 1, consoleForm) : { text: accessorText(errors), multi: false };
      multi = multi || r.multi;
      append(p.entries, '[errors]: ' + r.text);
    }
    return { text: p.entries.length > 0 ? join(stack, '{', '}', p.entries, multi) : stack, multi };
  }
  // whether v is an array, a proxy of one included; false for a revoked proxy, which Array.isArray throws on
  const listOf = (v) => { try { return isArray(v); } catch { return false; } };
  // An error in the display form, which is how the test library prints one in a failure message: its name, then
  // ": " and its message when it has one (as Vitest joins them), with no stack, then in braces what else the
  // library's equality compares of it: the own enumerable properties (never the stack, which it does not compare),
  // a name or message that is not a string (the name then reads Error), and an own cause or errors that is not
  // enumerable, labelled as console.log labels them. A string name or message that is an own enumerable property
  // is not repeated in the braces, as Node and Vitest leave it out, since the heading shows it and the commonest
  // error class sets its name that way; it is counted (SHOWING.hidden), and displayFull lists it, for the one
  // message where nothing else would show that the equality compared it. Each part is read as a data property
  // (errorPart), so no getter runs and none can turn a failed assertion into a raised error: a name or message that
  // is an accessor counts as none for the heading, DOMException's own aside, and an own enumerable accessor prints as one in the braces. On one line, as the
  // display form prints every value (only an error's stack spreads the console form over several)
  function displayError(e, depth, kinds) {
    const nameD = chainDescriptor(e, 'name'), messageD = chainDescriptor(e, 'message');
    const name = errorPart(e, nameD), message = errorPart(e, messageD);
    const n = typeof name === 'string' ? name : 'Error', m = typeof message === 'string' ? message : '';
    const head = m === '' ? n : n + ': ' + m;
    if (depth >= DEPTH) return { text: head, multi: false };
    const entries = [];
    const add = (label, d) => {
      append(entries, label + ': ' + (isData(d) ? render(d.value, true, depth + 1, false).text : accessorText(d)));
    };
    const keys = ObjectKeys(e);
    // a name or message the heading does not show, unless the loop below lists it: a data property's value, and
    // undefined when no object on the chain has one; an accessor is not called, so the heading's default stands
    const unshown = (d, v, k) => typeof v !== 'string' && (d === undefined || isData(d)) && !ArrayPrototypeIncludes(keys, k);
    if (unshown(nameD, name, 'name')) add('name', nameD !== undefined ? nameD : NO_VALUE);
    if (unshown(messageD, message, 'message')) add('message', messageD !== undefined ? messageD : NO_VALUE);
    for (let i = 0; i < keys.length; i++) {
      const k = keys[i];
      if (k === 'stack') continue;
      const d = getOwnPropertyDescriptor(e, k);
      if (!SHOWING.own && (k === 'name' || k === 'message') && isData(d) && typeof d.value === 'string') { SHOWING.hidden++; continue; }
      add(k, d);
    }
    const ownHidden = (k) => ObjectPrototypeHasOwnProperty(e, k) && !ObjectPrototypePropertyIsEnumerable(e, k);
    if (ownHidden('cause')) add('[cause]', getOwnPropertyDescriptor(e, 'cause'));
    if (ownHidden('errors')) add('[errors]', getOwnPropertyDescriptor(e, 'errors'));
    return { text: entries.length > 0 ? join(head, '{', '}', entries, false) : head, multi: false };
  }
  function formatBufferBytes(buf, len) {
    if (len === 0) return '<>';
    const limit = len > MAX_BINARY_ITEMS ? MAX_BINARY_ITEMS : len;
    const view = new Uint8ArrayCtor(buf, 0, limit);
    let out = '<';
    for (let i = 0; i < limit; i++) {
      if (i > 0) out += ' ';
      const b = view[i];
      out += HEX[b >> 4] + HEX[b & 15];
    }
    if (len > MAX_BINARY_ITEMS) {
      const rest = len - MAX_BINARY_ITEMS;
      out += ' ... ' + rest + ' more ' + (rest === 1 ? 'byte' : 'bytes');
    }
    return out + '>';
  }
  function renderBuffer(v, kind, len, detached, depth, consoleForm, kinds) {
    if (depth >= DEPTH) return { text: '[' + kind + ']', multi: false };
    const entries = [];
    if (detached) {
      append(entries, '(detached)');
      append(entries, '[byteLength]: 0');
    } else {
      append(entries, '[Uint8Contents]: ' + formatBufferBytes(v, len));
      append(entries, '[byteLength]: ' + len);
    }
    const p = properties(v, depth, consoleForm, [], false, kinds, 0);
    for (let i = 0; i < p.entries.length; i++) append(entries, p.entries[i]);
    return { text: join(kind, '{', '}', entries, p.multi), multi: p.multi };
  }
  // a list's own enumerable keys that are not indices (n.ownNamedKeys), and in the console form its symbol keys,
  // after its items (entries), as ownKeyKinds gave them (kinds); whether one is multi-line
  function namedEntries(v, entries, depth, consoleForm, kinds) {
    if (HIDDEN) {
      const all = getOwnPropertyNames(v), keys = [];
      for (let i = 0; i < all.length; i++) if (indexOf(all[i]) < 0) append(keys, all[i]);
      return hiddenEntries(v, keys, 0, [], depth, entries);
    }
    let multi = false;
    const keys = (kinds & NAMED_KEYS) !== 0 ? n.ownNamedKeys(v) : [];
    for (let i = 0; i < keys.length; i++) {
      const r = valueText(v, keys[i], depth, consoleForm, kinds);
      multi = multi || r.multi;
      append(entries, (consoleForm ? keyLabel(keys[i]) : keys[i]) + ': ' + r.text);
    }
    if (consoleForm && (kinds & SYMBOL_KEYS) !== 0)
      multi = symbolEntries(v, enumerableSymbols(v), entries, depth, true, kinds) || multi;
    return multi;
  }
  // a run of holes in a list, as Node counts it
  const holes = (count) => '<' + count + ' empty item' + (count > 1 ? 's>' : '>');
  // an array index as Object.keys lists it: a canonical decimal integer below 2 ** 32 - 1
  function indexOf(key) {
    const len = key.length;
    if (len === 0 || len > 10 || (len > 1 && StringPrototypeCharCodeAt(key, 0) === 48)) return -1;
    let v = 0;
    for (let i = 0; i < len; i++) {
      const c = StringPrototypeCharCodeAt(key, i);
      if (c < 48 || c > 57) return -1;
      v = v * 10 + (c - 48);
    }
    return v <= 4294967294 ? v : -1;
  }
  // { entries, multi } of an array's elements: those held densely (n.denseLength) read as values, the rest from
  // their descriptors. The console form prints each run of holes as Node does (<2 empty items>), finding the elements
  // after the first hole from Object.keys, so a sparse array costs its elements and not its length; the display form
  // prints a hole as undefined, as it did
  function arrayEntries(v, depth, consoleForm, kinds) {
    const entries = [], len = v.length, dense = denseLength(v);
    let multi = false, i = 0;
    const add = (r) => { multi = multi || r.multi; append(entries, r.text); };
    for (; i < dense; i++) {
      const r = render(v[i], true, depth + 1, consoleForm);
      if (r.multi) multi = true;
      append(entries, r.text);
    }
    for (; i < len && ObjectPrototypeHasOwnProperty(v, i); i++) add(valueText(v, i, depth, consoleForm, kinds | ACCESSORS));
    if (i < len && consoleForm) {
      const keys = ObjectKeys(v);
      let index = i;
      for (let j = i; j < keys.length; j++) {
        const at = indexOf(keys[j]);
        if (at < 0) break;
        if (at !== index) { append(entries, holes(at - index)); index = at; }
        add(valueText(v, keys[j], depth, consoleForm, kinds | ACCESSORS));
        index++;
      }
      if (index < len) append(entries, holes(len - index));
    } else {
      for (; i < len; i++)
        add(ObjectPrototypeHasOwnProperty(v, i) ? valueText(v, i, depth, consoleForm, kinds | ACCESSORS) : { text: 'undefined', multi: false });
    }
    return { entries, multi };
  }
  // what the console form prints for a Date, a RegExp or a boxed primitive (slot) before its own properties: the
  // date as toISOString writes it (Invalid Date for an invalid one), the pattern with its flags, the boxed value in
  // brackets; each read from its internal slot by a built-in, so no getter of the object runs
  function slotBase(v, slot) {
    switch (slot) {
      case SLOT_DATE: { const t = DatePrototypeGetTime(v); return t !== t ? 'Invalid Date' : DatePrototypeToISOString(v); }
      case SLOT_REGEXP: {
        let flags = '';
        for (let i = 0; i < REGEXP_FLAGS.length; i++) if (REGEXP_FLAGS[i][0](v)) flags += REGEXP_FLAGS[i][1];
        return '/' + regexpSource(v) + '/' + flags;
      }
      case SLOT_NUMBER: { const x = NumberPrototypeValueOf(v); return '[Number: ' + (ObjectIs(x, -0) ? '-0' : StringCtor(x)) + ']'; }
      case SLOT_STRING: return '[String: ' + strEscape(StringPrototypeValueOf(v)) + ']';
      case SLOT_BOOLEAN: return '[Boolean: ' + BooleanPrototypeValueOf(v) + ']';
      case SLOT_BIGINT: return '[BigInt: ' + StringCtor(BigIntPrototypeValueOf(v)) + 'n]';
      default: return '[Symbol: ' + apply(symToString, SymbolPrototypeValueOf(v), []) + ']';
    }
  }
  const SLOT_NAMES = { __proto__: null, [SLOT_DATE]: 'Date', [SLOT_NUMBER]: 'Number', [SLOT_STRING]: 'String',
    [SLOT_BOOLEAN]: 'Boolean', [SLOT_BIGINT]: 'BigInt', [SLOT_SYMBOL]: 'Symbol' };
  // a Date, a RegExp or a boxed primitive in the console form: its base, then its own enumerable properties in
  // braces (a String object's indices are its characters, which the base shows); past the depth, the base when it
  // has none, and [Date], [Number] and the like when it has some, but a RegExp's pattern always, as Node prints them
  function renderSlot(v, slot, depth, kinds) {
    const base = slotBase(v, slot);
    const skipFirst = slot === SLOT_STRING ? StringPrototypeValueOf(v).length : 0;
    // (a String object's own keys are its characters' indices, then those its shape holds)
    const hasProps = HIDDEN ? getOwnPropertyNames(v).length > skipFirst || getOwnPropertySymbols(v).length > 0
      : (kinds & (NAMED_KEYS | INDEX_KEYS)) !== 0 || ((kinds & SYMBOL_KEYS) !== 0 && enumerableSymbols(v).length > 0);
    if (!hasProps) return { text: base, multi: false };
    if (depth >= DEPTH) return { text: slot === SLOT_REGEXP ? base : '[' + SLOT_NAMES[slot] + ']', multi: false };
    const p = properties(v, depth, true, [], false, kinds, skipFirst);
    return { text: join(base, '{', '}', p.entries, p.multi), multi: p.multi };
  }
  // the printing in progress in the console form: the objects it is inside (SEEN), so one met again inside itself
  // prints [Circular *N] (the check comes before the depth's, as in Node), and the numbers given to those (CIRCULAR,
  // made on the first), which mark the outer object <ref *N>. An object met twice but not inside itself prints twice
  const SEEN = [];
  let CIRCULAR;
  function render(v, nested, depth, consoleForm) {
    const t = typeof v;
    if (t === 'symbol') return { text: apply(symToString, v, []), multi: false };
    if (t === 'string') return { text: !nested ? v : consoleForm ? strEscape(v) : quote(v), multi: false };
    if (t === 'number') return { text: consoleForm && ObjectIs(v, -0) ? '-0' : StringCtor(v), multi: false };
    if (t === 'bigint') return { text: StringCtor(v) + 'n', multi: false };
    if (v === null || (t !== 'object' && t !== 'function')) return { text: StringCtor(v), multi: false };
    // past the depth an object prints by its kind alone, so its keys are not scanned; only a Date, a RegExp or a boxed
    // primitive in the console form asks which it has there (renderSlot)
    const past = depth >= DEPTH;
    let kinds = ownKeyKinds(v, past);
    if ((kinds & PROXY_KEYS) !== 0) {
      if (HIDDEN) return renderProxy(v, depth);
      v = inspectTarget(v);
      if (v === null) return { text: !consoleForm && t === 'function' ? '[Function]' : '<Revoked Proxy>', multi: false };
      kinds = ownKeyKinds(v, past);
    }
    if (past && consoleForm && (kinds >> SLOT_SHIFT) >= SLOT_DATE && (kinds >> SLOT_SHIFT) <= SLOT_SYMBOL) kinds = ownKeyKinds(v);
    if (!consoleForm) return renderObject(v, t, depth, false, kinds);
    for (let i = 0; i < SEEN.length; i++) {
      if (SEEN[i] !== v) continue;
      if (CIRCULAR === undefined) CIRCULAR = new MapCtor();
      let index = MapPrototypeGet(CIRCULAR, v);
      if (index === undefined) { index = MapPrototypeSize(CIRCULAR) + 1; MapPrototypeSet(CIRCULAR, v, index); }
      return { text: '[Circular *' + index + ']', multi: false };
    }
    append(SEEN, v);
    let r;
    try { r = renderObject(v, t, depth, true, kinds); } finally { SEEN.length = SEEN.length - 1; }
    if (CIRCULAR !== undefined && depth < DEPTH) {
      const index = MapPrototypeGet(CIRCULAR, v);
      if (index !== undefined) return { text: '<ref *' + index + '> ' + r.text, multi: r.multi };
    }
    return r;
  }
  // a proxy in %o's printing, as util.inspect's showProxy prints one: Proxy [ target, handler ], each a level down (the
  // target may be a proxy itself), read without a trap (n.proxyDetails), and Proxy [Array] past the depth
  function renderProxy(p, depth) {
    const parts = n.proxyDetails(p);
    if (parts === null) return { text: '<Revoked Proxy>', multi: false };
    if (depth >= DEPTH) return { text: 'Proxy [Array]', multi: false };
    const a = render(parts[0], true, depth + 1, true), b = render(parts[1], true, depth + 1, true);
    const multi = a.multi || b.multi;
    return { text: join('Proxy', '[', ']', [a.text, b.text], multi), multi };
  }
  // an object that is not a proxy (render looks through one), with what ownKeyKinds says of it
  function renderObject(v, t, depth, consoleForm, kinds) {
    // (before any other test: a function in the display form prints by its name and kind alone)
    if (!consoleForm && t === 'function') return { text: displayFunction(v), multi: false };
    if (isArray(v)) {
      if (depth >= DEPTH) return { text: '[Array]', multi: false };
      const a = arrayEntries(v, depth, consoleForm, kinds), entries = a.entries;
      let multi = a.multi;
      // the console form lists the other own enumerable keys after the elements, as Node does
      if (consoleForm && (HIDDEN || (kinds & (NAMED_KEYS | SYMBOL_KEYS)) !== 0)) multi = namedEntries(v, entries, depth, true, kinds) || multi;
      if (entries.length === 0) return { text: '[]', multi: false };
      return { text: join('', '[', ']', entries, multi), multi };
    }
    const slot = kinds >> SLOT_SHIFT;
    if (slot === SLOT_MAP_OR_SET && isSet(v)) {
      if (depth >= DEPTH) return { text: '[Set]', multi: false };
      const items = [];
      apply(setForEach, v, [(x) => append(items, x)]);
      if (items.length === 0) return { text: 'Set(0) {}', multi: false };
      let multi = false;
      const entries = mapList(items, (x) => { const r = render(x, true, depth + 1, consoleForm); multi = multi || r.multi; return r.text; });
      return { text: join('Set(' + items.length + ')', '{', '}', entries, multi), multi };
    }
    if (slot === SLOT_MAP_OR_SET && isMap(v)) {
      if (depth >= DEPTH) return { text: '[Map]', multi: false };
      const pairs = [];
      apply(mapForEach, v, [(val, key) => append(pairs, [key, val])]);
      if (pairs.length === 0) return { text: 'Map(0) {}', multi: false };
      let multi = false;
      const entries = mapList(pairs, (pair) => {
        const key = pair[0], val = pair[1];
        const a = render(key, true, depth + 1, consoleForm), b = render(val, true, depth + 1, consoleForm);
        multi = multi || a.multi || b.multi;
        return a.text + ' => ' + b.text;
      });
      return { text: join('Map(' + pairs.length + ')', '{', '}', entries, multi), multi };
    }
    const taTag = slot === SLOT_BINARY ? typedArrayTag(v) : undefined;
    if (taTag !== undefined) {
      if (depth >= DEPTH) return { text: '[' + taTag + ']', multi: false };
      const len = typedArrayLength(v);
      const shown = len > MAX_BINARY_ITEMS ? MAX_BINARY_ITEMS : len;
      let multi = false;
      const entries = [];
      for (let i = 0; i < shown; i++) {
        const r = render(v[i], true, depth + 1, consoleForm);
        multi = multi || r.multi;
        append(entries, r.text);
      }
      if (len > MAX_BINARY_ITEMS) {
        const rest = len - MAX_BINARY_ITEMS;
        append(entries, '... ' + rest + ' more ' + (rest === 1 ? 'item' : 'items'));
      }
      if (HIDDEN) {
        // (what util.inspect's showHidden adds after the elements: the array's getters, read by the built-ins, and its
        // buffer by its byte length alone)
        const buf = typedArrayBuffer(v);
        append(entries, '[BYTES_PER_ELEMENT]: ' + render(chainData(v, 'BYTES_PER_ELEMENT'), true, depth + 1, true).text);
        append(entries, '[length]: ' + len);
        append(entries, '[byteLength]: ' + typedArrayByteLength(v));
        append(entries, '[byteOffset]: ' + typedArrayByteOffset(v));
        append(entries, '[buffer]: ' + (isArrayBuffer(buf) ? 'ArrayBuffer { [byteLength]: ' + abByteLength(buf)
          : 'SharedArrayBuffer { [byteLength]: ' + sabByteLength(buf)) + ' }');
      }
      if (HIDDEN || (kinds & (NAMED_KEYS | SYMBOL_KEYS)) !== 0) multi = namedEntries(v, entries, depth, consoleForm, kinds) || multi;
      const header = taTag + '(' + len + ')';
      return { text: entries.length === 0 ? header + ' []' : join(header, '[', ']', entries, multi), multi };
    }
    if (slot === SLOT_BINARY && isArrayBuffer(v)) return renderBuffer(v, 'ArrayBuffer', abByteLength(v), abDetached(v), depth, consoleForm, kinds);
    if (slot === SLOT_BINARY && isSharedArrayBuffer(v)) return renderBuffer(v, 'SharedArrayBuffer', sabByteLength(v), false, depth, consoleForm, kinds);
    if (slot === SLOT_BINARY && isDataView(v)) {
      if (depth >= DEPTH) return { text: '[DataView]', multi: false };
      const byteLength = dvByteLength(v);
      const byteOffset = dvByteOffset(v);
      const buf = render(dvBuffer(v), true, depth + 1, consoleForm);
      const entries = [
        '[byteLength]: ' + byteLength,
        '[byteOffset]: ' + byteOffset,
        '[buffer]: ' + buf.text,
      ];
      const p = properties(v, depth, consoleForm, [], false, kinds, 0);
      const multi = buf.multi || p.multi;
      for (let i = 0; i < p.entries.length; i++) append(entries, p.entries[i]);
      return { text: join('DataView', '{', '}', entries, multi), multi };
    }
    if (t === 'function') {
      const base = functionBase(v);
      if (depth >= DEPTH) return { text: base, multi: false };
      const p = properties(v, depth, consoleForm, [], false, kinds, 0);
      return { text: p.entries.length > 0 ? join(base, '{', '}', p.entries, p.multi) : base, multi: p.multi };
    }
    if (ErrorIsError(v)) return consoleForm ? renderError(v, depth, consoleForm, kinds) : displayError(v, depth, kinds);
    // (Number.prototype, String.prototype and Boolean.prototype hold a primitive in their slot, but Node prints them as
    // the plain objects they are)
    if (consoleForm && slot >= SLOT_DATE && slot <= SLOT_SYMBOL &&
        v !== NumberPrototype && v !== StringPrototype && v !== BooleanPrototype) return renderSlot(v, slot, depth, kinds);
    if (depth >= DEPTH) return { text: '[Object]', multi: false };
    if (!consoleForm && SHOWING.named !== undefined) {
      const name = SHOWING.named(v, depth, DEPTH);
      if (name !== undefined) return { text: name, multi: false };
    }
    const p = properties(v, depth, consoleForm, [], !consoleForm && (kinds & SYMBOL_KEYS) !== 0 && showsSymbols(v, kinds), kinds, 0);
    return { text: p.entries.length === 0 ? '{}' : join('', '{', '}', p.entries, p.multi), multi: p.multi };
  }
  // one console-form printing of v to the depth given, %o's (hidden) or not; a string at the top prints in quotes when
  // quoted says so
  function inspectAs(v, depth, hidden, quoted) {
    const outerSeen = SEEN.length, outerCircular = CIRCULAR, outerDepth = DEPTH, outerHidden = HIDDEN;
    DEPTH = depth;
    HIDDEN = hidden;
    CIRCULAR = undefined;
    try { return render(v, quoted, 0, true).text; }
    finally { SEEN.length = outerSeen; CIRCULAR = outerCircular; DEPTH = outerDepth; HIDDEN = outerHidden; }
  }
  const inspect = (v) => inspectAs(v, n.inspectDepth(), false, false);
  shared.inspect = inspect;
  // one display-form printing; seen, when given, is told how many own names and messages were left to a heading, and
  // named, when given, is its namer (SHOWING)
  const displayAs = (v, own, seen, named) => {
    const outer = SHOWING, mine = { own, hidden: 0, named };
    SHOWING = mine;
    try { DEPTH = n.inspectDepth(); return render(v, false, 0, false).text; }
    finally { SHOWING = outer; if (seen !== undefined) seen.hidden += mine.hidden; }
  };
  shared.display = (v, seen, named) => displayAs(v, false, seen, named);
  shared.displayFull = (v, named) => displayAs(v, true, undefined, named);
  // a function as a failure message prints it, for the test library's text of a matcher's sample
  shared.displayFunction = displayFunction;
  // what the test library names a value by without calling its code: a data property on its prototype chain
  // (chainData), and an object's own string name as displayFunction reads it, a proxy's from its target
  shared.chainData = chainData;
  shared.ownName = (o) => {
    if ((ownKeyKinds(o, KIND_ONLY) & PROXY_KEYS) !== 0) o = inspectTarget(o);
    return o === null ? '' : ownName(o);
  };

  // ---------------- console ----------------
  let groupDepth = 0;
  const counters = new Map(), timers = new Map();
  const prefix = () => StringPrototypeRepeat('  ', groupDepth);
  // each line with the console method that wrote it: a host that captures output (GocciaRunner's JSON report)
  // splits the streams by method
  function emit(method, line) {
    n.writeLine(groupDepth > 0 ? ArrayPrototypeJoin(StringPrototypeSplit(line, '\n'), '\n' + prefix()) : line, method);
  }
  // The Console Standard's Formatter (https://console.spec.whatwg.org/#formatter), as Node 24's util.format applies
  // it: a first argument that is a string and followed by others has its specifiers replaced by the arguments after
  // it, in order (%s, %d, %i, %f, %o, %O and %c, which takes its argument and prints nothing), %% prints one %, and a
  // specifier left without an argument or with any other letter (Node's own %j among them) prints as it is written.
  // The arguments left over follow, each after a space, a string as it is and any other value printed. %s prints a
  // number as Node does (-0 kept), a BigInt with its n, a function by its source text (Function.prototype.toString,
  // when neither it nor a Symbol.toPrimitive of its own is in the way), an object as the console prints it one level
  // deep, and any other value as String gives it; %d is Number of its argument, %i parseInt and %f parseFloat, a
  // symbol NaN and a BigInt (but for %f) printed with its n; %O prints as the console prints, %o as util.inspect's
  // showHidden, showProxy and depth 4 do. None of them runs the value's code: where Node calls an object's own
  // toString for %s, its own valueOf, toString or Symbol.toPrimitive for %d, %i or %f, or a getter or trap on the
  // way, %s prints it as the console does and a number specifier NaN (primitiveOf)
  function formatArgs(args) {
    const first = args[0];
    // (a first argument without a % costs one look)
    if (typeof first !== 'string' || args.length === 1 || StringPrototypeIndexOf(first, '%') === -1) return rest(args, 0, '', '');
    let a = 0, str = '', lastPos = 0;
    for (let i = 0; i < first.length - 1; i++) {
      if (StringPrototypeCharCodeAt(first, i) !== 37) continue;
      const next = StringPrototypeCharCodeAt(first, ++i);
      if (a + 1 !== args.length) {
        let text;
        switch (next) {
          case 115: text = stringSpecifier(args[++a]); break;   // s
          case 100: text = numberSpecifier(args[++a], NUMBER_D); break;
          case 105: text = numberSpecifier(args[++a], NUMBER_I); break;
          case 102: text = numberSpecifier(args[++a], NUMBER_F); break;
          case 79: text = inspectAs(args[++a], n.inspectDepth(), false, true); break;   // O
          // (util.inspect's depth 4, which is the console's depth 5)
          case 111: text = inspectAs(args[++a], 5, true, true); break;   // o
          case 99: a++; text = ''; break;   // c
          case 37: str += StringPrototypeSlice(first, lastPos, i); lastPos = i + 1; continue;
          default: continue;
        }
        if (lastPos !== i - 1) str += StringPrototypeSlice(first, lastPos, i - 1);
        str += text;
        lastPos = i + 1;
      } else if (next === 37) {
        str += StringPrototypeSlice(first, lastPos, i);
        lastPos = i + 1;
      }
    }
    // (with nothing replaced, the first argument prints as it is, as the others do)
    if (lastPos === 0) return rest(args, 0, '', '');
    if (lastPos < first.length) str += StringPrototypeSlice(first, lastPos);
    return rest(args, a + 1, str, ' ');
  }
  // str, then the arguments from the from'th on, each after sep and then a space: a string as it is, any other value
  // printed
  function rest(args, from, str, sep) {
    for (let i = from; i < args.length; i++) {
      const v = args[i];
      str += sep + (typeof v === 'string' ? v : inspect(v));
      sep = ' ';
    }
    return str;
  }
  const numberText = (x) => (ObjectIs(x, -0) ? '-0' : StringCtor(x));
  function stringSpecifier(v) {
    const t = typeof v;
    if (t === 'number') return numberText(v);
    if (t === 'bigint') return StringCtor(v) + 'n';
    if (t === 'function') {
      const source = functionSource(v);
      if (source !== undefined) return source;
    } else if (t !== 'object' || v === null) return StringCtor(v);
    else if (!builtInToString(v)) {
      // (Node's String(v), where the built-ins alone give it: a typed array's elements joined, a URL's href)
      EXACT = true;
      const p = primitiveOf(v, HINT_STRING, []);
      EXACT = false;
      if (p !== NO_PRIMITIVE && typeof p !== 'symbol') return StringCtor(p);
    }
    // (util.inspect's depth 0, which is the console's depth 1)
    return inspectAs(v, 1, false, false);
  }
  // the target a proxy (or a proxy of a proxy) stands for, as printing reads it without a trap: v when it is not a
  // proxy, undefined for a revoked one
  function proxyTarget(v) {
    while ((ownKeyKinds(v, KIND_ONLY) & PROXY_KEYS) !== 0) {
      const parts = n.proxyDetails(v);
      if (parts === null) return undefined;
      v = parts[0];
    }
    return v;
  }
  // the names of the constructors util.inspect counts as built in (its builtInObjects: the global names V8 gives
  // before Node adds its own, such as URL or Buffer)
  const BUILT_IN_CTORS = { __proto__: null };
  for (const name of ['Object', 'Function', 'Array', 'Number', 'Boolean', 'String', 'Symbol', 'Date', 'Promise', 'RegExp',
    'Error', 'AggregateError', 'EvalError', 'RangeError', 'ReferenceError', 'SyntaxError', 'TypeError', 'URIError', 'JSON',
    'Math', 'Intl', 'ArrayBuffer', 'Atomics', 'Uint8Array', 'Int8Array', 'Uint16Array', 'Int16Array', 'Uint32Array',
    'Int32Array', 'BigUint64Array', 'BigInt64Array', 'Uint8ClampedArray', 'Float32Array', 'Float64Array', 'DataView', 'Map',
    'BigInt', 'Set', 'Iterator', 'WeakMap', 'WeakSet', 'Proxy', 'Reflect', 'FinalizationRegistry', 'WeakRef']) BUILT_IN_CTORS[name] = true;
  // util.inspect's hasBuiltInToString, from data properties alone: whether %s prints the object v as the console does
  // (true) or as String(v) gives it (false), which Node decides by the first toString or Symbol.toPrimitive function
  // on v's chain: false when v holds it, or when the prototype that holds it has a constructor whose name is not one
  // of BUILT_IN_CTORS. A proxy is decided by its target; a getter, a proxy on the way or a constructor name that is a
  // getter, which Node would call, counts as built in
  function builtInToString(v) {
    v = proxyTarget(v);
    if (v === undefined) return true;
    const toString = chainLookup(v, 'toString'), exotic = chainLookup(v, SymbolToPrimitive);
    if (toString === BLOCKED || exotic === BLOCKED) return true;
    if ((toString !== undefined && !isData(toString)) || (exotic !== undefined && !isData(exotic))) return true;
    const byString = toString !== undefined && typeof toString.value === 'function';
    const byExotic = exotic !== undefined && typeof exotic.value === 'function';
    if (!byString && !byExotic) return true;
    if (byString && ObjectPrototypeHasOwnProperty(v, 'toString')) return false;
    if (byExotic && ObjectPrototypeHasOwnProperty(v, SymbolToPrimitive)) return false;
    let o = v;
    do {
      o = getPrototypeOf(o);
      if ((ownKeyKinds(o, KIND_ONLY) & PROXY_KEYS) !== 0) return true;
    } while (!(byString && ObjectPrototypeHasOwnProperty(o, 'toString')) && !(byExotic && ObjectPrototypeHasOwnProperty(o, SymbolToPrimitive)));
    const ctor = getOwnPropertyDescriptor(o, 'constructor');
    if (ctor === undefined || !isData(ctor) || typeof ctor.value !== 'function') return false;
    const name = chainLookup(ctor.value, 'name');
    if (name === undefined) return false;
    if (name === BLOCKED || !isData(name)) return true;
    return typeof name.value === 'string' && BUILT_IN_CTORS[name.value] === true;
  }
  // a function's source text as String(f) gives it, when that calls Function.prototype.toString and nothing else
  // (for a proxy, as its target would): undefined for a revoked proxy, or when a toString or Symbol.toPrimitive other
  // than the built-ins is found first
  function functionSource(f) {
    const o = proxyTarget(f);
    if (o === undefined) return undefined;
    const exotic = chainLookup(o, SymbolToPrimitive), toString = chainLookup(o, 'toString');
    if (exotic === BLOCKED || (exotic !== undefined && (!isData(exotic) || exotic.value != null))) return undefined;
    if (toString === undefined || toString === BLOCKED || !isData(toString) || toString.value !== fnToString) return undefined;
    try { return apply(fnToString, f, []); } catch { return undefined; }
  }
  const NUMBER_D = 0, NUMBER_I = 1, NUMBER_F = 2;
  // %d (Number), %i (parseInt) or %f (parseFloat) of v; an object converts as ToPrimitive would only when that calls
  // nothing but the built-ins (primitiveOf), and prints NaN otherwise
  function numberSpecifier(v, kind) {
    const t = typeof v;
    if (t === 'bigint' && kind !== NUMBER_F) return StringCtor(v) + 'n';
    if (t === 'symbol') return 'NaN';
    let p = v;
    if ((t === 'object' && v !== null) || t === 'function') {
      p = primitiveOf(v, kind === NUMBER_D ? HINT_NUMBER : HINT_STRING, []);
      if (p === NO_PRIMITIVE || typeof p === 'symbol') return 'NaN';
    }
    return numberText(kind === NUMBER_D ? NumberCtor(p) : kind === NUMBER_I ? NumberParseInt(p) : NumberParseFloat(p));
  }
  // ToPrimitive(v, hint) (ECMA-262 7.1.1) as far as it calls built-in methods only, which each answer from the
  // object's internal slot: NO_PRIMITIVE when it would call script code (a method, getter or Proxy trap of the
  // value's own) or throw. seen holds the arrays whose elements are being joined, as V8 joins a cycle to ''
  const NO_PRIMITIVE = { __proto__: null }, AN_OBJECT = { __proto__: null }, HINT_NUMBER = 0, HINT_STRING = 1;
  // whether the conversion in progress is %s's, which needs the text itself: a built-in whose text is no number
  // (NOT_A_NUMBER) then answers NO_PRIMITIVE
  let EXACT = false;
  function primitiveOf(v, hint, seen) {
    // (a proxy converts as its target would without traps, through the built-ins that need no internal slot of their
    // receiver: one that needs it would throw for the proxy)
    let slot = 0, proxied = false;
    if ((ownKeyKinds(v, KIND_ONLY) & PROXY_KEYS) !== 0) {
      v = proxyTarget(v);
      if (v === undefined) return NO_PRIMITIVE;
      proxied = true;
    } else slot = ownKeyKinds(v, KIND_ONLY) >> SLOT_SHIFT;
    const exotic = chainLookup(v, SymbolToPrimitive);
    if (exotic === BLOCKED || (exotic !== undefined && !isData(exotic))) return NO_PRIMITIVE;
    if (exotic !== undefined && exotic.value != null) {
      // (Date's orders the two methods by the hint, as OrdinaryToPrimitive does; Symbol's gives the symbol)
      if (exotic.value === SymbolPrototype[SymbolToPrimitive]) return slot === SLOT_SYMBOL ? SymbolPrototypeValueOf(v) : NO_PRIMITIVE;
      if (exotic.value !== DatePrototypeToPrimitive) return NO_PRIMITIVE;
    }
    for (let step = 0; step < 2; step++) {
      const d = chainLookup(v, (step === 0) === (hint === HINT_NUMBER) ? 'valueOf' : 'toString');
      if (d === BLOCKED || (d !== undefined && !isData(d))) return NO_PRIMITIVE;
      if (d === undefined || typeof d.value !== 'function') continue;
      const convert = MapPrototypeGet(CONVERSIONS, d.value);
      const r = convert !== undefined ? convert(v, slot, seen) : proxied ? NO_PRIMITIVE : hostString(d.value, v);
      if (r !== AN_OBJECT) return r;
    }
    return NO_PRIMITIVE;
  }
  const SymbolPrototype = Symbol.prototype, DatePrototypeToPrimitive = Date.prototype[SymbolToPrimitive];
  // what each built-in valueOf and toString answers for v (with its internal slot), as primitiveOf calls them:
  // AN_OBJECT for Object.prototype.valueOf, and NO_PRIMITIVE where the built-in would throw. RegExp.prototype.toString
  // answers a text that is no number, which is all the number specifiers need of it
  const CONVERSIONS = new MapCtor();
  const NOT_A_NUMBER = '/', notANumber = () => (EXACT ? NO_PRIMITIVE : NOT_A_NUMBER);
  const ObjectPrototypeToStringFn = Object.prototype.toString, TypedArrayPrototypeJoinFn = TypedArrayProto.join;
  for (const [f, convert] of [
    [Object.prototype.valueOf, () => AN_OBJECT],
    [ObjectPrototypeToStringFn, objectString],
    [RegExp.prototype.toString, notANumber],
    [Number.prototype.valueOf, (v, slot) => (slot === SLOT_NUMBER ? NumberPrototypeValueOf(v) : NO_PRIMITIVE)],
    [Number.prototype.toString, (v, slot) => (slot === SLOT_NUMBER ? StringCtor(NumberPrototypeValueOf(v)) : NO_PRIMITIVE)],
    [String.prototype.valueOf, (v, slot) => (slot === SLOT_STRING ? StringPrototypeValueOf(v) : NO_PRIMITIVE)],
    [String.prototype.toString, (v, slot) => (slot === SLOT_STRING ? StringPrototypeValueOf(v) : NO_PRIMITIVE)],
    [Boolean.prototype.valueOf, (v, slot) => (slot === SLOT_BOOLEAN ? BooleanPrototypeValueOf(v) : NO_PRIMITIVE)],
    [Boolean.prototype.toString, (v, slot) => (slot === SLOT_BOOLEAN ? StringCtor(BooleanPrototypeValueOf(v)) : NO_PRIMITIVE)],
    [BigInt.prototype.valueOf, (v, slot) => (slot === SLOT_BIGINT ? BigIntPrototypeValueOf(v) : NO_PRIMITIVE)],
    [BigInt.prototype.toString, (v, slot) => (slot === SLOT_BIGINT ? StringCtor(BigIntPrototypeValueOf(v)) : NO_PRIMITIVE)],
    [Symbol.prototype.valueOf, (v, slot) => (slot === SLOT_SYMBOL ? SymbolPrototypeValueOf(v) : NO_PRIMITIVE)],
    [Symbol.prototype.toString, (v, slot) => (slot === SLOT_SYMBOL ? apply(symToString, SymbolPrototypeValueOf(v), []) : NO_PRIMITIVE)],
    [Date.prototype.valueOf, (v, slot) => (slot === SLOT_DATE ? DatePrototypeGetTime(v) : NO_PRIMITIVE)],
    [Date.prototype.toString, (v, slot) => (slot === SLOT_DATE ? DatePrototypeToString(v) : NO_PRIMITIVE)],
    [fnToString, (v) => { try { return apply(fnToString, v, []); } catch { return NO_PRIMITIVE; } }],
    [Error.prototype.toString, errorString],
    [Array.prototype.toString, arrayString],
  ]) MapPrototypeSet(CONVERSIONS, f, convert);
  // the toString of a host prelude's class that answers from the value's internal state (URL's and URLSearchParams',
  // which url.js lists in shared.urlStrings when it builds them): its text for v; NO_PRIMITIVE when v is not one of its
  // instances, and for any other function
  function hostString(f, v) {
    const list = shared.urlStrings;
    if (list === undefined || !ArrayPrototypeIncludes(list, f)) return NO_PRIMITIVE;
    try { const r = apply(f, v, []); return typeof r === 'string' ? r : NO_PRIMITIVE; } catch { return NO_PRIMITIVE; }
  }
  // Object.prototype.toString of v while its Symbol.toStringTag is a data property or none
  function objectString(v) {
    const tag = chainLookup(v, SymbolToStringTag);
    if (tag === BLOCKED || (tag !== undefined && !isData(tag))) return NO_PRIMITIVE;
    try { return apply(ObjectPrototypeToStringFn, v, []); } catch { return NO_PRIMITIVE; }
  }
  // a primitive's text as ToString gives it, NO_PRIMITIVE for a symbol or an object
  const primitiveText = (x) => (x === null || (typeof x !== 'object' && typeof x !== 'function' && typeof x !== 'symbol') ? StringCtor(x) : NO_PRIMITIVE);
  // Error.prototype.toString of v, its name and message read as data properties (an accessor answers NO_PRIMITIVE)
  function errorString(v) {
    const nameD = chainLookup(v, 'name'), messageD = chainLookup(v, 'message');
    if (nameD === BLOCKED || messageD === BLOCKED || (nameD !== undefined && !isData(nameD)) || (messageD !== undefined && !isData(messageD)))
      return NO_PRIMITIVE;
    const name = nameD === undefined || nameD.value === undefined ? 'Error' : primitiveText(nameD.value);
    const message = messageD === undefined || messageD.value === undefined ? '' : primitiveText(messageD.value);
    if (name === NO_PRIMITIVE || message === NO_PRIMITIVE) return NO_PRIMITIVE;
    return name === '' ? message : message === '' ? name : name + ': ' + message;
  }
  // Array.prototype.toString of v while its join is the built-in one: an array without accessors of its own joined
  // with commas, null, undefined and a hole as '', an object element by primitiveOf and an array met again inside
  // itself as '' (as V8 joins it); a typed array's elements joined (%TypedArray%.prototype.toString is the same
  // function)
  const ArrayPrototypeJoinFn = Array.prototype.join;
  function arrayString(v, slot, seen) {
    const join = chainLookup(v, 'join');
    if (join === BLOCKED || (join !== undefined && !isData(join))) return NO_PRIMITIVE;
    if (join === undefined || typeof join.value !== 'function') return objectString(v);
    if (join.value === TypedArrayPrototypeJoinFn && slot === SLOT_BINARY && typedArrayTag(v) !== undefined) {
      try { return apply(TypedArrayPrototypeJoinFn, v, []); } catch { return NO_PRIMITIVE; }
    }
    if (join.value !== ArrayPrototypeJoinFn || !isArray(v) || (ownKeyKinds(v, KIND_ONLY) & ACCESSORS) !== 0) return NO_PRIMITIVE;
    if (ArrayPrototypeIncludes(seen, v)) return '';
    const len = v.length;
    // (a text that long is no number)
    if (len > 65536 && !EXACT) return NOT_A_NUMBER;
    append(seen, v);
    let s = '';
    for (let i = 0; i < len; i++) {
      if (i > 0) s += ',';
      const e = ObjectPrototypeHasOwnProperty(v, i) ? v[i] : undefined;
      if (e === undefined || e === null) continue;
      const p = typeof e === 'object' || typeof e === 'function' ? primitiveOf(e, HINT_STRING, seen) : e;
      const text = p === NO_PRIMITIVE ? p : primitiveText(p);
      if (text === NO_PRIMITIVE) { seen.length = seen.length - 1; return NO_PRIMITIVE; }
      s += text;
    }
    seen.length = seen.length - 1;
    return s;
  }
  const labelOf = (args) => (args.length >= 1 && args[0] !== undefined ? StringCtor(args[0]) : 'default');
  const elapsed = (start) => {
    const ms = n.performanceNow() - start;
    return StringCtor(MathRound(ms * 1000) / 1000);
  };
  const console = {
    log(...args) { emit('log', prefix() + formatArgs(args)); },
    warn(...args) { emit('warn', prefix() + 'Warning: ' + formatArgs(args)); },
    error(...args) { emit('error', prefix() + 'Error: ' + formatArgs(args)); },
    info(...args) { emit('info', prefix() + 'Info: ' + formatArgs(args)); },
    debug(...args) { emit('debug', prefix() + 'Debug: ' + formatArgs(args)); },
    dir(...args) { if (args.length >= 1) emit('dir', prefix() + inspect(args[0])); },
    // (the Console Standard's assert: "Assertion failed: " joined to a first datum that is a string, which is then
    // formatted, and "Assertion failed" put before any other)
    assert(...args) {
      if (args[0]) return;
      const data = [], joined = args.length > 1 && typeof args[1] === 'string';
      append(data, joined ? 'Assertion failed: ' + args[1] : 'Assertion failed');
      for (let i = joined ? 2 : 1; i < args.length; i++) append(data, args[i]);
      emit('assert', prefix() + formatArgs(data));
    },
    count(...args) {
      const label = labelOf(args);
      const c = (MapPrototypeGet(counters, label) || 0) + 1;
      MapPrototypeSet(counters, label, c);
      emit('count', prefix() + label + ': ' + c);
    },
    countReset(...args) { MapPrototypeSet(counters, labelOf(args), 0); },
    time(...args) { MapPrototypeSet(timers, labelOf(args), n.performanceNow()); },
    timeEnd(...args) {
      const label = labelOf(args);
      if (MapPrototypeHas(timers, label)) { emit('timeEnd', prefix() + label + ': ' + elapsed(MapPrototypeGet(timers, label)) + 'ms'); MapPrototypeDelete(timers, label); }
      else emit('timeEnd', prefix() + "Timer '" + label + "' does not exist");
    },
    timeLog(...args) {
      const label = labelOf(args);
      // (the data after the label follow as the Console Standard's Printer gets them, unformatted, as in Node)
      if (MapPrototypeHas(timers, label)) emit('timeLog', prefix() + rest(args, 1, label + ': ' + elapsed(MapPrototypeGet(timers, label)) + 'ms', ' '));
      else emit('timeLog', prefix() + "Timer '" + label + "' does not exist");
    },
    clear() {},
    group(...args) { if (args.length > 0) emit('group', prefix() + formatArgs(args)); groupDepth++; },
    groupCollapsed(...args) { if (args.length > 0) emit('groupCollapsed', prefix() + formatArgs(args)); groupDepth++; },
    groupEnd() { if (groupDepth > 0) groupDepth--; },
    trace(...args) { emit('trace', prefix() + 'Trace' + (args.length > 0 ? ': ' + formatArgs(args) : '')); },
    table(...args) { if (args.length >= 1) emit('table', prefix() + inspect(args[0])); }
  };
  hidden(G, 'console', console);
})
