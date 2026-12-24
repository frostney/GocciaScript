// console for the CLI host: every method writes one line through n.writeLine with the method's name, which picks the
// stream (warn, error, info and debug behind a "Warning: ", "Error: ", "Info: " or "Debug: " prefix), indented two
// spaces per open group. Values render in util.inspect's shapes to the depth n.inspectDepth() gives (5 unless
// --inspect-depth sets it): strings quoted when nested, -0 kept, functions, classes and errors in brackets. Called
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
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  // a new list of f applied to each element (Array.prototype.map would look up the constructor and Symbol.species)
  const mapList = (list, f) => { const r = []; for (let i = 0; i < list.length; i++) append(r, f(list[i])); return r; };
  // the inspection depth, read from the host when a value's rendering starts
  let DEPTH = 5;
  // the display-form printing in progress: whether an error in it also lists a string name or message that is an
  // own enumerable property (displayFull), how many of those it left to the heading, and its namer: undefined, or a
  // function its caller passes that returns the text of an object the caller prints in a form of its own (the test
  // library's asymmetric matchers) and undefined for any other; it is called with the object, the depth the object is
  // printed at and the depth printing stops at, so the text keeps within the limits a value has there. Each printing
  // has its own, put back when it ends, because a getter it reads can run an assertion that prints a message of its own
  let SHOWING = { own: false, hidden: 0, named: undefined };
  const brand = (fn) => (v) => { try { apply(fn, v, []); return true; } catch { return false; } };
  const isMap = brand(getOwnPropertyDescriptor(Map.prototype, 'size').get);
  const isSet = brand(getOwnPropertyDescriptor(Set.prototype, 'size').get);
  const Uint8ArrayCtor = Uint8Array;
  const TypedArrayProto = getPrototypeOf(Uint8Array.prototype);
  const typedArrayTag = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, SymbolToStringTag).get);
  const typedArrayLength = uncurryThis(getOwnPropertyDescriptor(TypedArrayProto, 'length').get);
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
  const stringProp = (o, k) => { const v = o[k]; return typeof v === 'string' ? v : ''; };

  // a symbol key's label in the console form, as Node writes it: Symbol(description) with a control character, a
  // single quote, a backslash or half of a surrogate pair in the description escaped, so the label stays on its line
  const ESCAPED = { __proto__: null, 8: '\\b', 9: '\\t', 10: '\\n', 12: '\\f', 13: '\\r', 39: "\\'", 92: '\\\\' };
  const isLead = (c) => c >= 0xd800 && c <= 0xdbff, isTrail = (c) => c >= 0xdc00 && c <= 0xdfff;
  function symbolLabel(sym) {
    const text = apply(symToString, sym, []);
    let out = '';
    for (let i = 0; i < text.length; i++) {
      const c = StringPrototypeCharCodeAt(text, i);
      if (isLead(c) && i + 1 < text.length && isTrail(StringPrototypeCharCodeAt(text, i + 1))) {
        out += text[i] + text[i + 1];
        i++;
        continue;
      }
      if (c >= 32 && c !== 39 && c !== 92 && (c < 127 || c > 159) && !isLead(c) && !isTrail(c)) {
        out += text[i];
        continue;
      }
      const e = ESCAPED[c];
      out += e !== undefined ? e : c > 0xff
        ? '\\u' + HEX[c >> 12] + HEX[(c >> 8) & 15] + HEX[(c >> 4) & 15] + HEX[c & 15]
        : '\\x' + HEX_UPPER[c >> 4] + HEX_UPPER[c & 15];
    }
    return out;
  }
  // which own keys an object has beyond its elements, told without listing them (n.ownKeyKinds), so an object or a
  // list without such keys costs no list: NAMED_KEYS when it has an enumerable string key that is not an index,
  // SYMBOL_KEYS when it may have a symbol key, and PROXY_KEYS for a proxy, whose keys only its traps know
  const ownKeyKinds = n.ownKeyKinds, NAMED_KEYS = 1, SYMBOL_KEYS = 2, PROXY_KEYS = 4;
  const ReflectOwnKeys = Reflect.ownKeys;
  // an object's own enumerable symbol keys, in the order they were made (not for a proxy: see ownEnumerableKeys)
  function enumerableSymbols(o) {
    const all = getOwnPropertySymbols(o), syms = [];
    for (let i = 0; i < all.length; i++) if (ObjectPrototypePropertyIsEnumerable(o, all[i])) append(syms, all[i]);
    return syms;
  }
  // an object's own enumerable string keys and, when symbols is set, its own enumerable symbol keys, in the order its
  // own keys come: a proxy's from one call of its ownKeys trap, as Object.keys makes for its string keys alone
  function ownEnumerableKeys(o, symbols) {
    const kinds = symbols ? ownKeyKinds(o) : 0;
    if ((kinds & PROXY_KEYS) === 0)
      return { strings: ObjectKeys(o), syms: (kinds & SYMBOL_KEYS) !== 0 ? enumerableSymbols(o) : [] };
    const strings = [], syms = [], all = ReflectOwnKeys(o);
    for (let i = 0; i < all.length; i++)
      if (ObjectPrototypePropertyIsEnumerable(o, all[i])) append(typeof all[i] === 'string' ? strings : syms, all[i]);
    return { strings, syms };
  }
  // an object's own enumerable symbol keys (syms) after its string keys (out): the console form labels them as Node
  // does (Symbol(s): 1), the display form as Vitest does ([Symbol(s)]: 1)
  function symbolEntries(o, syms, out, depth, consoleForm) {
    let multi = false;
    for (let i = 0; i < syms.length; i++) {
      const r = render(o[syms[i]], true, depth + 1, consoleForm);
      multi = multi || r.multi;
      append(out, (consoleForm ? symbolLabel(syms[i]) : '[' + apply(symToString, syms[i], []) + ']') + ': ' + r.text);
    }
    return multi;
  }
  // { text, multi }: the own enumerable string keys, then the symbol keys in the console form, and in the display
  // form when symbols says so
  function properties(o, depth, consoleForm, skip, symbols) {
    const out = [];
    let multi = false;
    const own = ownEnumerableKeys(o, consoleForm || symbols), keys = own.strings;
    for (let i = 0; i < keys.length; i++) {
      const k = keys[i];
      if (ArrayPrototypeIncludes(skip, k)) continue;
      const r = render(o[k], true, depth + 1, consoleForm);
      multi = multi || r.multi;
      append(out, k + ': ' + r.text);
    }
    if (own.syms.length > 0) multi = symbolEntries(o, own.syms, out, depth, consoleForm) || multi;
    return { entries: out, multi };
  }
  // the display form also prints an object's own enumerable symbols, after its string keys and labelled as Vitest
  // labels them, since the test library's equality compares them: a failed toEqual whose sides differ only there
  // would otherwise print alike. As in Vitest's printing, only an object that is not a boxed primitive or a function
  // shows them, nor one whose Object.prototype.toString tag Vitest prints in a form of its own (an array, an error,
  // a typed array, a buffer, a Date, a RegExp, a Promise, a WeakMap or a WeakSet does not), so no other symbol's
  // getter runs for a message. A boxed primitive is told by its brand first, so its own tag is never read. Unlike
  // Vitest's printer, which lists only the typed array kinds older than BigInt64Array, no typed array shows them
  const isBoxed = ((brands) => (v) => {
    for (let i = 0; i < brands.length; i++) if (brands[i](v)) return true;
    return false;
  })([String, Number, Boolean, Symbol, BigInt].map((C) => brand(C.prototype.valueOf)));
  const ObjectPrototypeToString = uncurryThis(Object.prototype.toString);
  const OWN_FORM_TAGS = { __proto__: null };
  const ownFormTags = ['Array', 'Arguments', 'Error', 'Date', 'RegExp', 'Promise', 'WeakMap', 'WeakSet', 'Map', 'Set',
    'Generator', 'DataView', 'ArrayBuffer', 'Int8Array', 'Uint8Array', 'Uint8ClampedArray', 'Int16Array', 'Uint16Array',
    'Int32Array', 'Uint32Array', 'Float32Array', 'Float64Array', 'Function', 'Number', 'String', 'Boolean', 'BigInt',
    'Symbol'];
  for (let i = 0; i < ownFormTags.length; i++) OWN_FORM_TAGS['[object ' + ownFormTags[i] + ']'] = true;
  const showsSymbols = (v) => !isBoxed(v) && OWN_FORM_TAGS[ObjectPrototypeToString(v)] !== true;
  function functionBase(f) {
    let src = '';
    try { src = apply(fnToString, f, []); } catch {}
    if (StringPrototypeStartsWith(src, 'class')) {
      let name = getOwnPropertyDescriptor(f, 'name') !== undefined ? stringProp(f, 'name') : '';
      if (name === '') name = '(anonymous)';
      const parent = getPrototypeOf(f);
      const superName = parent !== null && typeof parent === 'function' ? stringProp(parent, 'name') : '';
      return '[class ' + name + (superName !== '' ? ' extends ' + superName : '') + ']';
    }
    let kind = 'Function';
    const tag = f[SymbolToStringTag];
    if (tag === 'AsyncFunction' || tag === 'GeneratorFunction' || tag === 'AsyncGeneratorFunction') kind = tag;
    const name = stringProp(f, 'name');
    return name === '' ? '[' + kind + ' (anonymous)]' : '[' + kind + ': ' + name + ']';
  }
  // an own data property's value: undefined for an accessor, which is not called, a missing property, and when
  // asking throws (a revoked proxy)
  function ownData(o, k) {
    let d;
    try { d = getOwnPropertyDescriptor(o, k); } catch { return undefined; }
    return d !== undefined && ObjectPrototypeHasOwnProperty(d, 'value') ? d.value : undefined;
  }
  // A function in the display form, as Vitest's failure message prints one: [Function save], [Function] without a
  // name, and AsyncFunction, GeneratorFunction or AsyncGeneratorFunction in place of Function for those kinds; a
  // class reads as a function (Vitest's [Function Foo]). Its own properties are left out, as equality compares a
  // function by identity. The name is an own name that holds a string, and the kind the first Symbol.toStringTag
  // on its prototype chain; neither getter is called, and a proxy that cannot be asked reads [Function]. The walk
  // stops at a proxy, so a proxied function prints as Function and only its name trap runs, as before (#2834)
  function displayFunction(f) {
    const name = ownData(f, 'name');
    let kind = 'Function', o = f;
    for (let i = 0; i < 32 && o !== null && (ownKeyKinds(o) & PROXY_KEYS) === 0; i++) {
      let d;
      try { d = getOwnPropertyDescriptor(o, SymbolToStringTag); } catch { break; }
      if (d !== undefined) {
        const tag = ObjectPrototypeHasOwnProperty(d, 'value') ? d.value : undefined;
        if (tag === 'AsyncFunction' || tag === 'GeneratorFunction' || tag === 'AsyncGeneratorFunction') kind = tag;
        break;
      }
      try { o = getPrototypeOf(o); } catch { break; }
    }
    return typeof name === 'string' && name !== '' ? '[' + kind + ' ' + name + ']' : '[' + kind + ']';
  }
  function renderError(e, depth, consoleForm) {
    let stack = stringProp(e, 'stack');
    if (stack === '') {
      const name = e.name === undefined ? 'Error' : stringProp(e, 'name');
      const message = stringProp(e, 'message');
      stack = name === '' ? message : message === '' ? name : name + ': ' + message;
    }
    if (!StringPrototypeIncludes(stack, '\n    at')) stack = '[' + stack + ']';
    let multi = StringPrototypeIncludes(stack, '\n');
    if (depth >= DEPTH) return { text: stack, multi };
    const skip = [];
    const own = ['name', 'message', 'stack'];
    for (let i = 0; i < own.length; i++) {
      const k = own[i];
      if (ObjectPrototypeHasOwnProperty(e, k)) {
        const v = stringProp(e, k);
        if (v !== '' && StringPrototypeIncludes(stack, v)) append(skip, k);
      }
    }
    const p = properties(e, depth, consoleForm, skip, false);
    multi = multi || p.multi;
    if ('cause' in e && !ObjectPrototypePropertyIsEnumerable(e, 'cause')) {
      const r = render(e.cause, true, depth + 1, consoleForm);
      multi = multi || r.multi;
      append(p.entries, '[cause]: ' + r.text);
    }
    if (isArray(e.errors) && !ObjectPrototypePropertyIsEnumerable(e, 'errors')) {
      const r = render(e.errors, true, depth + 1, consoleForm);
      multi = multi || r.multi;
      append(p.entries, '[errors]: ' + r.text);
    }
    return { text: p.entries.length > 0 ? join(stack, '{', '}', p.entries, multi) : stack, multi };
  }
  // a property's value, or UNREADABLE when reading it throws
  const UNREADABLE = {};
  const tryGet = (o, k) => { try { return o[k]; } catch { return UNREADABLE; } };
  // An error in the display form, which is how the test library prints one in a failure message: its name, then
  // ": " and its message when it has one (as Vitest joins them), with no stack, then in braces what else the
  // library's equality compares of it: the own enumerable properties (never the stack, which it does not compare),
  // a name or message that is not a string (the name then reads Error), and an own cause or errors that is not
  // enumerable, labelled as console.log labels them. A string name or message that is an own enumerable property
  // is not repeated in the braces, as Node and Vitest leave it out, since the heading shows it and the commonest
  // error class sets its name that way; it is counted (SHOWING.hidden), and displayFull lists it, for the one
  // message where nothing else would show that the equality compared it. No part may turn a failed assertion into
  // a raised error: a property whose getter throws, or whose value cannot be printed (a revoked proxy), is left
  // out. Each part is read once, also when a getter changes the property it answers for. On one line, as the
  // display form prints every value (only an error's stack spreads the console form over several)
  function displayError(e, depth) {
    const name = tryGet(e, 'name'), message = tryGet(e, 'message');
    const n = typeof name === 'string' ? name : 'Error', m = typeof message === 'string' ? message : '';
    const head = m === '' ? n : n + ': ' + m;
    if (depth >= DEPTH) return { text: head, multi: false };
    const entries = [];
    // a part that cannot be printed is left out together with what it counted (SHOWING.hidden): only a heading the
    // message prints may ask for the second printing
    const add = (label, v) => {
      if (v === UNREADABLE) return;
      const counted = SHOWING.hidden;
      let text;
      try { text = render(v, true, depth + 1, false).text; } catch { SHOWING.hidden = counted; return; }
      append(entries, label + ': ' + text);
    };
    const keys = ObjectKeys(e);
    if (typeof name !== 'string' && !ArrayPrototypeIncludes(keys, 'name')) add('name', name);
    if (typeof message !== 'string' && !ArrayPrototypeIncludes(keys, 'message')) add('message', message);
    for (let i = 0; i < keys.length; i++) {
      const k = keys[i];
      if (k === 'stack') continue;
      const v = k === 'name' ? name : k === 'message' ? message : tryGet(e, k);
      if (!SHOWING.own && (k === 'name' || k === 'message') && typeof v === 'string') { SHOWING.hidden++; continue; }
      add(k, v);
    }
    // not a key the loop above printed: its getter may have made it non-enumerable since the keys were taken
    const ownHidden = (k) => !ArrayPrototypeIncludes(keys, k) && ObjectPrototypeHasOwnProperty(e, k) &&
      !ObjectPrototypePropertyIsEnumerable(e, k);
    if (ownHidden('cause')) add('[cause]', tryGet(e, 'cause'));
    if (ownHidden('errors')) add('[errors]', tryGet(e, 'errors'));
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
  function renderBuffer(v, kind, len, detached, depth, consoleForm) {
    if (depth >= DEPTH) return { text: '[' + kind + ']', multi: false };
    const entries = [];
    if (detached) {
      append(entries, '(detached)');
      append(entries, '[byteLength]: 0');
    } else {
      append(entries, '[Uint8Contents]: ' + formatBufferBytes(v, len));
      append(entries, '[byteLength]: ' + len);
    }
    const p = properties(v, depth, consoleForm, [], false);
    for (let i = 0; i < p.entries.length; i++) append(entries, p.entries[i]);
    return { text: join(kind, '{', '}', entries, p.multi), multi: p.multi };
  }
  // a list's own enumerable keys that are not indices (n.ownNamedKeys), and in the console form its symbol keys,
  // after its items (entries), as ownKeyKinds gave them (kinds; never a proxy's); whether one is multi-line
  function namedEntries(v, entries, depth, consoleForm, kinds) {
    let multi = false;
    const keys = (kinds & NAMED_KEYS) !== 0 ? n.ownNamedKeys(v) : [];
    for (let i = 0; i < keys.length; i++) {
      const r = render(v[keys[i]], true, depth + 1, consoleForm);
      multi = multi || r.multi;
      append(entries, keys[i] + ': ' + r.text);
    }
    if (consoleForm && (kinds & SYMBOL_KEYS) !== 0)
      multi = symbolEntries(v, enumerableSymbols(v), entries, depth, true) || multi;
    return multi;
  }
  function render(v, nested, depth, consoleForm) {
    const t = typeof v;
    if (t === 'symbol') return { text: apply(symToString, v, []), multi: false };
    if (t === 'string') return { text: nested ? quote(v) : v, multi: false };
    if (t === 'number') return { text: consoleForm && ObjectIs(v, -0) ? '-0' : StringCtor(v), multi: false };
    if (t === 'bigint') return { text: StringCtor(v) + 'n', multi: false };
    if (v === null || (t !== 'object' && t !== 'function')) return { text: StringCtor(v), multi: false };
    // (before any other test: a revoked proxy of a function is still a function, and Array.isArray throws on it)
    if (!consoleForm && t === 'function') return { text: displayFunction(v), multi: false };
    if (isArray(v)) {
      if (depth >= DEPTH) return { text: '[Array]', multi: false };
      let multi = false;
      const entries = [];
      for (let i = 0; i < v.length; i++) { const r = render(v[i], true, depth + 1, consoleForm); multi = multi || r.multi; append(entries, r.text); }
      // the console form lists the other own enumerable keys after the elements, as Node does; a proxy's, which only
      // its ownKeys trap could list, are left out, so printing one calls no trap it did not call before
      if (consoleForm) {
        const kinds = ownKeyKinds(v);
        if (kinds !== 0 && (kinds & PROXY_KEYS) === 0) multi = namedEntries(v, entries, depth, true, kinds) || multi;
      }
      if (entries.length === 0) return { text: '[]', multi: false };
      return { text: join('', '[', ']', entries, multi), multi };
    }
    if (isSet(v)) {
      if (depth >= DEPTH) return { text: '[Set]', multi: false };
      const items = [];
      apply(setForEach, v, [(x) => append(items, x)]);
      if (items.length === 0) return { text: 'Set(0) {}', multi: false };
      let multi = false;
      const entries = mapList(items, (x) => { const r = render(x, true, depth + 1, consoleForm); multi = multi || r.multi; return r.text; });
      return { text: join('Set(' + items.length + ')', '{', '}', entries, multi), multi };
    }
    if (isMap(v)) {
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
    const taTag = typedArrayTag(v);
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
      const kinds = ownKeyKinds(v);
      if (kinds !== 0) multi = namedEntries(v, entries, depth, consoleForm, kinds) || multi;
      const header = taTag + '(' + len + ')';
      return { text: entries.length === 0 ? header + ' []' : join(header, '[', ']', entries, multi), multi };
    }
    if (isArrayBuffer(v)) return renderBuffer(v, 'ArrayBuffer', abByteLength(v), abDetached(v), depth, consoleForm);
    if (isSharedArrayBuffer(v)) return renderBuffer(v, 'SharedArrayBuffer', sabByteLength(v), false, depth, consoleForm);
    if (isDataView(v)) {
      if (depth >= DEPTH) return { text: '[DataView]', multi: false };
      const byteLength = dvByteLength(v);
      const byteOffset = dvByteOffset(v);
      const buf = render(dvBuffer(v), true, depth + 1, consoleForm);
      const entries = [
        '[byteLength]: ' + byteLength,
        '[byteOffset]: ' + byteOffset,
        '[buffer]: ' + buf.text,
      ];
      const p = properties(v, depth, consoleForm, [], false);
      const multi = buf.multi || p.multi;
      for (let i = 0; i < p.entries.length; i++) append(entries, p.entries[i]);
      return { text: join('DataView', '{', '}', entries, multi), multi };
    }
    if (t === 'function') {
      const base = functionBase(v);
      if (depth >= DEPTH) return { text: base, multi: false };
      const p = properties(v, depth, consoleForm, [], false);
      return { text: p.entries.length > 0 ? join(base, '{', '}', p.entries, p.multi) : base, multi: p.multi };
    }
    if (ErrorIsError(v)) return consoleForm ? renderError(v, depth, consoleForm) : displayError(v, depth);
    if (depth >= DEPTH) return { text: '[Object]', multi: false };
    if (!consoleForm && SHOWING.named !== undefined) {
      const name = SHOWING.named(v, depth, DEPTH);
      if (name !== undefined) return { text: name, multi: false };
    }
    const p = properties(v, depth, consoleForm, [], !consoleForm && showsSymbols(v));
    return { text: p.entries.length === 0 ? '{}' : join('', '{', '}', p.entries, p.multi), multi: p.multi };
  }
  const inspect = (v) => { DEPTH = n.inspectDepth(); return render(v, false, 0, true).text; };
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

  // ---------------- console ----------------
  let groupDepth = 0;
  const counters = new Map(), timers = new Map();
  const prefix = () => StringPrototypeRepeat('  ', groupDepth);
  // each line with the console method that wrote it: a host that captures output (GocciaRunner's JSON report)
  // splits the streams by method
  function emit(method, line) {
    n.writeLine(groupDepth > 0 ? ArrayPrototypeJoin(StringPrototypeSplit(line, '\n'), '\n' + prefix()) : line, method);
  }
  const format = (args) => ArrayPrototypeJoin(mapList(args, inspect), ' ');
  const labelOf = (args) => (args.length >= 1 && args[0] !== undefined ? StringCtor(args[0]) : 'default');
  const elapsed = (start) => {
    const ms = n.performanceNow() - start;
    return StringCtor(MathRound(ms * 1000) / 1000);
  };
  const console = {
    log(...args) { emit('log', prefix() + format(args)); },
    warn(...args) { emit('warn', prefix() + 'Warning: ' + format(args)); },
    error(...args) { emit('error', prefix() + 'Error: ' + format(args)); },
    info(...args) { emit('info', prefix() + 'Info: ' + format(args)); },
    debug(...args) { emit('debug', prefix() + 'Debug: ' + format(args)); },
    dir(...args) { if (args.length >= 1) emit('dir', prefix() + inspect(args[0])); },
    assert(...args) {
      if (args.length === 0) { emit('assert', prefix() + 'Assertion failed'); return; }
      if (!args[0]) { let rest = ''; for (let i = 1; i < args.length; i++) rest += ' ' + inspect(args[i]); emit('assert', prefix() + 'Assertion failed:' + rest); }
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
      if (MapPrototypeHas(timers, label)) emit('timeLog', prefix() + label + ': ' + elapsed(MapPrototypeGet(timers, label)) + 'ms');
      else emit('timeLog', prefix() + "Timer '" + label + "' does not exist");
    },
    clear() {},
    group(...args) { if (args.length > 0) emit('group', prefix() + format(args)); groupDepth++; },
    groupCollapsed(...args) { if (args.length > 0) emit('groupCollapsed', prefix() + format(args)); groupDepth++; },
    groupEnd() { if (groupDepth > 0) groupDepth--; },
    trace(...args) { emit('trace', prefix() + 'Trace' + (args.length > 0 ? ': ' + format(args) : '')); },
    table(...args) { if (args.length >= 1) emit('table', prefix() + inspect(args[0])); }
  };
  hidden(G, 'console', console);
})
