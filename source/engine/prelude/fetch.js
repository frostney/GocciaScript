// Blob and File (File API), Headers, Response and fetch (Fetch Standard) for the CLI host. The engine has no
// ReadableStream, so a body is bytes held whole. Called once per realm with the global object, the host's natives (n)
// and the preludes' shared internals; declares the globals, which two deferred builds define on their first use (ADR
// 0269): Blob and File, then Headers, Response and fetch, whose build uses the first. Sets shared.cloneBlob for
// structuredClone.
(function (G, n, shared) {
  'use strict';
  const defineProperty = Object.defineProperty;
  const getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  const apply = Reflect.apply;
  const hidden = (o, k, v) => defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true });
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');
  const getter = (proto, k) => getOwnPropertyDescriptor(proto, k).get;
  const abByteLength = getter(ArrayBuffer.prototype, 'byteLength');
  const abResizable = getter(ArrayBuffer.prototype, 'resizable');
  const abDetached = getter(ArrayBuffer.prototype, 'detached');
  const sabByteLength = getter(SharedArrayBuffer.prototype, 'byteLength');
  const brand = (fn) => (v) => { try { apply(fn, v, []); return true; } catch { return false; } };
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into these interfaces
  const { TypeError, RangeError, String, Number, Promise, Uint8Array } = G;
  // a further realm of the host's (Goccia.HostAPI CreateHostRealm) has no fetch: the engine settles the first one's
  const isFurtherRealm = shared.furtherRealm === true;
  const NumberIsNaN = Number.isNaN, NumberIsFinite = Number.isFinite;
  const MathFloor = Math.floor, MathTrunc = Math.trunc, MathMax = Math.max, MathMin = Math.min, ownKeys = Reflect.ownKeys;
  const JSONParse = JSON.parse, JSONStringify = JSON.stringify, isView = ArrayBuffer.isView;
  const SymIterator = Symbol.iterator, SymToStringTag = Symbol.toStringTag;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeToLowerCase = uncurryThis(String.prototype.toLowerCase);
  const StringPrototypeToUpperCase = uncurryThis(String.prototype.toUpperCase);
  const StringPrototypeSlice = uncurryThis(String.prototype.slice);
  const DateNow = Date.now;
  const ArrayPrototypeSort = uncurryThis(Array.prototype.sort);
  // RegExp.prototype.exec that leaves RegExp.$1, lastMatch and the others as the script's last match set them (#2649)
  const RegExpPrototypeExec = n.regexpExec;
  const MapPrototypeForEach = uncurryThis(Map.prototype.forEach);
  const promiseResolve = Promise.resolve, promiseReject = Promise.reject;
  const PromiseResolve = (v) => apply(promiseResolve, Promise, [v]), PromiseReject = (e) => apply(promiseReject, Promise, [e]);
  const ObjectGetPrototypeOf = Object.getPrototypeOf, ObjectSetPrototypeOf = Object.setPrototypeOf;
  const TAP = ObjectGetPrototypeOf(Uint8Array.prototype), DVP = DataView.prototype;
  const TypedArrayPrototypeSet = uncurryThis(TAP.set);
  const taTag = uncurryThis(getter(TAP, SymToStringTag));
  const taBuffer = uncurryThis(getter(TAP, 'buffer')), taByteOffset = uncurryThis(getter(TAP, 'byteOffset'));
  const taByteLength = uncurryThis(getter(TAP, 'byteLength')), taLength = uncurryThis(getter(TAP, 'length'));
  const dvBuffer = uncurryThis(getter(DVP, 'buffer')), dvByteOffset = uncurryThis(getter(DVP, 'byteOffset'));
  const dvByteLength = uncurryThis(getter(DVP, 'byteLength'));
  // a typed array's or DataView's buffer, offset and length, read from its internal slots
  const viewBuffer = (v) => (taTag(v) !== undefined ? taBuffer(v) : dvBuffer(v));
  const viewOffset = (v) => (taTag(v) !== undefined ? taByteOffset(v) : dvByteOffset(v));
  const viewLength = (v) => (taTag(v) !== undefined ? taByteLength(v) : dvByteLength(v));
  // a Uint8Array over length bytes of buffer from offset, and a new one holding a copy of them (slice would look up
  // the species)
  const viewBytes = (buffer, offset, length) => new Uint8Array(buffer, offset, length);
  const copyBytes = (buffer, offset, length) => new Uint8Array(viewBytes(buffer, offset, length));
  const sliceBytes = (bytes, from, to) => copyBytes(taBuffer(bytes), taByteOffset(bytes) + from, to - from);
  // bytes a response took over as an ArrayBuffer of their own: the view's buffer when it covers all of it (every
  // body a response holds is its own: extractBody and clone copy, a network body is fresh), else a copy of its part
  const ownBuffer = (bytes) => (taByteOffset(bytes) === 0 && taByteLength(bytes) === apply(abByteLength, taBuffer(bytes), [])
    ? taBuffer(bytes) : taBuffer(sliceBytes(bytes, 0, taLength(bytes))));
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  // whether a type string has a character outside U+0020 to U+007E
  const nonPrintable = (s) => { for (let i = 0; i < s.length; i++) if (s[i] < ' ' || s[i] > '~') return true; return false; };
  const isAB = brand(abByteLength), isSAB = brand(sabByteLength);
  const MapCtor = Map, getPending = Map.prototype.get, savePending = Map.prototype.set, forgetPending = Map.prototype.delete;
  const IteratorProto = ObjectGetPrototypeOf(ObjectGetPrototypeOf([][SymIterator]()));
  const atobFn = G.atob, StringFromCharCode = String.fromCharCode;
  const StringPrototypeCharCodeAt = uncurryThis(String.prototype.charCodeAt);
  // IsCallable: typeof says "function", or "undefined" for a callable [[IsHTMLDDA]] object (B.3.6)
  const isCallable = (f) => typeof f === "function" || (typeof f === "undefined" && f !== undefined);
  // what web.js and url.js give: the deferred groups of TextEncoder and TextDecoder and of URL, and the helpers
  const lazy = n.lazy, force = lazy.force;
  const encodingGroup = shared.encodingGroup, urlGroup = shared.urlGroup;
  const interfaceObject = shared.interfaceObject, isDOMException = shared.isDOMException, webIDL = shared.webIDL;
  // modules.js's Web IDL conversions: DOMString and USVString (a Symbol is a TypeError), and a sequence from an iterable
  const toDOMString = shared.toDOMString, toUSVString = shared.toUSVString, sequenceOf = shared.sequenceOf;
  // and of a dictionary: its members read once each, in Web IDL's order
  const dictionary = shared.dictionary;


  // ---------------- Blob and File ----------------
  // a Blob's brand, a private field stamped on each Blob and File its constructor makes: structuredClone tests every
  // object it clones with it, without building the group
  let hasBlobBrand;
  class BrandStamp { constructor(o) { return o; } }
  class BlobBrand extends BrandStamp {
    #b;
    constructor(o) { super(o); }
    static { hasBlobBrand = (v) => isObject(v) && #b in v; }
  }
  // built on the first use of either, of structuredClone on a Blob or File, or of Headers, Response or fetch
  // (deferred set-up, ADR 0269), from what the lines above captured
  const blobGroup = lazy.group(() => {
    // the decoder Blob's text() uses, made with the TextDecoder build's class (forced here, inside this build)
    const encoding = force(encodingGroup);
    const decoder = new encoding.TextDecoder();
    const decode = (bytes) => encoding.decode(decoder, bytes);

    let blobBytes, blobType;   // a Blob's bytes and type, for the other interfaces
    // Web IDL: the arguments of new Blob(blobParts, options) convert, the parts first, before the new object is made
    // (NewTarget's prototype read) and before the constructor steps copy any buffer's bytes
    const BLOB_INIT = {};
    function convertBlobArgs(blobParts, options) {
      // the parts convert first, then the options (Web IDL argument order); buffer bytes are copied by the
      // constructor, after every part has converted
      const pieces = convertBlobParts(blobParts, 'Blob');
      const { type, native } = convertBlobPropertyBag(options, 'Blob', false);
      return { pieces, type, native };
    }
    // Web IDL sequence<BlobPart>: each part kept for the constructor, which copies the bytes. The iterator method is
    // read once and the sequence made through it; a part whose conversion throws ends it without closing the iterator,
    // as Web IDL's "create a sequence from an iterable" does
    function convertBlobParts(blobParts, what) {
      if (blobParts === undefined) return [];
      const method = isObject(blobParts) ? blobParts[SymIterator] : undefined;
      if (!isCallable(method)) throw new TypeError(`Failed to construct '${what}': The provided value cannot be converted to a sequence.`);
      return sequenceOf(blobParts, method, (part) => convertBlobPart(part, what), `construct '${what}'`);
    }
    function convertBlobPart(part, what) {
      const partBytes = blobBytes(part);
      if (partBytes !== undefined) return { __proto__: null, blob: partBytes };
      if (isObject(part) && isAB(part)) {
        if (apply(abResizable, part, [])) throw new TypeError(`Failed to construct '${what}': The provided ArrayBuffer value must not be resizable.`);
        return { __proto__: null, buffer: part };
      }
      if (isObject(part) && isView(part)) {
        const buffer = viewBuffer(part);
        if (isSAB(buffer)) throw new TypeError(`Failed to construct '${what}': The provided ArrayBufferView value must not be shared.`);
        if (isAB(buffer) && apply(abResizable, buffer, [])) throw new TypeError(`Failed to construct '${what}': The provided ArrayBufferView value must not be resizable.`);
        return { __proto__: null, view: part };
      }
      // USVString: the encoding turns a lone surrogate into U+FFFD, as converting first would
      return { __proto__: null, string: toDOMString(part) };
    }
    // Web IDL BlobPropertyBag, or FilePropertyBag (file): the members in Web IDL's order, the inherited endings and
    // type, then lastModified (a long long, undefined when absent)
    function convertBlobPropertyBag(options, what, file) {
      let type = '', native = false, lastModified;
      if (options !== undefined && options !== null) {
        if (!isObject(options)) throw new TypeError(`Failed to construct '${what}': The provided value is not of type '${file ? 'FilePropertyBag' : 'BlobPropertyBag'}'.`);
        const endings = options.endings;
        if (endings !== undefined) {
          const e = toDOMString(endings);
          if (e !== 'transparent' && e !== 'native')
            throw new TypeError(`Failed to construct '${what}': The provided value '${e}' is not a valid enum value of type EndingType.`);
          native = e === 'native';
        }
        const t = options.type;
        if (t !== undefined) type = toDOMString(t);
        if (file) {
          const lm = options.lastModified;
          if (lm !== undefined) lastModified = toLongLong(lm);
        }
      }
      if (nonPrintable(type)) type = '';
      else type = StringPrototypeToLowerCase(type);
      return { type, native, lastModified };
    }
    // Web IDL long long: ToNumber, then NaN and the infinities as 0, truncated, modulo 2^64 into the signed range
    const TWO_64 = 18446744073709551616, TWO_63 = 9223372036854775808;
    function toLongLong(v) {
      let x = +v;   // ToNumber: a BigInt or a Symbol is a TypeError
      if (!NumberIsFinite(x)) return 0;
      x = MathTrunc(x);
      if (x >= -TWO_63 && x < TWO_63) return x === 0 ? 0 : x;
      x -= MathFloor(x / TWO_64) * TWO_64;
      return x >= TWO_63 ? x - TWO_64 : x;
    }
    // line endings as LF (the File API's convert line endings to native, as GocciaScript has it)
    function nativeEndings(s) {
      let r = '';
      for (let i = 0; i < s.length; i++) {
        if (s[i] === '\r') { r += '\n'; if (i + 1 < s.length && s[i + 1] === '\n') i++; } else r += s[i];
      }
      return r;
    }
    class Blob {
      #bytes;
      #type;
      constructor(token = undefined, pieces = undefined, type = undefined, native = undefined) {
        // public construction comes through BlobCtor with the arguments converted; the prelude's own calls convert
        // here
        if (token !== BLOB_INIT) ({ pieces, type, native } = convertBlobArgs(token, pieces));
        // each part's bytes counted, the Blob's reserved at once (over the memory limit: the RangeError, before any
        // part is copied), then each part written into them
        const sizes = [];
        let size = 0;
        for (let i = 0; i < pieces.length; i++) {
          const p = pieces[i];
          let len;
          if (p.blob !== undefined) len = taLength(p.blob);
          else if (p.buffer !== undefined) len = apply(abDetached, p.buffer, []) ? 0 : apply(abByteLength, p.buffer, []);
          else if (p.view !== undefined) {
            const v = p.view, buffer = viewBuffer(v);
            len = isAB(buffer) && apply(abDetached, buffer, []) ? 0 : viewLength(v);
          } else {
            if (native) p.string = nativeEndings(p.string);
            len = n.utf8Length(p.string);
          }
          append(sizes, len);
          size += len;
        }
        const bytes = new Uint8Array(size);
        let at = 0;
        for (let i = 0; i < pieces.length; i++) {
          const p = pieces[i];
          if (sizes[i] > 0) {
            if (p.blob !== undefined) TypedArrayPrototypeSet(bytes, p.blob, at);
            else if (p.buffer !== undefined) TypedArrayPrototypeSet(bytes, new Uint8Array(p.buffer), at);
            else if (p.view !== undefined) TypedArrayPrototypeSet(bytes, viewBytes(viewBuffer(p.view), viewOffset(p.view), viewLength(p.view)), at);
            else n.utf8Write(p.string, bytes, at);
          }
          at += sizes[i];
        }
        this.#bytes = bytes;
        this.#type = type;
        new BlobBrand(this);
      }
      static #check(b, what) {
        if (!isObject(b) || !(#bytes in b)) throw new TypeError(`Failed to execute '${what}' on 'Blob': Illegal invocation`);
      }
      get size() { Blob.#check(this, 'size'); return taLength(this.#bytes); }
      get type() { Blob.#check(this, 'type'); return this.#type; }
      slice(start = undefined, end = undefined, contentType = undefined) {
        Blob.#check(this, 'slice');
        const len = taLength(this.#bytes);
        const rel = (v, d) => {
          if (v === undefined) return d;
          // Web IDL [Clamp] long long: ToNumber (a BigInt or a Symbol is a TypeError), clamped, then rounded to the
          // nearest integer, ties to even
          let x = +v;
          if (NumberIsNaN(x)) x = 0;
          else if (NumberIsFinite(x)) {
            const f = MathFloor(x), diff = x - f;
            x = diff > 0.5 ? f + 1 : diff < 0.5 ? f : (f % 2 === 0 ? f : f + 1);
          }
          return x < 0 ? MathMax(len + x, 0) : MathMin(x, len);
        };
        const from = rel(start, 0), to = rel(end, len);
        let type = contentType === undefined ? '' : toDOMString(contentType);
        type = nonPrintable(type) ? '' : StringPrototypeToLowerCase(type);
        const b = new Blob();
        b.#bytes = sliceBytes(this.#bytes, from, MathMax(from, to));
        b.#type = type;
        return b;
      }
      text() {
        try { Blob.#check(this, 'text'); } catch (e) { return PromiseReject(e); }
        return PromiseResolve(decode(this.#bytes));
      }
      arrayBuffer() {
        try { Blob.#check(this, 'arrayBuffer'); } catch (e) { return PromiseReject(e); }
        return PromiseResolve(taBuffer(sliceBytes(this.#bytes, 0, taLength(this.#bytes))));
      }
      bytes() {
        try { Blob.#check(this, 'bytes'); } catch (e) { return PromiseReject(e); }
        return PromiseResolve(sliceBytes(this.#bytes, 0, taLength(this.#bytes)));
      }
      static {
        blobBytes = (b) => (isObject(b) && #bytes in b ? b.#bytes : undefined);
        blobType = (b) => b.#type;
      }
    }
    defineProperty(Blob.prototype, SymToStringTag, { __proto__: null, value: 'Blob', configurable: true });
    webIDL(Blob, ['size', 'type', 'slice', 'text', 'arrayBuffer', 'bytes']);

    // ---------------- File ----------------
    // a Blob with a name and a last-modified time (File API, the File interface); public construction comes through
    // FileCtor with the arguments converted, as Blob's does
    let fileName, fileLastModified;
    class File extends Blob {
      #name;
      #lastModified;
      constructor(token, pieces, type, native, name, lastModified) {
        if (token !== BLOB_INIT) throw new TypeError("Failed to construct 'File': Illegal constructor");
        super(BLOB_INIT, pieces, type, native);
        this.#name = name;
        // the constructor steps' default, taken once the parts are processed
        this.#lastModified = lastModified === undefined ? DateNow() : lastModified;
      }
      static #check(f, what) {
        if (!isObject(f) || !(#name in f)) throw new TypeError(`Failed to execute '${what}' on 'File': Illegal invocation`);
      }
      get name() { File.#check(this, 'name'); return this.#name; }
      get lastModified() { File.#check(this, 'lastModified'); return this.#lastModified; }
      static {
        fileName = (f) => (isObject(f) && #name in f ? f.#name : undefined);
        fileLastModified = (f) => f.#lastModified;
      }
    }
    defineProperty(File.prototype, SymToStringTag, { __proto__: null, value: 'File', configurable: true });
    webIDL(File, ['name', 'lastModified']);

    // Blob's and File's interface objects (Web IDL), built with the shared helper from web.js so argument conversion
    // runs before NewTarget.prototype is read and File's interface object inherits from Blob's.
    const BlobCtor = interfaceObject(Blob, 'Blob', 0, (args) => {
      const c = convertBlobArgs(args.length > 0 ? args[0] : undefined, args.length > 1 ? args[1] : undefined);
      return [BLOB_INIT, c.pieces, c.type, c.native];
    });
    // new File(fileBits, fileName, options): fileBits and fileName are required; the last-modified time the options give,
    // or the current time
    const FileCtor = interfaceObject(File, 'File', 2, (args) => {
      if (args.length < 2) throw new TypeError(`Failed to construct 'File': 2 arguments required, but only ${args.length} present.`);
      if (args[0] === undefined) throw new TypeError("Failed to construct 'File': The provided value cannot be converted to a sequence.");
      const pieces = convertBlobParts(args[0], 'File');
      const name = toUSVString(args[1]);
      const o = convertBlobPropertyBag(args.length > 2 ? args[2] : undefined, 'File', true);
      return [BLOB_INIT, pieces, o.type, o.native, name, o.lastModified];
    }, BlobCtor);
    // structuredClone's serialization of a Blob or File (File API): a new one of this realm, built through the
    // interface captured here (so a script that deletes the global does not stop it), with a copy of the bytes and the
    // type, and a File's name and last-modified time; undefined for any other value
    const cloneBlob = (v) => {
      const bytes = blobBytes(v);
      if (bytes === undefined) return undefined;
      const pieces = [{ __proto__: null, blob: bytes }];
      const name = fileName(v);
      if (name !== undefined) return new File(BLOB_INIT, pieces, blobType(v), false, name, fileLastModified(v));
      return new Blob(BLOB_INIT, pieces, blobType(v), false);
    };
    lazy.resolve(G, 'Blob', BlobCtor);
    lazy.resolve(G, 'File', FileCtor);
    return { __proto__: null, Blob, BLOB_INIT, blobBytes, blobType, decode, cloneBlob };
  });

  // ---------------- Headers, Response and fetch ----------------
  // built on the first use of one of them (deferred set-up, ADR 0269), from what the lines above captured; the
  // network's settle function is registered by the build, as no request can start before it
  const fetchGroup = lazy.group(() => {
    // the Blob build's class and internals, the TextEncoder build's encoder and URL's accessors (each forced here, inside
    // this build)
    const { Blob, BLOB_INIT, blobBytes, blobType, decode } = force(blobGroup);
    const encoding = force(encodingGroup);
    const encoder = new encoding.TextEncoder();
    const utf8 = (s) => encoding.encode(encoder, s);
    const url = force(urlGroup);
    const URLCtor = url.URL, urlHref = url.href, urlProtocol = url.protocol;
    const isURLSearchParams = url.isURLSearchParams, searchParamsToString = url.searchParamsToString;

    // ---------------- Headers ----------------
    const TOKEN = /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/;
    // a header value without its leading and trailing HTTP whitespace
    const isHTTPSpace = (c) => c === '\t' || c === '\n' || c === '\r' || c === ' ';
    const normalizeValue = (value) => {
      const v = String(value);
      let a = 0, b = v.length;
      while (a < b && isHTTPSpace(v[a])) a++;
      while (b > a && isHTTPSpace(v[b - 1])) b--;
      // Not copied here. The engine's slice shares v's characters when v is one flat string and at least 32 are kept,
      // so such a value keeps all of v alive: one trimmed out of megabytes of whitespace holds them.
      return a === 0 && b === v.length ? v : StringPrototypeSlice(v, a, b);
    };
    // Web IDL ByteString: ToString (a Symbol is a TypeError), then every code unit at most U+00FF. The scan is the
    // native RegExp's, as a loop in the prelude makes a large header value slow; its match leaves the script's
    // RegExp.$1 and lastMatch alone (n.regexpExec, #2649)
    const NON_BYTE = /[^\x00-\xff]/;
    const byteString = (v, what) => {
      if (typeof v === 'symbol') throw new TypeError(`Failed to ${what}: a Symbol cannot be converted to a ByteString`);
      const s = String(v);
      if (RegExpPrototypeExec(NON_BYTE, s) !== null)
        throw new TypeError(`Failed to ${what}: the value contains a character greater than 255`);
      return s;
    };
    // WHATWG Fetch, a header value: no NUL, CR or LF once normalized
    const BAD_VALUE = /[\x00\r\n]/;
    // a header list's index of name, or -1
    const findHeader = (list, k) => { for (let i = 0; i < list.length; i++) if (list[i][0] === k) return i; return -1; };
    // the list without the entries of name, after index keep
    const withoutHeader = (list, k, keep) => {
      const r = [];
      for (let i = 0; i < list.length; i++) if (i <= keep || list[i][0] !== k) append(r, list[i]);
      return r;
    };
    // WHATWG Fetch, get: the values of name, in order, joined by ", "; null when there are none
    const combinedValue = (list, k) => {
      let r = null;
      for (let i = 0; i < list.length; i++) if (list[i][0] === k) r = r === null ? list[i][1] : r + ', ' + list[i][1];
      return r;
    };
    // WHATWG Fetch, sort and combine: the names in order, each with its combined value, except that each set-cookie
    // value is a pair of its own
    const sortAndCombine = (list) => {
      const names = [];
      for (let i = 0; i < list.length; i++) if (findHeader(names, list[i][0]) < 0) append(names, [list[i][0]]);
      ArrayPrototypeSort(names, (a, b) => (a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0));
      const r = [];
      for (let i = 0; i < names.length; i++) {
        const k = names[i][0];
        if (k === 'set-cookie') {
          for (let j = 0; j < list.length; j++) if (list[j][0] === k) append(r, [k, list[j][1]]);
        } else append(r, [k, combinedValue(list, k)]);
      }
      return r;
    };
    // the list a request sends: one field per name, in the order the names first appear, its values combined
    const combinedList = (list) => {
      const r = [];
      for (let i = 0; i < list.length; i++) {
        const at = findHeader(r, list[i][0]);
        if (at >= 0) r[at][1] += ', ' + list[i][1]; else append(r, [list[i][0], list[i][1]]);
      }
      return r;
    };
    const KEYS = 0, VALUES = 1, ENTRIES = 2;
    let newHeadersIterator;
    let headersList, headersAppend, headersSet, headersGet, headersHas, headersCopy, headersInit, guardedHeaders, makeImmutable,
      isHeadersObject;
    class Headers {
      #list = [];   // [lower-cased name, value], in insertion order
      #guard = 'none';   // WHATWG Fetch: "none", "response" or "immutable"
      constructor(init = undefined) {
        // HeadersInit is not nullable: only undefined (an omitted argument) is no init
        if (init !== undefined) this.#fill(Headers.#convert(init, "construct 'Headers'"));
      }
      // Web IDL's conversion of a HeadersInit, which a Response's and a request's init convert too: the name/value pairs.
      // what names the call in the messages ("construct 'Headers'")
      static #convert(init, what) {
        if (!isObject(init)) throw new TypeError(`Failed to ${what}: The provided value is not of type '(record<ByteString, ByteString> or sequence<sequence<ByteString>>)'.`);
        // a Headers init converts through its iterator like any other object: HeadersInit has no Headers member
        // Web IDL union conversion: the iterator method read once, a sequence when there is one, a record otherwise;
        // the whole init converted (every ByteString, every getter) before any header is filled in
        const pairs = [];
        const method = init[SymIterator];
        if (method !== undefined && method !== null) {
          if (typeof method !== 'function') throw new TypeError(`Failed to ${what}: the value's @@iterator is not callable`);
          const toByteString = (v) => byteString(v, what);
          // sequence<ByteString>: an object with an iterator, not a string spread into characters
          const toPair = (pair) => {
            if (!isObject(pair)) throw new TypeError(`Failed to ${what}: a header pair is not a sequence`);
            const inner = pair[SymIterator];
            if (typeof inner !== 'function') throw new TypeError(`Failed to ${what}: a header pair is not a sequence`);
            return sequenceOf(pair, inner, toByteString, what);
          };
          const outer = sequenceOf(init, method, toPair, what);
          for (let i = 0; i < outer.length; i++) append(pairs, outer[i]);
        } else {
          // record<ByteString, ByteString>: the own enumerable keys in property order, a Symbol key a TypeError
          const keys = ownKeys(init);
          for (let i = 0; i < keys.length; i++) {
            const key = keys[i];
            const d = getOwnPropertyDescriptor(init, key);
            if (d === undefined || !d.enumerable) continue;
            const name = byteString(key, what);
            append(pairs, [name, byteString(init[key], what)]);
          }
        }
        return pairs;
      }
      // WHATWG Fetch, fill, with the init converted: each pair exactly two items, then appended (both elements are
      // already ByteStrings)
      #fill(pairs) {
        for (let i = 0; i < pairs.length; i++) {
          if (pairs[i].length !== 2) throw new TypeError("Failed to construct 'Headers': Invalid value");
          this.#appendBytes(pairs[i][0], pairs[i][1], 'append');
        }
      }
      static #check(h, what) {
        if (!isObject(h) || !(#list in h)) throw new TypeError(`Failed to execute '${what}' on 'Headers': Illegal invocation`);
      }
      // Web IDL: an operation called with fewer arguments than it requires throws before it converts any (after the
      // check of this)
      static #arity(what, required, given) {
        return new TypeError(`Failed to execute '${what}' on 'Headers': ${required} argument${required === 1 ? '' : 's'} required, but only ${given} present.`);
      }
      // WHATWG Fetch, validate, once the name and value are checked: immutable headers refuse every change, and a
      // response's headers ignore a forbidden response-header name
      #allows(k, what) {
        if (this.#guard === 'immutable') throw new TypeError(`Failed to execute '${what}' on 'Headers': Headers are immutable`);
        return !(this.#guard === 'response' && (k === 'set-cookie' || k === 'set-cookie2'));
      }
      static #checkName(k, what) {
        if (RegExpPrototypeExec(TOKEN, k) === null) throw new TypeError(`Failed to execute '${what}' on 'Headers': Invalid name`);
        return StringPrototypeToLowerCase(k);
      }
      static #name(name, what) {
        return Headers.#checkName(byteString(name, `execute '${what}' on 'Headers'`), what);
      }
      static #value(value, what) {
        const v = normalizeValue(value);
        if (RegExpPrototypeExec(BAD_VALUE, v) !== null) throw new TypeError(`Failed to execute '${what}' on 'Headers': Invalid value`);
        return v;
      }
      #appendBytes(n, w, what) {
        const k = Headers.#checkName(n, what), v = Headers.#value(w, what);
        if (!this.#allows(k, what)) return;
        append(this.#list, [k, v]);
      }
      // Web IDL converts both arguments (ByteString) before the operation checks either; no destructuring, which would
      // run the array iterator a script can replace
      #append(name, value, what) {
        const where = `execute '${what}' on 'Headers'`;
        const n = byteString(name, where), w = byteString(value, where);
        this.#appendBytes(n, w, what);
      }
      #set(name, value) {
        const where = "execute 'set' on 'Headers'";
        const n = byteString(name, where), w = byteString(value, where);
        const k = Headers.#checkName(n, 'set'), v = Headers.#value(w, 'set');
        if (!this.#allows(k, 'set')) return;
        const at = findHeader(this.#list, k);
        if (at >= 0) { this.#list[at][1] = v; this.#list = withoutHeader(this.#list, k, at); }
        else append(this.#list, [k, v]);
      }
      #get(name) {
        return combinedValue(this.#list, Headers.#name(name, 'get'));
      }
      append(name, value) {
        Headers.#check(this, 'append');
        if (arguments.length < 2) throw Headers.#arity('append', 2, arguments.length);
        this.#append(name, value, 'append');
      }
      delete(name) {
        Headers.#check(this, 'delete');
        if (arguments.length < 1) throw Headers.#arity('delete', 1, 0);
        const k = Headers.#name(name, 'delete');
        if (!this.#allows(k, 'delete')) return;
        this.#list = withoutHeader(this.#list, k, -1);
      }
      get(name) {
        Headers.#check(this, 'get');
        if (arguments.length < 1) throw Headers.#arity('get', 1, 0);
        return this.#get(name);
      }
      getSetCookie() {
        Headers.#check(this, 'getSetCookie');
        const r = [], list = this.#list;
        for (let i = 0; i < list.length; i++) if (list[i][0] === 'set-cookie') append(r, list[i][1]);
        return r;
      }
      has(name) {
        Headers.#check(this, 'has');
        if (arguments.length < 1) throw Headers.#arity('has', 1, 0);
        return findHeader(this.#list, Headers.#name(name, 'has')) >= 0;
      }
      set(name, value) {
        Headers.#check(this, 'set');
        if (arguments.length < 2) throw Headers.#arity('set', 2, arguments.length);
        this.#set(name, value);
      }
      forEach(callback, thisArg = undefined) {
        Headers.#check(this, 'forEach');
        if (arguments.length < 1) throw Headers.#arity('forEach', 1, 0);
        if (typeof callback !== 'function') throw new TypeError("Failed to execute 'forEach' on 'Headers': The callback provided as parameter 1 is not a function.");
        // Web IDL, forEach of a pair iterable: the pairs are read again after each call, so changes the callback makes
        // are seen
        for (let i = 0; ; i++) {
          const pairs = sortAndCombine(this.#list);
          if (i >= pairs.length) return;
          apply(callback, thisArg, [pairs[i][1], pairs[i][0], this]);
        }
      }
      entries() { Headers.#check(this, 'entries'); return newHeadersIterator(this, ENTRIES); }
      keys() { Headers.#check(this, 'keys'); return newHeadersIterator(this, KEYS); }
      values() { Headers.#check(this, 'values'); return newHeadersIterator(this, VALUES); }
      static {
        headersList = (h) => h.#list;
        isHeadersObject = (v) => isObject(v) && #list in v;
        headersAppend = (h, name, value) => h.#append(name, value, 'append');
        headersSet = (h, name, value) => h.#set(name, value);
        headersGet = (h, name) => h.#get(name);
        headersHas = (h, name) => findHeader(h.#list, Headers.#name(name, 'has')) >= 0;
        // a new Headers holding a copy of h's list, as Response's clone copies a header list
        headersCopy = (h) => {
          const c = new Headers(), l = h.#list;
          for (let i = 0; i < l.length; i++) append(c.#list, [l[i][0], l[i][1]]);
          c.#guard = h.#guard;
          return c;
        };
        // a HeadersInit converted (Web IDL), and a new Headers with guard, filled from such pairs as that guard allows
        headersInit = (init, what) => Headers.#convert(init, what);
        guardedHeaders = (guard, pairs) => {
          const h = new Headers();
          h.#guard = guard;
          if (pairs !== undefined) h.#fill(pairs);
          return h;
        };
        makeImmutable = (h) => { h.#guard = 'immutable'; };
      }
    }
    hidden(Headers.prototype, SymIterator, Headers.prototype.entries);

    // Web IDL, default iterator objects of a pair iterable: each next() reads the pairs again and returns the one at the
    // iterator's index, so changes made while iterating are seen. Their prototype is the Headers Iterator prototype,
    // whose prototype is %IteratorPrototype%
    class HeadersIterator {
      #target;
      #kind;
      #index = 0;
      constructor(target, kind) { this.#target = target; this.#kind = kind; }
      next() {
        if (!isObject(this) || !(#target in this)) throw new TypeError("Failed to execute 'next' on 'Headers Iterator': Illegal invocation");
        const pairs = sortAndCombine(headersList(this.#target));
        if (this.#index >= pairs.length) return { value: undefined, done: true };
        const pair = pairs[this.#index];
        this.#index++;
        const kind = this.#kind;
        return { value: kind === KEYS ? pair[0] : kind === VALUES ? pair[1] : [pair[0], pair[1]], done: false };
      }
    }
    const HeadersIteratorPrototype = HeadersIterator.prototype;
    delete HeadersIteratorPrototype.constructor;
    ObjectSetPrototypeOf(HeadersIteratorPrototype, IteratorProto);
    defineProperty(HeadersIteratorPrototype, 'next', { __proto__: null, enumerable: true });
    defineProperty(HeadersIteratorPrototype, SymToStringTag, { __proto__: null, value: 'Headers Iterator', configurable: true });
    newHeadersIterator = (target, kind) => new HeadersIterator(target, kind);
    defineProperty(Headers.prototype, SymToStringTag, { __proto__: null, value: 'Headers', configurable: true });
    webIDL(Headers, ['append', 'delete', 'get', 'getSetCookie', 'has', 'set', 'forEach', 'entries', 'keys', 'values']);
    // what console.js prints for a Headers: each name once, in the order it first came, with its values joined with
    // ', ', as Node's util.inspect.custom of Headers prints them (console.js's VIEW_HEADERS)
    if (shared.consoleView !== undefined) shared.consoleView('Headers', isHeadersObject, (h) => [2, combinedList(headersList(h))]);

    // ---------------- Response ----------------
    // a body: its bytes and the content type it implies. A response's bytes are a copy of its own. A request's (sent)
    // are what fetchStart copies, once, before any script runs: a view of the caller's buffer or of a Blob's bytes, or
    // the text as a string, which fetchStart encodes as UTF-8 (a copy here would hold the body a second time)
    function extractBody(body, sent = false) {
      if (body === null || body === undefined) return { bytes: null, type: null };
      const bb = blobBytes(body);
      if (bb !== undefined) return { bytes: sent ? bb : sliceBytes(bb, 0, taLength(bb)), type: blobType(body) === '' ? null : blobType(body) };
      const takeBytes = sent ? viewBytes : copyBytes;
      // Web IDL, get a copy of the bytes held by the buffer source: none for a detached buffer, which a getter of a
      // later member may have detached after the body converted
      if (isAB(body)) return { bytes: apply(abDetached, body, []) ? new Uint8Array(0) : takeBytes(body, 0, apply(abByteLength, body, [])), type: null };
      if (isView(body)) {
        const buffer = viewBuffer(body);
        return { bytes: isAB(buffer) && apply(abDetached, buffer, []) ? new Uint8Array(0) : takeBytes(buffer, viewOffset(body), viewLength(body)), type: null };
      }
      const takeText = (s) => (sent ? s : utf8(s));
      if (isURLSearchParams(body)) return { bytes: takeText(searchParamsToString(body)), type: 'application/x-www-form-urlencoded;charset=UTF-8' };
      // USVString: the encoding turns a lone surrogate into U+FFFD, as converting first would
      return { bytes: takeText(toDOMString(body)), type: 'text/plain;charset=UTF-8' };
    }
    // HTTP's reason-phrase, for a ByteString: HTAB, SP, VCHAR and obs-text, so no control character but HTAB and no DEL
    const isReasonPhrase = (s) => {
      for (let i = 0; i < s.length; i++) if ((s[i] < '\x20' && s[i] !== '\t') || s[i] === '\x7f') return false;
      return true;
    };
    // Web IDL unsigned short (no extended attribute): ToNumber, which unary plus is (a BigInt or a Symbol is a TypeError),
    // then NaN and the infinities 0, truncated and taken modulo 2^16. The bitwise and does the rest: its ToInt32
    // truncates modulo 2^32, of which 2^16 is a factor
    const toUnsignedShort = (v) => (typeof v === 'number' ? v : +v) & 65535;
    // Web IDL BodyInit, (Blob or BufferSource or FormData or URLSearchParams or USVString) as GocciaScript has no
    // FormData or ReadableStream: one of the objects as it is, anything else its string (a DOMString here, as encoding
    // it in UTF-8 replaces each lone surrogate with U+FFFD as the USVString would). A BufferSource has neither
    // [AllowResizable] nor [AllowShared], so a resizable buffer and a view of one or of a SharedArrayBuffer are a
    // TypeError, as Blob's parts are; a SharedArrayBuffer itself is no BufferSource, so it converts as a string
    const toBodyInit = (v, what) => {
      if (typeof v === 'string' || blobBytes(v) !== undefined || isURLSearchParams(v)) return v;
      if (isObject(v) && isAB(v)) {
        if (apply(abResizable, v, [])) throw new TypeError(`Failed to ${what}: The provided ArrayBuffer value must not be resizable.`);
        return v;
      }
      if (isObject(v) && isView(v)) {
        const buffer = viewBuffer(v);
        if (isSAB(buffer)) throw new TypeError(`Failed to ${what}: The provided ArrayBufferView value must not be shared.`);
        if (apply(abResizable, buffer, [])) throw new TypeError(`Failed to ${what}: The provided ArrayBufferView value must not be resizable.`);
        return v;
      }
      return toDOMString(v);
    };
    // Web IDL ResponseInit: headers (HeadersInit), status (unsigned short) and statusText (ByteString), in that order,
    // each read once and converted before the next. Written out rather than made with shared.dictionary: every new
    // Response converts one, and the generic loop's keyed reads and calls made a construction with an init run 2.5%
    // more instructions
    const NO_RESPONSE_INIT = { __proto__: null, headers: undefined, status: undefined, statusText: undefined };
    const responseInit = (v, what) => {
      if (v === undefined || v === null) return NO_RESPONSE_INIT;
      if (!isObject(v)) throw new TypeError(`Failed to ${what}: The provided value is not of type 'ResponseInit'.`);
      let headers = v.headers;
      if (headers !== undefined) headers = headersInit(headers, what);
      let status = v.status;
      if (status !== undefined) status = toUnsignedShort(status);
      let statusText = v.statusText;
      if (statusText !== undefined) statusText = byteString(statusText, what);
      return { __proto__: null, headers, status, statusText };
    };
    let makeResponse;
    class Response {
      #status = 200;
      #statusText = '';
      #headers;
      #body = null;    // Uint8Array or null
      #used = false;
      #type = 'default';
      #url = '';
      #redirected = false;
      constructor(body = null, init = undefined) {
        // Web IDL converts the arguments in order before the constructor's steps: the body (BodyInit?), then init
        // (ResponseInit)
        if (body !== null) body = toBodyInit(body, "construct 'Response'");
        Response.#initialize(this, responseInit(init, "construct 'Response'"), "construct 'Response'");
        if (body !== null) {
          const status = this.#status;
          if (status === 101 || status === 204 || status === 205 || status === 304)
            throw new TypeError("Failed to construct 'Response': Response with null body status cannot have body");
          const b = extractBody(body);
          this.#body = b.bytes;
          if (b.type !== null && !headersHas(this.#headers, 'content-type')) headersSet(this.#headers, 'content-type', b.type);
        }
      }
      static #check(r, what) {
        if (!isObject(r) || !(#status in r)) throw new TypeError(`Failed to execute '${what}' on 'Response': Illegal invocation`);
      }
      // WHATWG Fetch, initialize a response, with init converted (o): the status a RangeError outside 200 to 599, then
      // the status text a TypeError unless it is a reason-phrase, then the headers filled in, whose errors come last
      static #initialize(r, o, what) {
        const status = o.status === undefined ? 200 : o.status;
        if (status < 200 || status > 599)
          throw new RangeError(`Failed to ${what}: The status provided (${status}) is outside the range [200, 599].`);
        const statusText = o.statusText === undefined ? '' : o.statusText;
        if (!isReasonPhrase(statusText)) throw new TypeError(`Failed to ${what}: Invalid statusText`);
        r.#status = status;
        r.#statusText = statusText;
        r.#headers = guardedHeaders('response', o.headers);
      }
      get status() { Response.#check(this, 'status'); return this.#status; }
      get statusText() { Response.#check(this, 'statusText'); return this.#statusText; }
      get ok() { Response.#check(this, 'ok'); return this.#status >= 200 && this.#status <= 299; }
      get headers() { Response.#check(this, 'headers'); return this.#headers; }
      get type() { Response.#check(this, 'type'); return this.#type; }
      get url() { Response.#check(this, 'url'); return this.#url; }
      get redirected() { Response.#check(this, 'redirected'); return this.#redirected; }
      get bodyUsed() { Response.#check(this, 'bodyUsed'); return this.#used; }
      get body() { Response.#check(this, 'body'); return null; }
      // the body's bytes, taken: a used body is never read again (clone refuses it too), so the response lets go of them
      #consume(what) {
        Response.#check(this, what);
        if (this.#used) throw new TypeError(`Failed to execute '${what}' on 'Response': body stream already read`);
        this.#used = true;
        const bytes = this.#body;
        this.#body = null;
        return bytes === null ? new Uint8Array(0) : bytes;
      }
      text() { try { return PromiseResolve(decode(this.#consume('text'))); } catch (e) { return PromiseReject(e); } }
      json() {
        try { const t = decode(this.#consume('json')); return PromiseResolve(JSONParse(t)); }
        catch (e) { return PromiseReject(e); }
      }
      arrayBuffer() { try { return PromiseResolve(ownBuffer(this.#consume('arrayBuffer'))); } catch (e) { return PromiseReject(e); } }
      bytes() { try { return PromiseResolve(new Uint8Array(ownBuffer(this.#consume('bytes')))); } catch (e) { return PromiseReject(e); } }
      blob() {
        try {
          const bytes = this.#consume('blob');
          const type = headersGet(this.#headers, 'content-type');
          const t = type === null || nonPrintable(type) ? '' : StringPrototypeToLowerCase(type);
          return PromiseResolve(new Blob(BLOB_INIT, [{ __proto__: null, blob: bytes }], t, false));
        } catch (e) { return PromiseReject(e); }
      }
      clone() {
        Response.#check(this, 'clone');
        if (this.#used) throw new TypeError("Failed to execute 'clone' on 'Response': Response body is already used");
        // the clone takes the status as it is (Response.error()'s 0 included) rather than through the constructor's
        // checks
        const r = new Response(null, { __proto__: null, status: 200 });
        r.#status = this.#status; r.#statusText = this.#statusText;
        r.#headers = headersCopy(this.#headers);
        r.#body = this.#body === null ? null : sliceBytes(this.#body, 0, taLength(this.#body));
        r.#type = this.#type; r.#url = this.#url; r.#redirected = this.#redirected;
        return r;
      }
      // the prelude's own init dictionaries have no prototype: a member they leave out (statusText, headers) is not read
      // from one a script put on Object.prototype
      static error() {
        const r = new Response(null, { __proto__: null, status: 200 });
        r.#status = 0; r.#type = 'error';
        makeImmutable(r.#headers);
        return r;
      }
      static json(data, init = undefined) {
        const what = "execute 'json' on 'Response'";
        if (arguments.length < 1) throw new TypeError(`Failed to ${what}: 1 argument required, but only 0 present.`);
        // Web IDL converts init before the steps serialize data; then WHATWG Fetch, initialize a response with (body,
        // "application/json"): the content type is application/json unless init's headers name one
        const o = responseInit(init, what);
        const text = JSONStringify(data);
        if (text === undefined) throw new TypeError(`Failed to ${what}: The data is not JSON serializable`);
        const r = new Response(null, { __proto__: null, status: 200 });
        Response.#initialize(r, o, what);
        if (r.#status === 101 || r.#status === 204 || r.#status === 205 || r.#status === 304)
          throw new TypeError("Failed to execute 'json' on 'Response': Response with null body status cannot have body");
        r.#body = utf8(text);
        if (!headersHas(r.#headers, 'content-type')) headersSet(r.#headers, 'content-type', 'application/json');
        return r;
      }
      static redirect(url, status = 302) {
        if (arguments.length < 1) throw new TypeError("Failed to execute 'redirect' on 'Response': 1 argument required, but only 0 present.");
        // Web IDL converts both arguments, a USVString and an unsigned short, before the URL is parsed
        const href = toUSVString(url), s = toUnsignedShort(status);
        const u = urlHref(new URLCtor(href));
        if (s !== 301 && s !== 302 && s !== 303 && s !== 307 && s !== 308) throw new RangeError("Failed to execute 'redirect' on 'Response': Invalid status code");
        const r = new Response(null, { __proto__: null, status: s });
        headersSet(r.#headers, 'location', u);
        makeImmutable(r.#headers);
        return r;
      }
      static {
        // a network response for fetch: status, status text, headers (pairs), body bytes, URL, redirected
        makeResponse = (status, statusText, headers, bytes, url, redirected) => {
          const r = new Response(null, { __proto__: null, status: 200 });
          r.#status = status; r.#statusText = statusText;
          // a network response's header list holds every field, Set-Cookie included, and its headers are immutable
          r.#headers = new Headers();
          for (let i = 0; i < headers.length; i++) headersAppend(r.#headers, headers[i][0], headers[i][1]);
          makeImmutable(r.#headers);
          r.#body = bytes; r.#url = url; r.#redirected = redirected; r.#type = 'basic';
          return r;
        };
      }
    }
    defineProperty(Response.prototype, SymToStringTag, { __proto__: null, value: 'Response', configurable: true });
    webIDL(Response, ['status', 'statusText', 'ok', 'headers', 'type', 'url', 'redirected', 'bodyUsed', 'body', 'text',
      'json', 'arrayBuffer', 'bytes', 'blob', 'clone'], ['error', 'redirect', 'json']);

    // ---------------- data: URLs ----------------
    // WHATWG Fetch, the data: URL processor, and the MIME type parser and serializer of WHATWG MIME Sniffing
    const isASCIISpace = (c) => c === '\t' || c === '\n' || c === '\f' || c === '\r' || c === ' ';
    // The checks below loop over code units. A RegExp added here must run on n.regexpExec, which leaves the script's
    // RegExp.$1 and lastMatch alone (#2649).
    const TOKEN_PUNCTUATION = "!#$%&'*+-.^_`|~";
    const isTokenChar = (c) => {
      if ((c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')) return true;
      for (let i = 0; i < TOKEN_PUNCTUATION.length; i++) if (TOKEN_PUNCTUATION[i] === c) return true;
      return false;
    };
    const isToken = (v) => {
      if (v === '') return false;
      for (let i = 0; i < v.length; i++) if (!isTokenChar(v[i])) return false;
      return true;
    };
    // code points a parameter value may hold: HTAB, SP to ~, and U+0080 to U+00FF
    const isQuotedStringTokens = (v) => {
      for (let i = 0; i < v.length; i++) {
        const c = v[i];
        if (!(c === '\t' || (c >= '\x20' && c <= '\x7e') || (c >= '\x80' && c <= '\xff'))) return false;
      }
      return true;
    };
    const substring = (v, from, to) => StringPrototypeSlice(v, from, to);
    // where a MIME type's ";" followed by zero or more spaces and an ASCII case-insensitive "base64" ending starts,
    // or -1
    const base64SuffixStart = (m) => {
      const n = m.length;
      if (n < 7 || StringPrototypeToLowerCase(substring(m, n - 6, n)) !== 'base64') return -1;
      let i = n - 7;
      while (i >= 0 && m[i] === ' ') i--;
      return i >= 0 && m[i] === ';' ? i : -1;
    };
    const trimEnd = (v, isSpace) => { let b = v.length; while (b > 0 && isSpace(v[b - 1])) b--; return substring(v, 0, b); };
    // a MIME type record { type, subtype, params: [[name, value]] }, or null on failure
    function parseMIMEType(input) {
      let a = 0, b = input.length;
      while (a < b && isHTTPSpace(input[a])) a++;
      while (b > a && isHTTPSpace(input[b - 1])) b--;
      const s = substring(input, a, b);
      let p = 0;
      let type = '';
      while (p < s.length && s[p] !== '/') type += s[p++];
      if (!isToken(type) || p >= s.length) return null;
      p++;
      let subtype = '';
      while (p < s.length && s[p] !== ';') subtype += s[p++];
      subtype = trimEnd(subtype, isHTTPSpace);
      if (!isToken(subtype)) return null;
      const params = [];
      while (p < s.length) {
        p++;
        while (p < s.length && isHTTPSpace(s[p])) p++;
        let name = '';
        while (p < s.length && s[p] !== ';' && s[p] !== '=') name += s[p++];
        name = StringPrototypeToLowerCase(name);
        if (p < s.length) {
          if (s[p] === ';') continue;
          p++;
        }
        if (p >= s.length) break;
        let value = '';
        if (s[p] === '"') {
          // collect an HTTP quoted string, extracting its value
          p++;
          for (;;) {
            while (p < s.length && s[p] !== '"' && s[p] !== '\\') value += s[p++];
            if (p >= s.length) break;
            const q = s[p++];
            if (q === '\\') {
              if (p >= s.length) { value += '\\'; break; }
              value += s[p++];
            } else break;
          }
          while (p < s.length && s[p] !== ';') p++;
        } else {
          while (p < s.length && s[p] !== ';') value += s[p++];
          value = trimEnd(value, isHTTPSpace);
          if (value === '') continue;
        }
        if (isToken(name) && isQuotedStringTokens(value) && findHeader(params, name) < 0)
          append(params, [name, value]);
      }
      return { type: StringPrototypeToLowerCase(type), subtype: StringPrototypeToLowerCase(subtype), params };
    }
    function serializeMIMEType(m) {
      let r = m.type + '/' + m.subtype;
      for (let i = 0; i < m.params.length; i++) {
        const value = m.params[i][1];
        let v = value;
        if (!isToken(value)) {
          v = '"';
          for (let j = 0; j < value.length; j++) v += (value[j] === '"' || value[j] === '\\' ? '\\' : '') + value[j];
          v += '"';
        }
        r += ';' + m.params[i][0] + '=' + v;
      }
      return r;
    }
    const hexValue = (c) => (c >= 0x30 && c <= 0x39 ? c - 0x30 : c >= 0x41 && c <= 0x46 ? c - 0x37 : c >= 0x61 && c <= 0x66 ? c - 0x57 : -1);
    // WHATWG URL §4.4: leading C0 controls and spaces are trimmed and ASCII tabs/newlines are removed before checking
    // the scheme, so reading the scheme here spares every network fetch a URL object that was built and dropped.
    const DATA_SCHEME = 'data:';
    function hasDataScheme(url) {
      let i = 0;
      const len = url.length;
      while (i < len && StringPrototypeCharCodeAt(url, i) <= 0x20) i++;
      let matched = 0;
      while (i < len && matched < DATA_SCHEME.length) {
        const code = StringPrototypeCharCodeAt(url, i++);
        if (code === 0x09 || code === 0x0a || code === 0x0d) continue;
        const lower = code >= 0x41 && code <= 0x5a ? code + 0x20 : code;
        if (lower !== StringPrototypeCharCodeAt(DATA_SCHEME, matched)) return false;
        matched++;
      }
      return matched === DATA_SCHEME.length;
    }
    // the URL serialized without its fragment when its scheme is data, else null
    function dataURLOf(url) {
      if (!hasDataScheme(url)) return null;
      let parsed;
      // only a URL that does not parse is none: the memory limit's RangeError goes on to the caller
      try { parsed = new URLCtor(url); } catch (e) { if (isTypeError(e)) return null; throw e; }
      if (urlProtocol(parsed) !== 'data:') return null;
      const href = urlHref(parsed);
      let end = 0;
      while (end < href.length && href[end] !== '#') end++;
      return substring(href, 0, end);
    }
    // WHATWG Fetch, scheme fetch of a data: URL: the processor's MIME type and body as a 200 response, or a network
    // error (TypeError)
    function dataResponse(url, method) {
      const failure = () => new TypeError('Failed to fetch: the data: URL is not valid');
      let p = 5;   // after "data:"
      let mimeType = '';
      while (p < url.length && url[p] !== ',') mimeType += url[p++];
      let a = 0;
      while (a < mimeType.length && isASCIISpace(mimeType[a])) a++;
      mimeType = trimEnd(substring(mimeType, a, mimeType.length), isASCIISpace);
      if (p >= url.length) throw failure();
      p++;
      // percent-decode the UTF-8 bytes of the rest
      const encoded = utf8(substring(url, p, url.length));
      const count = taLength(encoded);
      const decoded = new Uint8Array(count);
      let length = 0;
      for (let i = 0; i < count; i++) {
        const c = encoded[i];
        const h = i + 2 < count ? hexValue(encoded[i + 1]) : -1, l = i + 2 < count ? hexValue(encoded[i + 2]) : -1;
        if (c === 0x25 && h >= 0 && l >= 0) { decoded[length++] = h * 16 + l; i += 2; } else decoded[length++] = c;
      }
      let body = sliceBytes(decoded, 0, length);
      const suffix = base64SuffixStart(mimeType);
      if (suffix >= 0) {
        mimeType = substring(mimeType, 0, suffix);
        let text = '';
        for (let i = 0; i < length; i++) text += StringFromCharCode(body[i]);
        let binary;
        // atob's DOMException is invalid base64, a network error; any other error (the memory limit's RangeError)
        // propagates as it is
        try { binary = apply(atobFn, G, [text]); } catch (error) { if (isDOMException(error)) throw failure(); throw error; }
        body = new Uint8Array(binary.length);
        for (let i = 0; i < binary.length; i++) body[i] = StringPrototypeCharCodeAt(binary, i);
      }
      if (mimeType.length > 0 && mimeType[0] === ';') mimeType = 'text/plain' + mimeType;
      const record = parseMIMEType(mimeType);
      const contentType = record === null ? 'text/plain;charset=US-ASCII' : serializeMIMEType(record);
      // WHATWG Fetch, main fetch: a HEAD response has no body
      return makeResponse(200, 'OK', [['Content-Type', contentType]], method === 'HEAD' ? null : body, url, false);
    }

    // ---------------- fetch ----------------
    // docs/built-ins-fetch.md: GET, HEAD, POST, PUT, PATCH, and DELETE, the net capability judging every network destination (Goccia.Fetch),
    // a signal rejecting with its reason inside abort(), before the abort event. A data: URL is answered here; the
    // other requests run on host workers, and the event loop settles them through settle below.
    const pendingFetches = new MapCtor();   // id -> { resolve, reject, signal }
    // WHATWG Fetch, queue a fetch task: the tasks of the requests answered here (a data: URL's response), which the
    // event loop runs one at a time, each followed by the microtasks it queued, before it waits on any host work
    // (Goccia.Fetch's FetchTaskPending), so they wait on no network request
    const fetchTasks = [];
    // the test runner's drain (timers.js drainTest): whether a fetch task waits, and a promise a task queued behind
    // the waiting ones resolves, so the tasks a test left run before it ends without waiting on the network
    shared.fetchTasks = {
      pending: () => fetchTasks.length > 0,
      settled: () => new Promise((resolve) => { append(fetchTasks, resolve); }),
    };
    const onFetchAbort = (id) => () => {
      const pending = apply(getPending, pendingFetches, [id]);
      if (pending === undefined || pending.settling) return;
      const reason = shared.abortReason(pending.signal);
      pending.reject(reason);
      abortHandlerSignal(id, reason);
      // last: a step that is refused memory on the way has the signals observed again, which ends the request here (kind 2)
      n.fetchCancel(id);
      apply(forgetPending, pendingFetches, [id]);
    };
    // ---- the fetch handler (Goccia.FetchHandler): a function of the host's that answers in place of the network ----
    const handlerSignals = new MapCtor();   // id -> the AbortSignal its request object has, until it answers
    const abortHandlerSignal = (id, reason) => {
      const s = apply(getPending, handlerSignals, [id]);
      if (s === undefined) return;
      shared.abortSignal(s, reason);
      // last: a run that is refused memory for the abort tells it again (Goccia.FetchHandler)
      apply(forgetPending, handlerSignals, [id]);
    };
    // Goccia.FetchHandler's REQUEST_WITHOUT_ANSWER
    const WITHOUT_ANSWER = 'fetch failed: the request ended without an answer';
    const HANDLER_ANSWER = "read the fetch handler's answer";
    const handlerAnswer = dictionary('FetchHandlerAnswer', {
      body: (v, what) => (v === null ? null : toBodyInit(v, what)),
      headers: headersInit,
      status: (v) => toUnsignedShort(v),
      statusText: byteString,
      url: (v) => toUSVString(v),
    });
    // calls the handler with the request r, [method, url, headers, body, redirect, timeoutMs, maxResponseBytes], and
    // gives its answer, or the answer of the promise it returns, to the host. No await, which reads the answer's `then`
    const askHandler = (id, handler, r) => {
      const failed = (e) => {
        apply(forgetPending, handlerSignals, [id]);
        n.fetchFail(id, e);
      };
      const answered = (value) => {
        try {
          if (!isObject(value)) throw new TypeError('the fetch handler answered with no object');
          const a = handlerAnswer(value, HANDLER_ANSWER);
          const body = a.body === undefined || a.body === null ? null : extractBody(a.body, true).bytes;
          const headers = a.headers === undefined ? [] : headersList(guardedHeaders('none', a.headers));
          apply(forgetPending, handlerSignals, [id]);
          n.fetchAnswer(id, a.status === undefined ? 200 : a.status, a.statusText === undefined ? '' : a.statusText,
            headers, body, a.url === undefined ? '' : a.url);
        } catch (e) {
          failed(e);
        }
      };
      try {
        const signal = shared.newSignal();
        apply(savePending, handlerSignals, [id, signal]);
        const value = handler({ method: r[0], url: r[1], headers: r[2], body: r[3], redirect: r[4],
          timeoutMs: r[5], maxResponseBytes: r[6], signal });
        if (!n.fetchFollow(value, answered, failed)) answered(value);
      } catch (e) {
        failed(e);
      }
    };
    const REDIRECT_MODES = { __proto__: null, follow: 0, error: 1, manual: 2 };
    // a Web IDL enumeration: a DOMString, then one of the values, else a TypeError
    const enumeration = (type, values) => {
      const known = { __proto__: null };
      for (let i = 0; i < values.length; i++) known[values[i]] = true;
      return (v, what) => {
        const s = toDOMString(v, what);
        if (known[s] !== true) throw new TypeError(`Failed to ${what}: The provided value '${s}' is not a valid enum value of type ${type}.`);
        return s;
      };
    };
    // (an error's prototype read directly: instanceof would call a Symbol.hasInstance a script defined)
    const TypeErrorProto = TypeError.prototype;
    const isTypeError = (e) => isObject(e) && ObjectGetPrototypeOf(e) === TypeErrorProto;
    // whether u parses as a URL (the URL parser's TypeError; any other error, such as the stack's or memory's limit,
    // goes on to the caller)
    const parsesAsURL = (u) => {
      try { new URLCtor(u); return true; } catch (e) { if (isTypeError(e)) return false; throw e; }
    };
    // Web IDL RequestInit, every member in lexicographic order. Those that change nothing else here (cache, credentials,
    // duplex, integrity, keepalive, mode, priority, referrer, referrerPolicy and window) are converted, so a value of
    // the wrong type or outside an enumeration is a TypeError; fetch then runs new Request(input, init)'s checks on
    // cache, mode, referrer and window. redirect's enumeration is written out so that its message names its type in
    // one literal, the text GocciaRunner's suggestion for it matches
    const requestInit = dictionary('RequestInit', {
      body: (v, what) => (v === null ? null : toBodyInit(v, what)),
      cache: enumeration('RequestCache', ['default', 'no-store', 'reload', 'no-cache', 'force-cache', 'only-if-cached']),
      credentials: enumeration('RequestCredentials', ['omit', 'same-origin', 'include']),
      duplex: enumeration('RequestDuplex', ['half']),
      headers: headersInit,
      integrity: toDOMString,
      keepalive: (v) => !!v,
      method: byteString,
      mode: enumeration('RequestMode', ['navigate', 'same-origin', 'no-cors', 'cors']),
      priority: enumeration('RequestPriority', ['high', 'low', 'auto']),
      redirect: (v, what) => {
        const s = toDOMString(v, what);
        if (REDIRECT_MODES[s] === undefined)
          throw new TypeError(`Failed to ${what}: The provided value '${s}' is not a valid enum value of type RequestRedirect.`);
        return s;
      },
      referrer: (v) => toUSVString(v),
      referrerPolicy: enumeration('ReferrerPolicy', ['', 'no-referrer', 'no-referrer-when-downgrade', 'same-origin', 'origin',
        'strict-origin', 'origin-when-cross-origin', 'strict-origin-when-cross-origin', 'unsafe-url']),
      signal: (v, what) => {
        if (v !== null && !shared.isAbortSignal(v)) throw new TypeError(`Failed to ${what}: member signal is not of type 'AbortSignal'.`);
        return v;
      },
      window: null,
    });
    // A promise-returning operation (Web IDL): an error converting or checking the arguments, or the net capability's
    // refusal, rejects the returned promise; fetch itself never throws. The checks run in fetch's own frame and the
    // rejection goes through the captured Promise.reject, so a call enters no more frames than the checks themselves
    const fetch = { fetch(input, init = undefined) {
      let url, dataURL = null, converted = false, checked = false;
      let method = 'GET';
      let redirect = 0;
      let signal = null;
      let headers = [];
      let bodyBytes = null;
      try {
        if (arguments.length === 0) throw new TypeError("Failed to execute 'fetch': 1 argument required, but only 0 present.");
        // Web IDL converts both arguments before any step runs: input a USVString (RequestInfo, as GocciaScript has no
        // Request), then init a RequestInit. The steps below are new Request(input, init)'s on what they give
        url = toUSVString(input);
        const o = requestInit(init, "execute 'fetch'");
        // a data: URL is answered here, without the network, so the net capability does not judge it
        dataURL = dataURLOf(url);
        converted = true;
        // new Request(input, init)'s checks on the members that change nothing else here, in its order: a non-null
        // window, a referrer that does not parse (there is no base URL), the mode "navigate", and "only-if-cached"
        // outside the mode "same-origin" (a string input's mode is "cors" by default)
        if (o.window !== undefined && o.window !== null)
          throw new TypeError("Failed to execute 'fetch': RequestInit's window member must be null.");
        if (o.referrer !== undefined && o.referrer !== '') {
          if (!parsesAsURL(o.referrer)) throw new TypeError(`Failed to execute 'fetch': The referrer '${o.referrer}' is not a valid URL.`);
        }
        const mode = o.mode === undefined ? 'cors' : o.mode;
        if (mode === 'navigate')
          throw new TypeError("Failed to execute 'fetch': Cannot construct a Request with a RequestInit whose mode member is set as 'navigate'.");
        if (o.cache === 'only-if-cached' && mode !== 'same-origin')
          throw new TypeError("Failed to execute 'fetch': 'only-if-cached' can be set only with 'same-origin' mode.");
        if (o.method !== undefined) {
          // a ByteString (a Symbol or a character beyond U+00FF, U+017F among them, whose upper case is S, was a
          // TypeError). WHATWG Fetch, normalize a method: PATCH is not among the methods whose case is changed, so
          // 'patch' stays as written, a method no server knows, and is refused below. The method takes its upper case
          // only when that comes back to it in lower case: one with a letter such as U+00DF, whose upper case is SS,
          // stays as written
          method = o.method;
          const upper = StringPrototypeToUpperCase(method);
          if (upper !== 'PATCH' && StringPrototypeToLowerCase(upper) === StringPrototypeToLowerCase(method)) method = upper;
        }
        if (method !== 'GET' && method !== 'HEAD' && method !== 'POST' && method !== 'PUT' && method !== 'PATCH'
            && method !== 'DELETE')
          throw new TypeError(`fetch does not support method '${method}'; only GET, HEAD, POST, PUT, PATCH (in upper case), and DELETE are allowed`);
        // the mode "no-cors" allows only a CORS-safelisted method
        if (mode === 'no-cors' && method !== 'GET' && method !== 'HEAD' && method !== 'POST')
          throw new TypeError(`Failed to execute 'fetch': '${method}' is unsupported in no-cors mode.`);
        if (o.redirect !== undefined) redirect = REDIRECT_MODES[o.redirect];
        if (o.signal !== undefined && o.signal !== null) signal = o.signal;
        // the request's own Headers (WHATWG Fetch, a Request's headers), filled as new Headers(init) fills it; nothing
        // else reaches its list
        const headerObj = o.headers === undefined ? null : guardedHeaders('none', o.headers);
        const bodyInit = o.body === undefined ? null : o.body;
        if (bodyInit !== null && (method === 'GET' || method === 'HEAD'))
          throw new TypeError(`fetch request with ${method} method cannot have a body`);
        // the net capability judges the request only now, every argument converted and checked: a call that fails a
        // conversion or a check sends nothing and leaves no audit line. new Request(input, init) parses the URL before
        // its checks, and refuses one with credentials; that matters only when the URL is wrong, so the URL is parsed
        // here, after the checks passed, or in the catch below when one failed. fetchCheck parses it with the parser
        // new URL() uses: a URL that is wrong is its TypeError, and only the host of one that is right is judged,
        // whose refusal is a PermissionDenied
        checked = true;
        if (dataURL === null) n.fetchCheck(url, method);
        if (bodyInit !== null) {
          const extracted = extractBody(bodyInit, true);
          bodyBytes = extracted.bytes;
          if (extracted.type !== null) {
            if (headerObj === null) headers = [['content-type', extracted.type]];
            else if (!headersHas(headerObj, 'content-type')) headersSet(headerObj, 'content-type', extracted.type);
          }
        }
        if (headerObj !== null) headers = combinedList(headersList(headerObj));
      } catch (error) {
        // a check failed: the URL, which the standard parses first, gives its error instead when it is wrong. Asked
        // without a method, fetchCheck says nothing of the host
        let reason = error;
        if (converted && !checked && dataURL === null) {
          try { n.fetchCheck(url); } catch (e) { reason = e; }
        }
        return apply(promiseReject, Promise, [reason]);
      }
      if (dataURL !== null) {
        return new Promise((resolve, reject) => {
          if (signal !== null && shared.isAborted(signal)) { reject(shared.abortReason(signal)); return; }
          // the resolving functions until the request settles; the abort algorithm, which the signal keeps until it
          // aborts, reaches only this record, so a settled request's promise and response are not kept with it
          const pending = { resolve, reject, resolving: false };
          const settled = () => { pending.resolve = null; pending.reject = null; };
          // an abort algorithm, as for a network request: an abort before the response comes rejects inside abort()
          if (signal !== null) shared.onAbort(signal, () => {
            // an abort by the getter of the response's `then` comes too late, and the task still needs the functions
            if (pending.reject === null || pending.resolving) return;
            pending.reject(shared.abortReason(signal));
            settled();
          });
          // the response comes in a fetch task (WHATWG Fetch, fetch response handover), after the microtasks, so the
          // caller's code after fetch() and its awaits can still abort it; a network response's wait is not added,
          // as nothing is read from the network
          append(fetchTasks, () => {
            if (pending.resolve === null) return;
            // an abort that was refused memory before its algorithm ran
            if (signal !== null && shared.isAborted(signal)) { pending.reject(shared.abortReason(signal)); settled(); return; }
            // the functions are let go of last: a task that is refused memory before that runs again. One that had begun to
            // resolve fails, as the response's `then` is read only once
            if (pending.resolving) { pending.reject(new TypeError(WITHOUT_ANSWER)); settled(); return; }
            let response;
            try { response = dataResponse(dataURL, method); } catch (error) { pending.reject(error); settled(); return; }
            pending.resolving = true;
            pending.resolve(response);
            settled();
          });
        });
      }
      return new Promise((resolve, reject) => {
        if (signal !== null && shared.isAborted(signal)) { reject(shared.abortReason(signal)); return; }
        const remaining = signal !== null ? shared.signalRemaining(signal) : -1;
        // the request starts on a host worker, or waits its turn for one (Goccia.Fetch)
        const id = n.fetchStart(url, method, headers, redirect, remaining, bodyBytes);
        // an abort algorithm: the rejection comes inside abort(), before the abort event
        if (signal !== null) shared.onAbort(signal, onFetchAbort(id));
        // last: a request without a record is let go of when this was refused memory on the way (Goccia.Fetch's DropUnkept)
        apply(savePending, pendingFetches, [id, { resolve, reject, signal, settling: false }]);
      });
    } }.fetch;
    // kind 0: a response; 1: a rejection; 2: a signal deadline passed (every timeout signal past it aborts), or a step was
    // refused memory, which may have cut an abort;
    // 3: nothing (the run's interrupt ends the run at this call); 4: request id is the fetch handler a's to answer, with
    // b its parts; 5: the signal of request id, which the run dropped, aborts. fetchTasks: Goccia.Fetch's RunFetchTask takes
    // each task from the front and calls it
    if (!isFurtherRealm) n.fetchRegister((id, kind, a, b, c, d, e, f) => {
      if (kind === 3) return;
      if (kind === 2) {
        const signals = [];
        MapPrototypeForEach(pendingFetches, (p) => { if (p.signal !== null) append(signals, p.signal); });
        shared.expireTimeouts(signals);
        // a request that its signal's abort did not reach
        MapPrototypeForEach(pendingFetches, (p, id) => { if (p.signal !== null && shared.isAborted(p.signal)) onFetchAbort(id)(); });
        return;
      }
      if (kind === 4) { askHandler(id, a, b); return; }
      if (kind === 5) { abortHandlerSignal(id, undefined); return; }
      const p = apply(getPending, pendingFetches, [id]);
      if (p === undefined) return;
      // from here on an abort comes too late. A call that is refused memory is made again, as kind 1
      p.settling = true;
      settleRequest(p, kind, a, b, c, d, e, f);
      apply(forgetPending, pendingFetches, [id]);
    }, pendingFetches, fetchTasks);
    // the promise of the request p
    const settleRequest = (p, kind, a, b, c, d, e, f) => {
      if (kind === 1) { p.reject(a); return; }
      // a response the Headers rules refuse (a field value with a NUL the client let through) is a network error, as
      // WHATWG Fetch has it: the promise rejects instead of the settle function throwing with the request forgotten
      let response;
      try { response = makeResponse(a, b, c, d === null ? null : new Uint8Array(d), e, f); }
      catch (error) { p.reject(error); return; }
      p.resolve(response);
    };
    lazy.resolve(G, 'Headers', Headers);
    lazy.resolve(G, 'Response', Response);
    if (!isFurtherRealm) lazy.resolve(G, 'fetch', fetch);
  });

  lazy.property(blobGroup, G, 'Blob', 5);
  lazy.property(blobGroup, G, 'File', 5);
  lazy.property(fetchGroup, G, 'Headers', 5);
  lazy.property(fetchGroup, G, 'Response', 5);
  // 7 = pfWritable | pfEnumerable | pfConfigurable: Web IDL §3.7.7 operation of WindowOrWorkerGlobalScope
  if (!isFurtherRealm) lazy.property(fetchGroup, G, 'fetch', 7);
  // structuredClone's serialization of a Blob or File: a value without the stamp is none (the group need not be
  // built for it), and one with it goes through the group, which its constructor built
  shared.cloneBlob = (v) => (hasBlobBrand(v) ? force(blobGroup).cloneBlob(v) : undefined);
  shared.runtimeGlobals.unshift('Blob', 'File');
})
