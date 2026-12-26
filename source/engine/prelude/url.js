// URL and URLSearchParams (WHATWG URL Standard) for the CLI host. The parser, the path and origin serializers and
// the percent-encoders are Goccia.URL.Parser's, reached through Goccia.HostAPI's natives (n): urlParse(input, base)
// returns the URL record as an array, null for a failure, or -1 for an invalid base; urlSet(record, kind, value) runs a
// setter's parse; urlOrigin, urlEncodeUserinfo, formParse (names and values interleaved) and formSerialize. Called
// once per realm with the global object; declares URL and URLSearchParams, which a deferred build defines on their
// first use (ADR 0269), and gives the other host preludes shared.urlGroup, that build's group.
(function (G, n, shared) {
  'use strict';
  const defineProperty = Object.defineProperty;
  const getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into URL or URLSearchParams, nor into their deferred build
  const { TypeError, String } = G;
  const ObjectCreate = Object.create, ownKeys = Reflect.ownKeys, ReflectApply = Reflect.apply;
  const SymIterator = Symbol.iterator, SymToStringTag = Symbol.toStringTag;
  const uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeSlice = uncurryThis(String.prototype.slice), ArrayPrototypeJoin = uncurryThis(Array.prototype.join);
  const StringPrototypeStartsWith = uncurryThis(String.prototype.startsWith);
  // %IteratorPrototype%, the URLSearchParams iterators' prototype's prototype
  const IteratorProto = Object.getPrototypeOf(Object.getPrototypeOf([][Symbol.iterator]()));
  // modules.js's Web IDL conversions: USVString (a Symbol is a TypeError), and a sequence from an iterable
  const usv = shared.toUSVString, sequenceOf = shared.sequenceOf, iterationIntact = shared.iterationIntact;
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');
  // urlSet's setter kinds: Goccia.URL.Parser's TGocciaURLStateOverride ordinals
  const SET_PROTOCOL = 0, SET_HOST = 1, SET_HOSTNAME = 2, SET_PORT = 3, SET_PATHNAME = 4, SET_SEARCH = 5, SET_HASH = 6;
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { CreateDataPropertyOrThrow(list, list.length, v); };
  // the pairs' index of name, or -1
  const findPair = (list, k) => { for (let i = 0; i < list.length; i++) if (list[i][0] === k) return i; return -1; };
  // the pairs that keep(pair, index) accepts
  const keepPairs = (list, keep) => { const r = []; for (let i = 0; i < list.length; i++) if (keep(list[i], i)) append(r, list[i]); return r; };

  function hidden(o, k, v) { defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true }); }
  const ObjectGetPrototypeOf = Object.getPrototypeOf;
  const ObjectPrototypeHasOwnProperty = uncurryThis(Object.prototype.hasOwnProperty);
  const lazy = n.lazy;
  // whether an object holds a URL record: set by URL's static block when the deferred set-up runs (ADR 0269). Until
  // then no URL exists, so testing.js recognises a URL without forcing the set-up and no instance carries a brand
  let hasURLRecord = null;
  // (the searchParams console.js shows for a URL: set by URL's static block)
  let urlParamsView = null;

  // The rest builds URL and URLSearchParams on the first use of either (deferred set-up, ADR 0269): the global
  // properties are placeholders until then, and the build reads nothing a script can change, only what the lines
  // above captured. Its result is what fetch.js builds Response.redirect, data: URLs and URLSearchParams bodies on.
  const group = lazy.group(() => {
    // web.js's helper that makes an interface's members enumerable, as Web IDL defines them: web.js runs after this
    // prelude and before any build, and shared is the preludes' own, which no script reaches
    const webIDL = shared.webIDL;
    // ---------------- URLSearchParams ----------------
    let paramsList, listOf, isParams;   // set by URLSearchParams's static block

    // the built-in entries and the iterators' next, which the constructor's copy of another URLSearchParams checks for:
    // set once the class and its iterator prototype below are built
    let ParamsEntries, ParamsIteratorNext;
    class URLSearchParams {
      #list = [];   // [name, value] pairs
      #url = null;  // the URL whose query this is, if any

      // Web IDL converts init, a (sequence<sequence<USVString>> or record<USVString, USVString> or USVString), whole
      // before the constructor's steps check any pair's length: an object with an @@iterator (read once) is a sequence,
      // any other object a record, anything else a USVString
      constructor(init = undefined) {
        if (init === undefined) return;
        if (isObject(init)) {
          const what = 'construct URLSearchParams';
          const method = init[SymIterator];
          if (method !== undefined && method !== null) {
            if (typeof method !== 'function')
              throw new TypeError('Failed to construct URLSearchParams: The provided value cannot be converted to a sequence');
            // another URLSearchParams read through the built-in entries iterator, whose next and the arrays' iteration
            // are still the originals (read as descriptors): the sequence it gives is its pairs as they are, already
            // well-formed strings, so they are copied without an iterator and a conversion for each
            if (method === ParamsEntries && #list in init && iterationIntact(ParamsIteratorProto, 'next', ParamsIteratorNext)) {
              const l = init.#list, copy = [];
              for (let i = 0; i < l.length; i++) append(copy, [l[i][0], l[i][1]]);
              this.#list = copy;
              return;
            }
            const pairs = sequenceOf(init, method, (pair) => {
              const inner = isObject(pair) ? pair[SymIterator] : undefined;
              if (typeof inner !== 'function')
                throw new TypeError('Failed to construct URLSearchParams: The provided value cannot be converted to a sequence');
              return sequenceOf(pair, inner, usv, what);
            }, what);
            for (let i = 0; i < pairs.length; i++)
              if (pairs[i].length !== 2)
                throw new TypeError('Failed to construct URLSearchParams: Sequence initializer must contain pairs with exactly two items');
            // each pair is a list of two that sequenceOf made, so the pairs become the list as they are
            this.#list = pairs;
          } else {
            // record: each own enumerable key in property order, a Symbol key among them a TypeError; two keys that
            // convert to one name keep the first one's place and the last one's value
            const keys = ownKeys(init);
            for (let i = 0; i < keys.length; i++) {
              const key = keys[i];
              const d = getOwnPropertyDescriptor(init, key);
              if (d === undefined || !d.enumerable) continue;
              const name = usv(key), value = usv(init[key]);
              const at = findPair(this.#list, name);
              if (at >= 0) this.#list[at][1] = value; else append(this.#list, [name, value]);
            }
          }
        } else {
          // a string init drops one leading "?"; a URL's query, read by #parse too, keeps it
          let s = usv(init);
          if (s.length > 0 && s[0] === '?') s = StringPrototypeSlice(s, 1);
          this.#parse(s);
        }
      }

      #parse(s) {
        this.#list = [];
        const flat = n.formParse(s);
        for (let i = 0; i < flat.length; i += 2) append(this.#list, [flat[i], flat[i + 1]]);
      }
      #serialize() {
        const parts = [], l = this.#list;
        for (let i = 0; i < l.length; i++) append(parts, n.formSerialize(l[i][0], l[i][1]));
        return ArrayPrototypeJoin(parts, '&');
      }
      #update() { if (this.#url !== null) urlSetQueryFromParams(this.#url, this.#serialize()); }
      static #check(o, what) {
        if (o === null || typeof o !== 'object' || !(#list in o))
          throw new TypeError(`URLSearchParams.prototype.${what}: not a URLSearchParams`);
      }

      get size() { URLSearchParams.#check(this, 'size'); return this.#list.length; }
      append(name, value) {
        URLSearchParams.#check(this, 'append');
        if (arguments.length < 2) throw new TypeError("Failed to execute 'append' on 'URLSearchParams': 2 arguments required");
        const k = usv(name), v = usv(value);
        append(this.#list, [k, v]);
        this.#update();
      }
      delete(name, value = undefined) {
        URLSearchParams.#check(this, 'delete');
        if (arguments.length < 1) throw new TypeError("Failed to execute 'delete' on 'URLSearchParams': 1 argument required");
        const k = usv(name);
        if (value === undefined) this.#list = keepPairs(this.#list, p => p[0] !== k);
        else { const v = usv(value); this.#list = keepPairs(this.#list, p => !(p[0] === k && p[1] === v)); }
        this.#update();
      }
      get(name) {
        URLSearchParams.#check(this, 'get');
        if (arguments.length < 1) throw new TypeError("Failed to execute 'get' on 'URLSearchParams': 1 argument required");
        const k = usv(name);
        const at = findPair(this.#list, k);
        return at < 0 ? null : this.#list[at][1];
      }
      getAll(name) {
        URLSearchParams.#check(this, 'getAll');
        if (arguments.length < 1) throw new TypeError("Failed to execute 'getAll' on 'URLSearchParams': 1 argument required");
        const k = usv(name);
        const r = [], l = this.#list;
        for (let i = 0; i < l.length; i++) if (l[i][0] === k) append(r, l[i][1]);
        return r;
      }
      has(name, value = undefined) {
        URLSearchParams.#check(this, 'has');
        if (arguments.length < 1) throw new TypeError("Failed to execute 'has' on 'URLSearchParams': 1 argument required");
        const k = usv(name);
        if (value === undefined) return findPair(this.#list, k) >= 0;
        const v = usv(value), l = this.#list;
        for (let i = 0; i < l.length; i++) if (l[i][0] === k && l[i][1] === v) return true;
        return false;
      }
      set(name, value) {
        URLSearchParams.#check(this, 'set');
        if (arguments.length < 2) throw new TypeError("Failed to execute 'set' on 'URLSearchParams': 2 arguments required");
        const k = usv(name), v = usv(value);
        const at = findPair(this.#list, k);
        if (at < 0) append(this.#list, [k, v]);
        else {
          this.#list[at][1] = v;
          this.#list = keepPairs(this.#list, (p, i) => i <= at || p[0] !== k);
        }
        this.#update();
      }
      sort() {
        URLSearchParams.#check(this, 'sort');
        // stable, by code units
        const l = this.#list;
        for (let i = 1; i < l.length; i++) {
          const t = l[i];
          let j = i - 1;
          while (j >= 0 && l[j][0] > t[0]) { l[j + 1] = l[j]; j--; }
          l[j + 1] = t;
        }
        this.#update();
      }
      toString() { URLSearchParams.#check(this, 'toString'); return this.#serialize(); }
      forEach(callback, thisArg = undefined) {
        URLSearchParams.#check(this, 'forEach');
        if (typeof callback !== 'function') throw new TypeError('URLSearchParams.prototype.forEach: callback is not a function');
        for (let i = 0; i < this.#list.length; i++) {
          const p = this.#list[i];
          ReflectApply(callback, thisArg, [p[1], p[0], this]);
        }
      }
      keys() { URLSearchParams.#check(this, 'keys'); return makeIterator(this, 0); }
      values() { URLSearchParams.#check(this, 'values'); return makeIterator(this, 1); }
      entries() { URLSearchParams.#check(this, 'entries'); return makeIterator(this, 2); }

      static {
        paramsList = (p, s, url) => { p.#parse(s); if (url !== undefined) p.#url = url; };
        listOf = p => p.#list;
        isParams = (v) => v !== null && typeof v === 'object' && #list in v;
      }
    }
    // the iterators see the list as it changes (an index into the owner's current pairs)
    const ParamsIteratorProto = ObjectCreate(IteratorProto);
    // an iterator's state is its internal slot, a private field that only this class adds (the return of its base
    // hands it the object to add it to): next and structuredClone (which refuses an iterator) see it whatever prototype
    // the iterator has, and an object that only inherits from the iterator prototype lacks it
    let iterState;
    class Stamp { constructor(o) { return o; } }
    class ParamsIteratorSlots extends Stamp {
      #state;
      constructor(o, state) { super(o); this.#state = state; }
      static { iterState = (o) => (o !== null && typeof o === 'object' && #state in o ? o.#state : undefined); }
    }
    // Web IDL: the iterator prototype object's next is writable, enumerable and configurable
    ParamsIteratorNext = { next() {
      const st = iterState(this);
      if (st === undefined) throw new TypeError('next method called on incompatible receiver');
      const list = listOf(st.owner);
      if (st.i >= list.length) return { value: undefined, done: true };
      const p = list[st.i++];
      return { value: st.kind === 0 ? p[0] : st.kind === 1 ? p[1] : [p[0], p[1]], done: false };
    } }.next;
    defineProperty(ParamsIteratorProto, 'next', { __proto__: null, value: ParamsIteratorNext, writable: true, enumerable: true, configurable: true });
    defineProperty(ParamsIteratorProto, SymToStringTag, { __proto__: null, value: 'URLSearchParams Iterator', configurable: true });
    function makeIterator(owner, kind) {
      return new ParamsIteratorSlots(ObjectCreate(ParamsIteratorProto), { i: 0, kind, owner });
    }
    ParamsEntries = URLSearchParams.prototype.entries;
    hidden(URLSearchParams.prototype, SymIterator, ParamsEntries);
    defineProperty(URLSearchParams.prototype, SymToStringTag, { __proto__: null, value: 'URLSearchParams', configurable: true });
    webIDL(URLSearchParams, ['size', 'append', 'delete', 'get', 'getAll', 'has', 'set', 'sort', 'entries', 'keys', 'values',
      'forEach', 'toString']);

    // ---------------- URL ----------------
    let urlSetQueryFromParams;

    class URL {
      // the URL record: scheme, username, password, host, hasNullHost, port (-1 null), pathname, hasOpaquePath,
      // query, hasNullQuery, fragment, hasNullFragment
      #r;
      #params = null;

      constructor(url, base = undefined) {
        if (arguments.length === 0) throw new TypeError('URL constructor: 1 argument required');
        const s = usv(url);
        let r;
        if (arguments.length >= 2 && base !== undefined) {
          const b = usv(base);
          r = n.urlParse(s, b);
          if (r === -1) throw new TypeError(`Invalid base URL: ${b}`);
        } else r = n.urlParse(s);
        if (r === null || r === -1) throw new TypeError(`Invalid URL: ${s}`);
        this.#r = r;
      }

      static #check(o, what) {
        if (o === null || typeof o !== 'object' || !(#r in o)) throw new TypeError(`URL ${what}: not a URL`);
        return o.#r;
      }
      // The URL serializer, step for step as Goccia.URL.Parser's SerializeURL: a change to one belongs in the other.
      static #href(r) {
        let s = r[0] + ':';
        if (!r[4]) {
          s += '//';
          if (r[1] !== '' || r[2] !== '') s += r[1] + (r[2] !== '' ? ':' + r[2] : '') + '@';
          s += r[3];
          if (r[5] !== -1) s += ':' + r[5];
        } else if (r[0] === 'file') s += '//';
        // WHATWG URL Standard section 4.5, URL serializer: without a host, a path that starts with an empty segment is
        // written after "/." so that it is not read back as an authority
        else if (!r[7] && StringPrototypeStartsWith(r[6], '//')) s += '/.';
        s += r[6];
        if (!r[9]) s += '?' + r[8];
        if (!r[11]) s += '#' + r[10];
        return s;
      }
      #syncParams() { if (this.#params !== null) paramsList(this.#params, this.#r[9] ? '' : this.#r[8]); }

      static canParse(url, base = undefined) {
        if (arguments.length === 0) throw new TypeError('URL.canParse: 1 argument required');
        const r = arguments.length >= 2 && base !== undefined ? n.urlParse(usv(url), usv(base)) : n.urlParse(usv(url));
        return r !== null && r !== -1;
      }
      // converts both arguments first, so an error from either reaches the caller; only a URL that does not parse is null
      static parse(url, base = undefined) {
        if (arguments.length === 0) throw new TypeError('URL.parse: 1 argument required');
        const s = usv(url), hasBase = arguments.length >= 2 && base !== undefined, b = hasBase ? usv(base) : undefined;
        try { return hasBase ? new URL(s, b) : new URL(s); }
        catch { return null; }
      }

      get href() { return URL.#href(URL.#check(this, 'href getter')); }
      set href(v) {
        const r = URL.#check(this, 'href setter');
        void r;
        const s = usv(v);
        const p = n.urlParse(s);
        if (p === null || p === -1) throw new TypeError(`Invalid URL: ${s}`);
        this.#r = p;
        this.#syncParams();
      }
      get origin() {
        const r = URL.#check(this, 'origin getter');
        // URL Standard 4.7: a blob: URL's origin is that of the URL its path parses as, when that is http, https or
        // file, and opaque otherwise (no blob URL entry is ever registered here)
        if (r[0] === 'blob') {
          const p = n.urlParse(r[6]);
          if (p === null || (p[0] !== 'http' && p[0] !== 'https' && p[0] !== 'file')) return 'null';
          return n.urlOrigin(p[0], p[3], p[4], p[5]);
        }
        return n.urlOrigin(r[0], r[3], r[4], r[5]);
      }
      get protocol() { return URL.#check(this, 'protocol getter')[0] + ':'; }
      // The setters (URL Standard section 6.1) run the basic URL parser with this URL given and a state override,
      // through urlSet, after their own checks. Each converts its value first, as Web IDL does before a setter runs.
      #set(kind, s) { const p = n.urlSet(this.#r, kind, s); if (p !== null) this.#r = p; }
      // a URL cannot have a username, password or port when its host is null or empty, or its scheme is file
      static #cannotHaveUsernamePasswordPort(r) { return r[4] || r[3] === '' || r[0] === 'file'; }
      set protocol(v) {
        URL.#check(this, 'protocol setter');
        this.#set(SET_PROTOCOL, usv(v));
      }
      get username() { return URL.#check(this, 'username getter')[1]; }
      set username(v) {
        URL.#check(this, 'username setter');
        const s = usv(v);
        const r = this.#r;
        if (URL.#cannotHaveUsernamePasswordPort(r)) return;
        r[1] = n.urlEncodeUserinfo(s);
      }
      get password() { return URL.#check(this, 'password getter')[2]; }
      set password(v) {
        URL.#check(this, 'password setter');
        const s = usv(v);
        const r = this.#r;
        if (URL.#cannotHaveUsernamePasswordPort(r)) return;
        r[2] = n.urlEncodeUserinfo(s);
      }
      get host() { const r = URL.#check(this, 'host getter'); return r[5] === -1 ? r[3] : r[3] + ':' + r[5]; }
      set host(v) {
        URL.#check(this, 'host setter');
        const s = usv(v);
        const r = this.#r;
        if (r[7]) return;
        this.#set(SET_HOST, s);
      }
      get hostname() { return URL.#check(this, 'hostname getter')[3]; }
      set hostname(v) {
        URL.#check(this, 'hostname setter');
        const s = usv(v);
        const r = this.#r;
        if (r[7]) return;
        this.#set(SET_HOSTNAME, s);
      }
      get port() { const r = URL.#check(this, 'port getter'); return r[5] === -1 ? '' : String(r[5]); }
      set port(v) {
        URL.#check(this, 'port setter');
        const s = usv(v);
        const r = this.#r;
        if (URL.#cannotHaveUsernamePasswordPort(r)) return;
        if (s === '') { r[5] = -1; return; }
        this.#set(SET_PORT, s);
      }
      get pathname() { return URL.#check(this, 'pathname getter')[6]; }
      set pathname(v) {
        URL.#check(this, 'pathname setter');
        const s = usv(v);
        const r = this.#r;
        if (r[7]) return;
        this.#set(SET_PATHNAME, s);
      }
      get search() { const r = URL.#check(this, 'search getter'); return r[9] || r[8] === '' ? '' : '?' + r[8]; }
      set search(v) {
        URL.#check(this, 'search setter');
        const s = usv(v);
        const r = this.#r;
        if (s === '') { r[9] = true; r[8] = ''; }
        else this.#set(SET_SEARCH, s[0] === '?' ? StringPrototypeSlice(s, 1) : s);
        this.#syncParams();
      }
      get searchParams() {
        const r = URL.#check(this, 'searchParams getter');
        if (this.#params === null) {
          this.#params = new URLSearchParams();
          paramsList(this.#params, r[9] ? '' : r[8], this);
        }
        return this.#params;
      }
      get hash() { const r = URL.#check(this, 'hash getter'); return r[11] || r[10] === '' ? '' : '#' + r[10]; }
      set hash(v) {
        URL.#check(this, 'hash setter');
        const s = usv(v);
        const r = this.#r;
        if (s === '') { r[11] = true; r[10] = ''; }
        else this.#set(SET_HASH, s[0] === '#' ? StringPrototypeSlice(s, 1) : s);
      }
      toString() { return URL.#href(URL.#check(this, 'prototype.toString')); }
      toJSON() { return URL.#href(URL.#check(this, 'prototype.toJSON')); }

      static {
        hasURLRecord = (o) => #r in o;
        // (a URL's own searchParams once a script has read it, else one parsed from its query and tied to nothing, so
        // that printing a URL leaves it as it was: its getter would make and keep the URL's own)
        urlParamsView = (u) => {
          if (u.#params !== null) return u.#params;
          const p = new URLSearchParams();
          paramsList(p, u.#r[9] ? '' : u.#r[8]);
          return p;
        };
        urlSetQueryFromParams = (u, s) => {
          if (s === '') { u.#r[9] = true; u.#r[8] = ''; } else { u.#r[9] = false; u.#r[8] = s; }
        };
      }
    }
    defineProperty(URL.prototype, SymToStringTag, { __proto__: null, value: 'URL', configurable: true });
    webIDL(URL, ['href', 'origin', 'protocol', 'username', 'password', 'host', 'hostname', 'port', 'pathname', 'search',
      'searchParams', 'hash', 'toString', 'toJSON'], ['parse', 'canParse']);

    lazy.resolve(G, 'URL', URL);
    lazy.resolve(G, 'URLSearchParams', URLSearchParams);
    // the prototype the test library looks for on a value's chain, as Vitest's a instanceof URL does (testing.js),
    // there once URL exists: before that, no value can have it
    shared.urlPrototype = URL.prototype;
    // what fetch.js reads, taken here, before a script can reach URL.prototype; called through the captured
    // Reflect.apply (binding them, as uncurryThis does, would read the live Function.prototype.call's length and name)
    const hrefGet = getOwnPropertyDescriptor(URL.prototype, 'href').get;
    const protocolGet = getOwnPropertyDescriptor(URL.prototype, 'protocol').get;
    const usernameGet = getOwnPropertyDescriptor(URL.prototype, 'username').get;
    const passwordGet = getOwnPropertyDescriptor(URL.prototype, 'password').get;
    const paramsToString = URLSearchParams.prototype.toString;
    // (the two toString methods, which console.js's %s calls for a URL or URLSearchParams, as Node's String does)
    shared.urlStrings = [URL.prototype.toString, paramsToString];
    // what console.js prints for a URL (its parts, through the getters taken here) and a URLSearchParams (its pairs), as
    // Node's util.inspect.custom of each prints them (console.js's VIEW_URL and VIEW_PARAMS)
    if (shared.consoleView !== undefined) {
      // (a script may have replaced Array.prototype's iterator before the build runs, so no for...of)
      const names = ['href', 'origin', 'protocol', 'username', 'password', 'host', 'hostname', 'port', 'pathname', 'search',
        'searchParams', 'hash'], parts = [];
      for (let i = 0; i < names.length; i++)
        append(parts, [names[i], names[i] === 'searchParams' ? null : getOwnPropertyDescriptor(URL.prototype, names[i]).get]);
      shared.consoleView(shared.isURL, (u) => {
        const list = [];
        for (let i = 0; i < parts.length; i++) append(list, [parts[i][0], parts[i][1] === null ? urlParamsView(u) : ReflectApply(parts[i][1], u, [])]);
        return [0, list];
      });
      shared.consoleView(isParams, (p) => [1, listOf(p)]);
    }
    return {
      __proto__: null, URL, isURLSearchParams: isParams,
      href: (u) => ReflectApply(hrefGet, u, []),
      protocol: (u) => ReflectApply(protocolGet, u, []),
      // WHATWG URL, includes credentials: a username or a password
      credentials: (u) => ReflectApply(usernameGet, u, []) !== '' || ReflectApply(passwordGet, u, []) !== '',
      searchParamsToString: (p) => ReflectApply(paramsToString, p, []),
    };
  });
  lazy.property(group, G, 'URL', 5);
  lazy.property(group, G, 'URLSearchParams', 5);
  shared.urlGroup = group;
  shared.isURL = (v) => hasURLRecord !== null && v !== null && typeof v === 'object' && hasURLRecord(v);
  shared.urlHref = (u) => {
    const url = lazy.force(group);
    return ObjectGetPrototypeOf(u) === url.URL.prototype && !ObjectPrototypeHasOwnProperty(u, 'href') ? url.href(u) : u.href;
  };
})
