(function (G, markIntrinsic, privGet, privSet, privHas, weakBox, weakGet, weakTakeHeld, weakKeep, weakSetCleanup, tableNew, tableGet,
  tableHas, tableSet, tableDelete) {
  "use strict";
  // Array.fromAsync, Object.groupBy / Map.groupBy, Map / WeakMap getOrInsert and getOrInsertComputed, by the spec's
  // steps; the intrinsics used are captured here, so later changes to the globals are not observed.
  var apply = Reflect.apply, construct = Reflect.construct, defineProperty = Object.defineProperty;
  var create = Object.create, isArray = Array.isArray;
  // the intrinsics the code below calls, captured now: a script that replaces Array.prototype.push or a string
  // method later does not reach into these built-ins (nor see their internal records)
  var strCharCodeAt = String.prototype.charCodeAt;
  var strSlice = String.prototype.slice;
  // an append that no index setter on Array.prototype sees: CreateDataPropertyOrThrow, one instruction in a prelude
  function push(a, v) { CreateDataPropertyOrThrow(a, a.length, v); }
  var SymIterator = Symbol.iterator, SymAsyncIterator = Symbol.asyncIterator;
  var TypeErr = TypeError, RangeErr = RangeError, PromiseCtor = Promise;
  var StringCtor = String, NumberCtor = Number, BooleanCtor = Boolean, ArrayCtor = Array, FunctionCtor = Function;
  var BigIntCtor = BigInt, SymbolCtor = Symbol, SymbolKeyFor = Symbol.keyFor, ToObjectCtor = Object;
  var MathMin = Math.min, MathFloor = Math.floor, MathCeil = Math.ceil;
  var ObjectGetOwnPropertySymbols = Object.getOwnPropertySymbols, ObjectKeys = Object.keys, ObjectSetPrototypeOf = Object.setPrototypeOf;
  var ArrayPrototype = Array.prototype;
  // a list without a prototype, filled by index stores (as fast as push; an index accessor a script adds to
  // Array.prototype or Object.prototype never sees them), and the array a script receives once it is filled
  function newList() { return ObjectSetPrototypeOf([], null); }
  function listToArray(list) { return ObjectSetPrototypeOf(list, ArrayPrototype); }
  // a prototype method as a function of its receiver and arguments, as apply(strSlice, s, [a, b]) calls one, without
  // the arguments array
  var uncurryThis = Function.prototype.bind.bind(Function.prototype.call);
  var StringPrototypeCharCodeAt = uncurryThis(String.prototype.charCodeAt), StringPrototypeCharAt = uncurryThis(String.prototype.charAt);
  var BigIntPrototypeToString = uncurryThis(BigInt.prototype.toString), ArrayPrototypeShift = uncurryThis(Array.prototype.shift);
  var MapCtor = Map, MP = Map.prototype, mapHas = MP.has, mapGet = MP.get, mapSet = MP.set;
  var MapPrototypeGet = uncurryThis(mapGet), MapPrototypeSet = uncurryThis(mapSet);

  function def(o, k, v) { defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true }); }
  // an Object: typeof says "object" or "function", or "undefined" for an [[IsHTMLDDA]] object (B.3.6)
  function isObject(v) {
    var t = typeof v;
    return (t === "object" && v !== null) || t === "function" || (t === "undefined" && v !== undefined);
  }
  // IsCallable: typeof says "function", or "undefined" for a callable [[IsHTMLDDA]] object (B.3.6)
  function isCallable(f) { var t = typeof f; return t === "function" || (t === "undefined" && f !== undefined); }
  // IteratorStep's Call of a user iterator's next: the engine's own text for one that is not callable, never
  // Reflect.apply's (which would name this helper's machinery, not the script's iterator)
  function callNext(next, it) {
    if (!isCallable(next)) throw new TypeErr("iterator.next is not a function");
    return apply(next, it, []);
  }
  // 7.4.11 IteratorClose with a throw completion: the return method's lookup and call errors are dropped
  function closeQuiet(it) { try { var r = it.return; if (r !== undefined && r !== null) apply(r, it, []); } catch (e) {} }
  function isConstructor(f) {
    if (!isCallable(f)) return false;
    try { construct(StringCtor, [], f); return true; } catch (e) { return false; }
  }
  // the TypeError for a value that is not iterable: text, or else the engine's '%s' is not iterable naming the value's
  // type (null for null, a Map's or a Set's class), as its own iteration names it
  var mapSizeGetter = Object.getOwnPropertyDescriptor(MP, "size").get;
  var setSizeGetter = Object.getOwnPropertyDescriptor(Set.prototype, "size").get;
  function notIterable(v, text) {
    if (text !== undefined) return new TypeErr(text);
    var name = v === null ? "null" : typeof v;
    if (name === "object") {
      try { apply(mapSizeGetter, v, []); name = "Map"; } catch (e) {
        try { apply(setSizeGetter, v, []); name = "Set"; } catch (e2) {}
      }
    }
    return new TypeErr("'" + name + "' is not iterable");
  }
  // 7.3.11 GetMethod(v, @@iterator or @@asyncIterator): undefined when absent; a value that cannot have one, or one
  // that is not callable, is not iterable (text, or the engine's own)
  function getMethod(v, k, text) {
    if (v === undefined || v === null) throw notIterable(v, text);
    var f = v[k];
    if (f === undefined || f === null) return undefined;
    if (!isCallable(f)) throw notIterable(v, text);
    return f;
  }
  function closeAsync(it) {
    var r;
    try { r = it.return; } catch (e) { return; }
    if (r === undefined || r === null) return;
    try { return apply(r, it, []); } catch (e) {}
  }

  // 7.4.13 AsyncIteratorClose with a throw completion (IfAbruptCloseAsyncIterator): return() is called and its
  // result awaited, and whatever that throws or rejects with is dropped, the original error going on
  async function closeAfterThrow(it, sync) {
    if (sync) { closeQuiet(it); return; }
    try { await closeAsync(it); } catch (e) {}
  }

  // Array.fromAsync ( asyncItems [ , mapfn [ , thisArg ] ] )
  var fromAsync = {
    async fromAsync(asyncItems) {
      var C = this, mapfn = arguments.length > 1 ? arguments[1] : undefined, thisArg = arguments.length > 2 ? arguments[2] : undefined;
      var mapping = mapfn !== undefined;
      if (mapping && !isCallable(mapfn)) throw new TypeErr("Array.fromAsync: the mapper is not a function");
      var usingAsync = getMethod(asyncItems, SymAsyncIterator), usingSync;
      if (usingAsync === undefined) usingSync = getMethod(asyncItems, SymIterator);
      var A, k = 0, v;
      if (usingAsync !== undefined || usingSync !== undefined) {
        // steps 5-6 then 7.a: the iterator (GetIteratorFromMethod) before the result is constructed
        var it = apply(usingAsync !== undefined ? usingAsync : usingSync, asyncItems, []);
        if (!isObject(it)) throw new TypeErr("the iterator is not an object");
        var next = it.next, sync = usingAsync === undefined;
        A = isConstructor(C) ? construct(C, []) : [];
        for (;;) {
          var r = callNext(next, it);
          if (!sync) r = await r;
          if (!isObject(r)) throw new TypeErr("the iterator result is not an object");
          if (r.done) { A.length = k; return A; }
          v = r.value;
          if (sync) {
            try { v = await v; } catch (e) { closeQuiet(it); throw e; }
          }
          if (mapping) {
            try { v = await apply(mapfn, thisArg, [v, k]); }
            catch (e) { await closeAfterThrow(it, sync); throw e; }
          }
          try { CreateDataPropertyOrThrow(A, k, v); }
          catch (e) { await closeAfterThrow(it, sync); throw e; }
          k++;
        }
      }
      var arrayLike = ToObjectCtor(asyncItems), len = arrayLike.length;
      len = +len; len = len !== len || len <= 0 ? 0 : (len === Infinity ? 9007199254740991 : MathMin(MathFloor(len), 9007199254740991));
      A = isConstructor(C) ? construct(C, [len]) : new ArrayCtor(len);
      for (; k < len; k++) {
        v = await arrayLike[k];
        if (mapping) v = await apply(mapfn, thisArg, [v, k]);
        CreateDataPropertyOrThrow(A, k, v);
      }
      A.length = len;
      return A;
    }
  }.fromAsync;
  // a built-in function object: its [[Prototype]] is %Function.prototype%, not %AsyncFunction.prototype%
  Object.setPrototypeOf(fromAsync, Function.prototype);
  def(Array, "fromAsync", fromAsync);

  // 7.3.35 GroupBy ( items, callback, keyCoercion )
  function groupBy(items, callback, property) {
    var notIterableText = (property ? "Object" : "Map") + ".groupBy requires an iterable as first argument";
    if (items === undefined || items === null) throw new TypeErr(notIterableText);
    if (!isCallable(callback)) throw new TypeErr("groupBy: the callback is not a function");
    // index: each key's place in keys and groups. A Map compares keys by SameValueZero, which here is the spec's
    // SameValue: Object.groupBy's keys are property keys, and Map.groupBy turns -0 into +0 first (NaN finds NaN in
    // both). A search of keys for every value made a call over n values with g groups O(n * g); through the Map it
    // is linear.
    var keys = newList(), groups = newList(), index = new MapCtor();
    var m = getMethod(items, SymIterator, notIterableText);
    if (m === undefined) throw new TypeErr(notIterableText);
    var it = apply(m, items, []);
    if (!isObject(it)) throw new TypeErr("the iterator is not an object");
    var next = it.next;
    for (var k = 0; ; k++) {
      var r = callNext(next, it);
      if (!isObject(r)) throw new TypeErr("the iterator result is not an object");
      if (r.done) break;
      var value = r.value, key;
      try {
        key = callback(value, k);
        if (property) key = typeof key === "symbol" ? key : (isObject(key) ? toPropertyKey(key) : StringCtor(key));
        else if (key === 0) key = 0;   // -0 to +0
      } catch (e) {
        closeQuiet(it);
        throw e;
      }
      var found = MapPrototypeGet(index, key);
      if (found === undefined) {
        var g0 = newList();
        g0[0] = value;
        MapPrototypeSet(index, key, keys.length);
        keys[keys.length] = key;
        groups[groups.length] = g0;
      } else { var g = groups[found]; g[g.length] = value; }
    }
    // each group a script receives as an array (CreateArrayFromList)
    for (var j = 0; j < groups.length; j++) listToArray(groups[j]);
    return { __proto__: null, keys: keys, groups: groups };
  }
  function toPropertyKey(v) { var s = { [v]: 0 }, syms = ObjectGetOwnPropertySymbols(s); return syms.length ? syms[0] : ObjectKeys(s)[0]; }
  var statics = {
    groupBy(items, callback) {
      var r = groupBy(items, callback, true), o = create(null);
      for (var i = 0; i < r.keys.length; i++) CreateDataPropertyOrThrow(o, r.keys[i], r.groups[i]);
      return o;
    }
  };
  def(Object, "groupBy", statics.groupBy);
  var mapStatics = {
    groupBy(items, callback) {
      var r = groupBy(items, callback, false), m = new MapCtor();
      for (var i = 0; i < r.keys.length; i++) MapPrototypeSet(m, r.keys[i], r.groups[i]);
      return m;
    }
  };
  def(Map, "groupBy", mapStatics.groupBy);

  // Map.prototype.getOrInsert / getOrInsertComputed, and the WeakMap ones
  var mapMethods = {
    getOrInsert(key, value) {
      apply(mapHas, this, [key]);   // RequireInternalSlot [[MapData]]
      if (key === 0) key = 0;
      if (apply(mapHas, this, [key])) return apply(mapGet, this, [key]);
      apply(mapSet, this, [key, value]);
      return value;
    },
    getOrInsertComputed(key, callbackfn) {
      apply(mapHas, this, [key]);
      if (!isCallable(callbackfn)) throw new TypeErr("getOrInsertComputed: the callback is not a function");
      if (key === 0) key = 0;
      if (apply(mapHas, this, [key])) return apply(mapGet, this, [key]);
      var value = callbackfn(key);
      apply(mapSet, this, [key, value]);
      return value;
    }
  };
  def(MP, "getOrInsert", mapMethods.getOrInsert);
  def(MP, "getOrInsertComputed", mapMethods.getOrInsertComputed);
  // 24.3 WeakMap and 24.4 WeakSet over Goccia.Weak's ephemeron tables
  var SetCtor = Set, SP = Set.prototype, setHas = SP.has, setAdd = SP.add, setDelete = SP.delete, mapDelete = MP.delete;
  function canHoldWeakly(v) { return isObject(v) || (typeof v === "symbol" && SymbolKeyFor(v) === undefined); }
  // 24.1.1.2 AddEntriesFromIterable / the WeakSet constructor's loop
  function addEntries(target, iterable, adder, pairs) {
    var notIterableText = (pairs ? "WeakMap" : "WeakSet") + " constructor requires an iterable";
    var m = getMethod(iterable, SymIterator, notIterableText);
    if (m === undefined) throw new TypeErr(notIterableText);
    var it = apply(m, iterable, []);
    if (!isObject(it)) throw new TypeErr("the iterator is not an object");
    var next = it.next;
    for (;;) {
      var r = callNext(next, it);
      if (!isObject(r)) throw new TypeErr("the iterator result is not an object");
      if (r.done) return target;
      var v = r.value;
      try {
        if (pairs) {
          if (!isObject(v)) throw new TypeErr("Iterator value " + StringCtor(v) + " is not an entry object");
          apply(adder, target, [v[0], v[1]]);
        } else apply(adder, target, [v]);
      } catch (e) {
        closeQuiet(it);
        throw e;
      }
    }
  }
  class WeakMap {
    #t = tableNew();   // an ephemeron table (Goccia.Weak): a value lives only as long as its key
    constructor() {
      var iterable = arguments.length > 0 ? arguments[0] : undefined;
      if (iterable === undefined || iterable === null) return;
      var adder = this.set;
      if (!isCallable(adder)) throw new TypeErr("WeakMap.prototype.set is not a function");
      addEntries(this, iterable, adder, true);
    }
    static #check(o, name) { if (!isObject(o) || !(#t in o)) throw new TypeErr("WeakMap.prototype." + name + " called on an incompatible receiver"); }
    delete(key) { WeakMap.#check(this, "delete"); if (!canHoldWeakly(key)) return false; return tableDelete(this.#t, key); }
    get(key) { WeakMap.#check(this, "get"); if (!canHoldWeakly(key)) return undefined; return tableGet(this.#t, key); }
    has(key) { WeakMap.#check(this, "has"); if (!canHoldWeakly(key)) return false; return tableHas(this.#t, key); }
    set(key, value) {
      WeakMap.#check(this, "set");
      if (!canHoldWeakly(key)) throw new TypeErr("Invalid value used as weak map key");
      tableSet(this.#t, key, value);
      return this;
    }
    getOrInsert(key, value) {
      WeakMap.#check(this, "getOrInsert");
      if (!canHoldWeakly(key)) throw new TypeErr("Invalid value used as weak map key");
      if (tableHas(this.#t, key)) return tableGet(this.#t, key);
      tableSet(this.#t, key, value);
      return value;
    }
    getOrInsertComputed(key, callbackfn) {
      WeakMap.#check(this, "getOrInsertComputed");
      if (!canHoldWeakly(key)) throw new TypeErr("Invalid value used as weak map key");
      if (!isCallable(callbackfn)) throw new TypeErr("getOrInsertComputed: the callback is not a function");
      if (tableHas(this.#t, key)) return tableGet(this.#t, key);
      var value = callbackfn(key);
      tableSet(this.#t, key, value);
      return value;
    }
  }
  class WeakSet {
    #t = tableNew();
    constructor() {
      var iterable = arguments.length > 0 ? arguments[0] : undefined;
      if (iterable === undefined || iterable === null) return;
      var adder = this.add;
      if (!isCallable(adder)) throw new TypeErr("WeakSet.prototype.add is not a function");
      addEntries(this, iterable, adder, false);
    }
    static #check(o, name) { if (!isObject(o) || !(#t in o)) throw new TypeErr("WeakSet.prototype." + name + " called on an incompatible receiver"); }
    add(value) {
      WeakSet.#check(this, "add");
      if (!canHoldWeakly(value)) throw new TypeErr("Invalid value used in weak set");
      tableSet(this.#t, value, true);
      return this;
    }
    delete(value) { WeakSet.#check(this, "delete"); if (!canHoldWeakly(value)) return false; return tableDelete(this.#t, value); }
    has(value) { WeakSet.#check(this, "has"); if (!canHoldWeakly(value)) return false; return tableHas(this.#t, value); }
  }
  // 24.2.4 Set.prototype union / intersection / difference / symmetricDifference / isSubsetOf / isSupersetOf /
  // isDisjointFrom, with GetSetRecord (24.2.1.2)
  var setSize = Object.getOwnPropertyDescriptor(SP, "size").get, setValues = SP.values;
  function thisSet(o) { apply(setSize, o, []); return o; }   // RequireInternalSlot [[SetData]]
  function setRecord(obj) {
    if (!isObject(obj)) throw new TypeErr("the argument is not an object");
    var raw = obj.size, num = +raw;
    if (num !== num) throw new TypeErr("the argument's size is not a number");
    var size = num === Infinity || num === -Infinity ? num : (num < 0 ? -MathFloor(-num) : MathFloor(num));
    if (size === 0) size = 0;
    if (size < 0) throw new RangeErr("the argument's size is negative");
    var has = obj.has;
    if (!isCallable(has)) throw new TypeErr("the argument's has is not a function");
    var keys = obj.keys;
    if (!isCallable(keys)) throw new TypeErr("the argument's keys is not a function");
    return { set: obj, size: size, has: has, keys: keys };
  }
  function keysIter(rec) {
    var it = apply(rec.keys, rec.set, []);
    if (!isObject(it)) throw new TypeErr("keys() did not return an object");
    return { it: it, next: it.next };
  }
  function stepValue(k) {
    var r = callNext(k.next, k.it);
    if (!isObject(r)) throw new TypeErr("the iterator result is not an object");
    if (r.done) return DONE;
    return r.value;
  }
  var DONE = {};
  function canon(v) { return v === 0 ? 0 : v; }
  function closeIt(k) {
    var f = k.it.return;
    if (f !== undefined && f !== null) {
      if (!isCallable(f)) throw new TypeErr("Iterator return property must be callable");
      var r = apply(f, k.it, []);
      if (!isObject(r)) throw new TypeErr("return() result is not an object");
    }
  }
  // the receiver's own elements, through the captured iterator step (the receiver's traversal is not observable)
  var setIterNext = Object.getPrototypeOf(new SetCtor().values()).next;
  function copySet(o) { var r = new SetCtor(), it = apply(setValues, o, []), n; while (!(n = apply(setIterNext, it, [])).done) apply(setAdd, r, [n.value]); return r; }
  function eachOf(o, f) { var it = apply(setValues, o, []), n; while (!(n = apply(setIterNext, it, [])).done) if (f(n.value) === false) return false; return true; }
  var setMethods = {
    union(other) {
      var O = thisSet(this), rec = setRecord(other), k = keysIter(rec), r = copySet(O), v;
      while ((v = stepValue(k)) !== DONE) apply(setAdd, r, [canon(v)]);
      return r;
    },
    intersection(other) {
      var O = thisSet(this), rec = setRecord(other), r = new SetCtor(), v;
      if (apply(setSize, O, []) <= rec.size) {
        eachOf(O, function (e) { if (apply(rec.has, rec.set, [e])) apply(setAdd, r, [e]); });
      } else {
        var k = keysIter(rec);
        while ((v = stepValue(k)) !== DONE) { v = canon(v); if (apply(setHas, O, [v])) apply(setAdd, r, [v]); }
      }
      return r;
    },
    difference(other) {
      var O = thisSet(this), rec = setRecord(other), r = copySet(O), v;
      if (apply(setSize, O, []) <= rec.size) {
        // step 6: the elements of the copy as it was (has may change the this-value, not the copy)
        var elems = [], n = 0;
        eachOf(r, function (e) { CreateDataPropertyOrThrow(elems, n++, e); });
        for (var i = 0; i < n; i++) if (apply(rec.has, rec.set, [elems[i]])) apply(setDelete, r, [elems[i]]);
      } else {
        var k = keysIter(rec);
        while ((v = stepValue(k)) !== DONE) apply(setDelete, r, [canon(v)]);
      }
      return r;
    },
    symmetricDifference(other) {
      var O = thisSet(this), rec = setRecord(other), k = keysIter(rec), r = copySet(O), v;
      while ((v = stepValue(k)) !== DONE) {
        v = canon(v);
        var already = apply(setHas, r, [v]);
        if (apply(setHas, O, [v])) { if (already) apply(setDelete, r, [v]); }
        else if (!already) apply(setAdd, r, [v]);
      }
      return r;
    },
    isSubsetOf(other) {
      var O = thisSet(this), rec = setRecord(other);
      if (apply(setSize, O, []) > rec.size) return false;
      return eachOf(O, function (e) { if (!apply(rec.has, rec.set, [e])) return false; });
    },
    isSupersetOf(other) {
      var O = thisSet(this), rec = setRecord(other), v;
      if (apply(setSize, O, []) < rec.size) return false;
      var k = keysIter(rec);
      while ((v = stepValue(k)) !== DONE) if (!apply(setHas, O, [v])) { closeIt(k); return false; }
      return true;
    },
    isDisjointFrom(other) {
      var O = thisSet(this), rec = setRecord(other), v;
      if (apply(setSize, O, []) <= rec.size) {
        return eachOf(O, function (e) { if (apply(rec.has, rec.set, [e])) return false; });
      }
      var k = keysIter(rec);
      while ((v = stepValue(k)) !== DONE) if (apply(setHas, O, [v])) { closeIt(k); return false; }
      return true;
    }
  };
  var smk = Object.keys(setMethods);
  for (var si = 0; si < smk.length; si++) def(SP, smk[si], setMethods[smk[si]]);

  defineProperty(WeakMap.prototype, Symbol.toStringTag, { __proto__: null, value: "WeakMap", writable: false, enumerable: false, configurable: true });
  defineProperty(WeakSet.prototype, Symbol.toStringTag, { __proto__: null, value: "WeakSet", writable: false, enumerable: false, configurable: true });
  markIntrinsic(WeakMap);
  markIntrinsic(WeakSet);
  def(G, "WeakMap", WeakMap);
  def(G, "WeakSet", WeakSet);

  // Await Dictionary (stage 3): Promise.allKeyed / Promise.allSettledKeyed ( promises )
  var ownKeys = Reflect.ownKeys, getOwnPD = Reflect.getOwnPropertyDescriptor;
  // 27.2.1.5 NewPromiseCapability (the executor is an anonymous built-in-like function of length 2)
  function newPromiseCapability(C) {
    if (!isConstructor(C)) throw new TypeErr("Promise capability constructor is not a constructor");
    var resolve, reject;
    var executor = (0, (res, rej) => {
      if (resolve !== undefined) throw new TypeErr("Promise capability resolve already set");
      if (reject !== undefined) throw new TypeErr("Promise capability reject already set");
      resolve = res;
      reject = rej;
    });
    var promise = construct(C, [executor]);
    if (!isCallable(resolve)) throw new TypeErr("Promise capability resolve is not callable");
    if (!isCallable(reject)) throw new TypeErr("Promise capability reject is not callable");
    return { promise: promise, resolve: resolve, reject: reject };
  }
  function keyedResult(keys, values) {
    var r = create(null);
    for (var i = 0; i < keys.length; i++) CreateDataPropertyOrThrow(r, keys[i], values[i]);
    return r;
  }
  function keyedCombinator(C, promises, settled) {
    var cap = newPromiseCapability(C);
    var promiseResolve;
    try {
      promiseResolve = C.resolve;
      if (!isCallable(promiseResolve)) throw new TypeErr("Promise resolve is not callable");
    } catch (e) {
      apply(cap.reject, undefined, [e]);
      return cap.promise;
    }
    if (!isObject(promises)) {
      apply(cap.reject, undefined, [new TypeErr("Promise." + (settled ? "allSettledKeyed" : "allKeyed") + " requires an object")]);
      return cap.promise;
    }
    try {
      var allKeys = ownKeys(promises);
      var keys = newList(), values = newList(), remaining = { n: 1 }, index = 0;
      for (var i = 0; i < allKeys.length; i++) {
        var key = allKeys[i];
        var desc = getOwnPD(promises, key);
        if (desc === undefined || !desc.enumerable) continue;
        var value = promises[key];
        keys[index] = key;
        values[index] = undefined;
        var nextPromise = apply(promiseResolve, C, [value]);
        var onFulfilled, onRejected;
        if (settled) {
          var state = { called: false };   // [[AlreadyCalled]], shared by the element's two functions
          onFulfilled = settleElement(index, values, keys, cap, remaining, "fulfilled", state);
          onRejected = settleElement(index, values, keys, cap, remaining, "rejected", state);
        } else {
          onFulfilled = resolveElement(index, values, keys, cap, remaining);
          onRejected = cap.reject;
        }
        remaining.n++;
        var then = nextPromise.then;
        apply(then, nextPromise, [onFulfilled, onRejected]);
        index++;
      }
      if (--remaining.n === 0) apply(cap.resolve, undefined, [keyedResult(keys, values)]);
    } catch (e) {
      apply(cap.reject, undefined, [e]);
    }
    return cap.promise;
  }
  function resolveElement(index, values, keys, cap, remaining) {
    var alreadyCalled = false;
    return (0, (x) => {
      if (alreadyCalled) return undefined;
      alreadyCalled = true;
      values[index] = x;
      if (--remaining.n === 0) return apply(cap.resolve, undefined, [keyedResult(keys, values)]);
      return undefined;
    });
  }
  function settleElement(index, values, keys, cap, remaining, status, state) {
    return (0, (x) => {
      if (state.called) return undefined;
      state.called = true;
      var obj = {};
      CreateDataPropertyOrThrow(obj, "status", status);
      CreateDataPropertyOrThrow(obj, status === "fulfilled" ? "value" : "reason", x);
      values[index] = obj;
      if (--remaining.n === 0) return apply(cap.resolve, undefined, [keyedResult(keys, values)]);
      return undefined;
    });
  }
  var promiseStatics = {
    allKeyed(promises) { return keyedCombinator(this, promises, false); },
    allSettledKeyed(promises) { return keyedCombinator(this, promises, true); }
  };
  def(PromiseCtor, "allKeyed", promiseStatics.allKeyed);
  def(PromiseCtor, "allSettledKeyed", promiseStatics.allSettledKeyed);

  // 23.3 Uint8Array base64 / hex (ES2026)
  var U8 = Uint8Array, TAP = Object.getPrototypeOf(U8.prototype);
  var getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor;
  var taTag = getOwnPropertyDescriptor(TAP, Symbol.toStringTag).get;
  var taLength = getOwnPropertyDescriptor(TAP, "length").get;
  var taBuffer = getOwnPropertyDescriptor(TAP, "buffer").get;
  var abDetached = getOwnPropertyDescriptor(ArrayBuffer.prototype, "detached").get;
  var B64 = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  var B64URL = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
  // without a prototype: a code unit outside the alphabet finds nothing (an index a script put on Array.prototype or
  // Object.prototype is not inherited)
  var B64VAL = ObjectSetPrototypeOf([], null);
  for (var bi = 0; bi < 64; bi++) B64VAL[StringPrototypeCharCodeAt(B64, bi)] = bi;
  var SyntaxErr = SyntaxError;
  // 23.3.3.1 ValidateUint8Array, ValidateTypedArrayBounds (a detached buffer)
  // IsImmutableBuffer of a typed array's buffer (the immutable ArrayBuffer proposal), read through the intrinsic
  // getters (a SharedArrayBuffer has no immutable getter: false)
  var abImmutableDesc = Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, "immutable");
  var abImmutableGet = abImmutableDesc && abImmutableDesc.get;
  var taBufferGet = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(Uint8Array.prototype), "buffer").get;
  function viewImmutable(ta) {
    if (!abImmutableGet) return false;
    var b = apply(taBufferGet, ta, []);
    try { return apply(abImmutableGet, b, []); } catch (e) { return false; }
  }
  function validateU8(ta) {
    if (apply(taTag, ta, []) !== "Uint8Array") throw new TypeErr("not a Uint8Array");
  }
  // ValidateTypedArrayBounds then TypedArrayLength: a view that is detached or past the end of its shrunk buffer
  // is a TypeError (%TypedArray%.prototype.at validates it so, and reads nothing else)
  var taAt = TAP.at;
  function boundedLength(ta) {
    apply(taAt, ta, [0]);
    return apply(taLength, ta, []);
  }
  // 14.? GetOptionsObject
  function optionsObject(o) {
    if (o === undefined) return create(null);
    if (isObject(o)) return o;
    throw new TypeErr("options must be an object");
  }
  function alphabetOf(opts) {
    var a = opts.alphabet;
    if (a === undefined) a = "base64";
    if (a !== "base64" && a !== "base64url") throw new TypeErr("alphabet must be \"base64\" or \"base64url\"");
    return a;
  }
  function lastChunkOf(opts) {
    var l = opts.lastChunkHandling;
    if (l === undefined) l = "loose";
    if (l !== "loose" && l !== "strict" && l !== "stop-before-partial") throw new TypeErr("invalid lastChunkHandling");
    return l;
  }
  function isAsciiWs(c) { return c === 0x09 || c === 0x0A || c === 0x0C || c === 0x0D || c === 0x20; }
  // 23.3.3.7 FromBase64: { read, bytes, error }
  function fromBase64(string, alphabet, lastChunkHandling, maxLength) {
    if (maxLength === undefined) maxLength = 9007199254740991;
    var bytes = byteList();
    if (maxLength === 0) return { read: 0, bytes: bytes, error: null };
    var read = 0, chunk = byteList(), index = 0, length = string.length;
    function fail() { return { read: read, bytes: bytes, error: new SyntaxErr("invalid base64 string") }; }
    function decodeChunk(c, throwOnExtraBits) {
      var n = c.length;
      var v = (c[0] << 18) | (c[1] << 12) | ((n > 2 ? c[2] : 0) << 6) | (n > 3 ? c[3] : 0);
      var b0 = (v >> 16) & 255, b1 = (v >> 8) & 255, b2 = v & 255;
      if (n === 4) { bytes[bytes.length] = b0; bytes[bytes.length] = b1; bytes[bytes.length] = b2; return true; }
      if (n === 2) { if (throwOnExtraBits && b1 !== 0) return false; bytes[bytes.length] = b0; return true; }
      if (throwOnExtraBits && b2 !== 0) return false;
      bytes[bytes.length] = b0; bytes[bytes.length] = b1;
      return true;
    }
    for (;;) {
      while (index < length && isAsciiWs(StringPrototypeCharCodeAt(string, index))) index++;
      if (index === length) {
        if (chunk.length > 0) {
          if (lastChunkHandling === "stop-before-partial") return { read: read, bytes: bytes, error: null };
          if (lastChunkHandling === "strict") return fail();
          if (chunk.length === 1) return fail();
          decodeChunk(chunk, false);
        }
        return { read: length, bytes: bytes, error: null };
      }
      var c = StringPrototypeCharCodeAt(string, index);
      index++;
      if (c === 0x3D) {
        if (chunk.length < 2) return fail();
        while (index < length && isAsciiWs(StringPrototypeCharCodeAt(string, index))) index++;
        if (chunk.length === 2) {
          if (index === length) {
            if (lastChunkHandling === "stop-before-partial") return { read: read, bytes: bytes, error: null };
            return fail();
          }
          if (StringPrototypeCharCodeAt(string, index) === 0x3D) {
            index++;
            while (index < length && isAsciiWs(StringPrototypeCharCodeAt(string, index))) index++;
          }
        }
        if (index < length) return fail();
        if (!decodeChunk(chunk, lastChunkHandling === "strict")) return fail();
        return { read: length, bytes: bytes, error: null };
      }
      if (alphabet === "base64url") {
        if (c === 0x2B || c === 0x2F) return fail();
        if (c === 0x2D) c = 0x2B; else if (c === 0x5F) c = 0x2F;
      }
      var v = B64VAL[c];
      if (v === undefined) return fail();
      var remaining = maxLength - bytes.length;
      if ((remaining === 1 && chunk.length === 2) || (remaining === 2 && chunk.length === 3))
        return { read: read, bytes: bytes, error: null };
      chunk[chunk.length] = v;
      if (chunk.length === 4) {
        decodeChunk(chunk, false);
        chunk = byteList();
        read = index;
        if (bytes.length === maxLength) return { read: read, bytes: bytes, error: null };
      }
    }
  }
  // 23.3.3.8 FromHex
  function hexVal(c) {
    if (c >= 0x30 && c <= 0x39) return c - 0x30;
    if (c >= 0x61 && c <= 0x66) return c - 0x57;
    if (c >= 0x41 && c <= 0x46) return c - 0x37;
    return -1;
  }
  function fromHex(string, maxLength) {
    if (maxLength === undefined) maxLength = 9007199254740991;
    var length = string.length, bytes = byteList(), read = 0;
    if (length % 2 !== 0) return { read: 0, bytes: bytes, error: new SyntaxErr("odd number of hex digits") };
    while (read < length && bytes.length < maxLength) {
      var h = hexVal(StringPrototypeCharCodeAt(string, read)), l = hexVal(StringPrototypeCharCodeAt(string, read + 1));
      if (h < 0 || l < 0) return { read: read, bytes: bytes, error: new SyntaxErr("invalid hex digit") };
      read += 2;
      bytes[bytes.length] = h * 16 + l;
    }
    return { read: read, bytes: bytes, error: null };
  }
  // the decoders' byte and chunk lists: no prototype, so an index store reaches no setter a script put on
  // Array.prototype or Object.prototype, and is as fast as push (they are copied into a Uint8Array)
  function byteList() { return ObjectSetPrototypeOf([], null); }
  function newU8(bytes) {
    var ta = new U8(bytes.length);
    for (var i = 0; i < bytes.length; i++) ta[i] = bytes[i];
    return ta;
  }
  // defined by the literal (CreateDataPropertyOrThrow): an assignment would reach a setter on Object.prototype
  function resultObj(read, written) { return { read: read, written: written }; }
  var u8Statics = {
    fromBase64(string, options) {
      if (typeof string !== "string") throw new TypeErr("Uint8Array.fromBase64 requires a string");
      var opts = optionsObject(options);
      var alphabet = alphabetOf(opts), lch = lastChunkOf(opts);
      var r = fromBase64(string, alphabet, lch);
      if (r.error) throw r.error;
      return newU8(r.bytes);
    },
    fromHex(string) {
      if (typeof string !== "string") throw new TypeErr("Uint8Array.fromHex requires a string");
      var r = fromHex(string);
      if (r.error) throw r.error;
      return newU8(r.bytes);
    }
  };
  var u8Methods = {
    setFromBase64(string, options) {
      var into = this;
      validateU8(into);
      if (viewImmutable(into)) throw new TypeErr("setFromBase64 called on a view of an immutable ArrayBuffer");
      if (typeof string !== "string") throw new TypeErr("setFromBase64 requires a string");
      var opts = optionsObject(options);
      var alphabet = alphabetOf(opts), lch = lastChunkOf(opts);
      var byteLength = boundedLength(into);
      var r = fromBase64(string, alphabet, lch, byteLength);
      for (var i = 0; i < r.bytes.length; i++) into[i] = r.bytes[i];
      if (r.error) throw r.error;
      return resultObj(r.read, r.bytes.length);
    },
    setFromHex(string) {
      var into = this;
      validateU8(into);
      if (viewImmutable(into)) throw new TypeErr("setFromHex called on a view of an immutable ArrayBuffer");
      if (typeof string !== "string") throw new TypeErr("setFromHex requires a string");
      var byteLength = boundedLength(into);
      var r = fromHex(string, byteLength);
      for (var i = 0; i < r.bytes.length; i++) into[i] = r.bytes[i];
      if (r.error) throw r.error;
      return resultObj(r.read, r.bytes.length);
    },
    toBase64(options) {
      var o = this;
      validateU8(o);
      var opts = optionsObject(options);
      var alphabet = alphabetOf(opts);
      var omitPadding = !!opts.omitPadding;
      var n = boundedLength(o), A = alphabet === "base64" ? B64 : B64URL, out = "", i = 0;
      for (; i + 2 < n; i += 3) {
        var v = (o[i] << 16) | (o[i + 1] << 8) | o[i + 2];
        out += A[(v >> 18) & 63] + A[(v >> 12) & 63] + A[(v >> 6) & 63] + A[v & 63];
      }
      if (n - i === 1) {
        var v1 = o[i] << 16;
        out += A[(v1 >> 18) & 63] + A[(v1 >> 12) & 63] + (omitPadding ? "" : "==");
      } else if (n - i === 2) {
        var v2 = (o[i] << 16) | (o[i + 1] << 8);
        out += A[(v2 >> 18) & 63] + A[(v2 >> 12) & 63] + A[(v2 >> 6) & 63] + (omitPadding ? "" : "=");
      }
      return out;
    },
    toHex() {
      var o = this;
      validateU8(o);
      var n = boundedLength(o), out = "", H = "0123456789abcdef";
      for (var i = 0; i < n; i++) out += H[o[i] >> 4] + H[o[i] & 15];
      return out;
    }
  };
  // the optional options parameter is not counted in length
  defineProperty(u8Statics.fromBase64, "length", { __proto__: null, value: 1, writable: false, enumerable: false, configurable: true });
  defineProperty(u8Methods.setFromBase64, "length", { __proto__: null, value: 1, writable: false, enumerable: false, configurable: true });
  defineProperty(u8Methods.toBase64, "length", { __proto__: null, value: 0, writable: false, enumerable: false, configurable: true });
  def(U8, "fromBase64", u8Statics.fromBase64);
  def(U8, "fromHex", u8Statics.fromHex);
  var u8k = ["setFromBase64", "setFromHex", "toBase64", "toHex"];
  for (var ui = 0; ui < u8k.length; ui++) def(U8.prototype, u8k[ui], u8Methods[u8k[ui]]);

  // BigInt.asIntN / BigInt.asUintN (21.2.2.1, 21.2.2.2): ToIndex(bits), then ToBigInt(bigint)
  var BigCtor = BigInt, SymToPrimitive = Symbol.toPrimitive, RangeErr = RangeError;
  function toIndex(v) {
    if (typeof v === "bigint") throw new TypeErr("Cannot convert a BigInt to a number");
    var n = +v;
    n = n !== n ? 0 : n === Infinity || n === -Infinity ? n : (n < 0 ? MathCeil(n) : MathFloor(n));
    if (n < 0 || n > 9007199254740991) throw new RangeErr("index out of range");
    return n + 0;
  }
  function toBigInt(v) {
    if (isObject(v)) {
      var ex = v[SymToPrimitive], p;
      if (ex !== undefined && ex !== null) {
        if (!isCallable(ex)) throw new TypeErr("@@toPrimitive is not callable");
        p = apply(ex, v, ["number"]);
        if (isObject(p)) throw new TypeErr("@@toPrimitive returned an object");
      } else {
        var names = ["valueOf", "toString"], done = false;
        for (var i = 0; i < 2 && !done; i++) {
          var f = v[names[i]];
          if (isCallable(f)) { p = apply(f, v, []); if (!isObject(p)) done = true; }
        }
        if (!done) throw new TypeErr("Cannot convert object to primitive value");
      }
      v = p;
    }
    if (typeof v === "number") throw new TypeErr("Cannot convert a Number to a BigInt");
    return BigCtor(v);
  }
  function bitLength(b) { return BigIntPrototypeToString(b < 0n ? -b : b, 2).length; }
  var bigStatics = {
    asIntN(bits, bigint) {
      bits = toIndex(bits);
      bigint = toBigInt(bigint);
      if (bits === 0) return 0n;
      if (bitLength(bigint) < bits) return bigint;
      var m = 1n << BigCtor(bits), r = bigint % m;
      if (r < 0n) r += m;
      if (r >= (m >> 1n)) r -= m;
      return r;
    },
    asUintN(bits, bigint) {
      bits = toIndex(bits);
      bigint = toBigInt(bigint);
      if (bits === 0) return 0n;
      if (bigint >= 0n && bitLength(bigint) <= bits) return bigint;
      var m = 1n << BigCtor(bits), r = bigint % m;
      if (r < 0n) r += m;
      return r;
    }
  };
  def(BigCtor, "asIntN", bigStatics.asIntN);
  def(BigCtor, "asUintN", bigStatics.asUintN);

  // WeakRef and FinalizationRegistry (26.1, 26.2) over Goccia.Weak's boxes: a box holds its target weakly, and the
  // collector clears it once the target is unreachable. A registry's cells keep their held values strongly; when a
  // cell's target dies the event loop runs the cleanup, one cell per job (9.13), until none is left.
  var symKeyFor = Symbol.keyFor, SymToStringTag = Symbol.toStringTag;
  function canBeHeldWeakly(v) {
    if (isObject(v)) return true;
    return typeof v === "symbol" && symKeyFor(v) === undefined;
  }
  function sameValue(a, b) { return a === b ? (a !== 0 || 1 / a === 1 / b) : (a !== a && b !== b); }
  // 10.1.13 OrdinaryCreateFromConstructor(constructor, intrinsicDefaultProto): an object whose [[Prototype]] is
  // newTarget's "prototype", or the intrinsic of newTarget's realm when that is not an object
  function createFrom(newTarget, fallback) {
    var p = newTarget.prototype;
    if (!isObject(p)) p = markIntrinsic(fallback, newTarget);   // the intrinsic of newTarget's realm
    return create(p);
  }
  // WeakRef and FinalizationRegistry check their argument before OrdinaryCreateFromConstructor reads
  // NewTarget.prototype (26.1.1.1 step 2, 26.2.1.1 step 2). A class constructor would create its object first, so
  // each public class extends null, whose constructor creates nothing and returns the object it makes once the
  // check passes; the class around it gives that object its internal slots as private fields, which the public
  // class's methods read.
  class Stamp { constructor(o) { return o; } }
  var WeakRef;
  class WeakRefSlots extends Stamp {
    #box;
    constructor(o, target) {
      super(o);
      this.#box = weakBox(target, false);
      // 26.1.1.1 step 4: AddToKeptObjects(target)
      weakKeep(target);
    }
    static {
      WeakRef = class WeakRef extends null {
        // 26.1.1.1 WeakRef ( target )
        constructor(target) {
          // step 2
          if (!canBeHeldWeakly(target)) throw new TypeErr("WeakRef: target must be an object or a non-registered symbol");
          // step 3
          return new WeakRefSlots(createFrom(new.target, WeakRef.prototype), target);
        }
        deref() {
          // 26.1.4.1.1 WeakRefDeref: a live target is kept for the rest of the job
          var target = weakGet(this.#box);
          if (target !== undefined) weakKeep(target);
          return target;
        }
      };
    }
  }
  ObjectSetPrototypeOf(WeakRef.prototype, Object.prototype);
  defineProperty(WeakRef.prototype, SymToStringTag, { __proto__: null, value: "WeakRef", writable: false, enumerable: false, configurable: true });
  markIntrinsic(WeakRef);
  def(G, "WeakRef", WeakRef);
  // every registry, held weakly (a registry nothing reaches never calls back); dropped as they die
  var registries = [], registriesAtSweep = 16;
  // cells whose target died, waiting for their cleanup job: { registry, cell }
  var cleanupQueue = [];
  var FinalizationRegistry;
  class FinalizationRegistrySlots extends Stamp {
    #callback;
    #cells;   // { box (weak target and strong held value), token (a box, or undefined), done, queued }
    constructor(o, cleanupCallback) {
      super(o);
      this.#callback = cleanupCallback;
      this.#cells = [];
      if (registries.length >= registriesAtSweep) {
        var live = [];
        for (var i = 0; i < registries.length; i++) if (weakGet(registries[i]) !== undefined) push(live, registries[i]);
        registries = live;
        registriesAtSweep = live.length * 2 + 16;
      }
      push(registries, weakBox(this, false));
    }
    static {
      FinalizationRegistry = class FinalizationRegistry extends null {
        // 26.2.1.1 FinalizationRegistry ( cleanupCallback )
        constructor(cleanupCallback) {
          // step 2
          if (!isCallable(cleanupCallback)) throw new TypeErr("FinalizationRegistry: cleanup must be callable");
          // step 3
          return new FinalizationRegistrySlots(createFrom(new.target, FinalizationRegistry.prototype), cleanupCallback);
        }
        register(target, heldValue, unregisterToken = undefined) {
          var cells = this.#cells;
          if (!canBeHeldWeakly(target)) throw new TypeErr("register: target must be an object or a non-registered symbol");
          if (sameValue(target, heldValue)) throw new TypeErr("register: target and held value must differ");
          if (!canBeHeldWeakly(unregisterToken)) {
            if (unregisterToken !== undefined) throw new TypeErr("register: invalid unregister token");
            unregisterToken = undefined;
          }
          push(cells, {
            box: weakBox(target, true, heldValue),
            token: unregisterToken === undefined ? undefined : weakBox(unregisterToken, false),
            done: false,
            queued: false
          });
          return undefined;
        }
        unregister(unregisterToken) {
          var cells = this.#cells;
          if (!canBeHeldWeakly(unregisterToken)) throw new TypeErr("unregister: invalid unregister token");
          var removed = false;
          for (var i = cells.length - 1; i >= 0; i--) {
            var c = cells[i];
            if (c.done || c.token === undefined || weakGet(c.box) === null) continue;
            var t = weakGet(c.token);
            if (t !== undefined && sameValue(t, unregisterToken)) {
              // a cell whose target died stays registered until its job runs: removing it here cancels that job
              c.done = true;
              weakTakeHeld(c.box);
              for (var j = i + 1; j < cells.length; j++) cells[j - 1] = cells[j];
              cells.length--;
              removed = true;
            }
          }
          return removed;
        }
        static {
          // the dead cells of every live registry, the most recently registered first; finished cells dropped
          function collectDead() {
            var live = [];
            for (var i = 0; i < registries.length; i++) {
              var reg = weakGet(registries[i]);
              if (reg === undefined) continue;
              push(live, registries[i]);
              var cells = reg.#cells, keep = [];
              for (var j = 0; j < cells.length; j++)
                if (!cells[j].done && weakGet(cells[j].box) !== null) push(keep, cells[j]);
              reg.#cells = keep;
              for (var k = keep.length - 1; k >= 0; k--) {
                var c = keep[k];
                if (!c.queued && weakGet(c.box) === undefined) {
                  c.queued = true;
                  push(cleanupQueue, { registry: reg, cell: c });
                }
              }
            }
            registries = live;
          }
          // one cleanup job (9.12 CleanupFinalizationRegistry for one cell); true while more wait
          weakSetCleanup(function () {
            if (cleanupQueue.length === 0) collectDead();
            while (cleanupQueue.length > 0) {
              var e = ArrayPrototypeShift(cleanupQueue);
              if (e.cell.done) continue;
              e.cell.done = true;
              apply(e.registry.#callback, undefined, [weakTakeHeld(e.cell.box)]);
              return cleanupQueue.length > 0;
            }
            return false;
          }, cleanupQueue);
        }
      };
    }
  }
  ObjectSetPrototypeOf(FinalizationRegistry.prototype, Object.prototype);
  defineProperty(FinalizationRegistry.prototype, SymToStringTag, { __proto__: null, value: "FinalizationRegistry", writable: false, enumerable: false, configurable: true });
  markIntrinsic(FinalizationRegistry);
  def(G, "FinalizationRegistry", FinalizationRegistry);

  // escape and unescape (B.2.1.1, B.2.1.2): code units read by index and through the captured charCodeAt, so a
  // script that replaces a String.prototype method does not change their results
  var hexDigits = "0123456789ABCDEF", fromCharCode = String.fromCharCode;
  var Str = String;
  function toStr(v) { if (typeof v === "symbol") throw new TypeErr("Cannot convert a Symbol to a string"); return Str(v); }
  // the unescaped set of B.2.1.1 step 4: the ASCII word characters (A-Z, a-z, 0-9, _) and @*+-./
  function unescapedUnit(c) {
    return (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || (c >= 48 && c <= 57) || c === 95 || c === 64 ||
      c === 42 || c === 43 || c === 45 || c === 46 || c === 47;
  }
  // the value of the hex digit code unit c (HexDigits[~Sep]: 0-9, A-F, a-f), or -1
  function hexValue(c) {
    if (c >= 48 && c <= 57) return c - 48;
    if (c >= 65 && c <= 70) return c - 55;
    if (c >= 97 && c <= 102) return c - 87;
    return -1;
  }
  var annexB = {
    escape(string) {
      var s = toStr(string), r = "";
      for (var i = 0; i < s.length; i++) {
        var c = apply(strCharCodeAt, s, [i]);
        if (unescapedUnit(c)) r += s[i];
        else if (c < 256) r += "%" + hexDigits[c >> 4] + hexDigits[c & 15];
        else r += "%u" + hexDigits[c >> 12] + hexDigits[(c >> 8) & 15] + hexDigits[(c >> 4) & 15] + hexDigits[c & 15];
      }
      return r;
    },
    unescape(string) {
      var s = toStr(string), r = "", n = s.length;
      // the value of the k hex digits at s[i], or -1
      function hex(i, k) {
        var v = 0;
        for (var j = 0; j < k; j++) {
          var d = hexValue(apply(strCharCodeAt, s, [i + j]));
          if (d < 0) return -1;
          v = v * 16 + d;
        }
        return v;
      }
      for (var i = 0; i < n; i++) {
        var ch = s[i];
        if (ch === "%") {
          // B.2.1.2 step 5.b: %uXXXX when six code units remain and the next is u, else %XX when three remain;
          // a % whose digits are not hex digits stays as it is
          if (i + 6 <= n && s[i + 1] === "u") {
            var u = hex(i + 2, 4);
            if (u >= 0) { r += fromCharCode(u); i += 5; continue; }
          } else if (i + 3 <= n) {
            var b = hex(i + 1, 2);
            if (b >= 0) { r += fromCharCode(b); i += 2; continue; }
          }
        }
        r += ch;
      }
      return r;
    }
  };
  def(G, "escape", annexB.escape);
  def(G, "unescape", annexB.unescape);

  // ---- 20.1.2.7 Object.fromEntries, 20.1.2.13 Object.hasOwn, B.2.2.2-5 the legacy accessor methods ----
  var getOwnDesc = Object.getOwnPropertyDescriptor, getProto = Object.getPrototypeOf, ownKeys = Reflect.ownKeys;
  var hasOwnProp = Object.prototype.hasOwnProperty, ToObj = Object;
  var objectStatics = {
    fromEntries(iterable) {
      var notIterableText = "Object.fromEntries requires an iterable of key-value pairs";
      if (iterable === undefined || iterable === null) throw new TypeErr(notIterableText);
      var o = {}, m = iterable[SymIterator];
      if (!isCallable(m)) throw new TypeErr(notIterableText);
      var it = apply(m, iterable, []);
      if (!isObject(it)) throw new TypeErr("Object.fromEntries: the iterator is not an object");
      var next = it.next;
      for (;;) {
        var r = callNext(next, it);
        if (!isObject(r)) throw new TypeErr("Object.fromEntries: the iterator result is not an object");
        if (r.done) return o;
        var e = r.value;
        try {
          if (!isObject(e)) throw new TypeErr("Iterator value " + StringCtor(e) + " is not an entry object");
          var k = e[0], v = e[1];
          CreateDataPropertyOrThrow(o, k, v);
        } catch (err) {
          // IteratorClose with a throw completion: the error of return() is not observed
          try { var ret = it["return"]; if (ret !== undefined && ret !== null) apply(ret, it, []); } catch (ignored) {}
          throw err;
        }
      }
    },
    hasOwn(o, k) {
      if (o === undefined || o === null) throw new TypeErr("Object.hasOwn called on null or undefined");
      return apply(hasOwnProp, ToObj(o), [k]);
    }
  };
  def(Object, "fromEntries", objectStatics.fromEntries);
  def(Object, "hasOwn", objectStatics.hasOwn);
  // an accessor descriptor's get or set, undefined for a data descriptor (which has no such own field: reading it
  // would find one a script put on Object.prototype)
  function accessorHalf(d, k) { return apply(hasOwnProp, d, [k]) ? d[k] : undefined; }
  // a data descriptor's value, undefined for an accessor descriptor
  function dataValue(d) { return apply(hasOwnProp, d, ["value"]) ? d.value : undefined; }
  var legacyAccessors = {
    __defineGetter__(k, f) {
      if (this === undefined || this === null) throw new TypeErr("Object.prototype.__defineGetter__ called on null or undefined");
      var o = ToObj(this);
      if (!isCallable(f)) throw new TypeErr("Object.prototype.__defineGetter__: the getter is not a function");
      defineProperty(o, k, { __proto__: null, get: f, enumerable: true, configurable: true });
    },
    __defineSetter__(k, f) {
      if (this === undefined || this === null) throw new TypeErr("Object.prototype.__defineSetter__ called on null or undefined");
      var o = ToObj(this);
      if (!isCallable(f)) throw new TypeErr("Object.prototype.__defineSetter__: the setter is not a function");
      defineProperty(o, k, { __proto__: null, set: f, enumerable: true, configurable: true });
    },
    __lookupGetter__(k) {
      if (this === undefined || this === null) throw new TypeErr("Object.prototype.__lookupGetter__ called on null or undefined");
      var o = ToObj(this), key = ownKeys({ [k]: 0 })[0];
      for (; o !== null; o = getProto(o)) { var d = getOwnDesc(o, key); if (d) return accessorHalf(d, "get"); }
    },
    __lookupSetter__(k) {
      if (this === undefined || this === null) throw new TypeErr("Object.prototype.__lookupSetter__ called on null or undefined");
      var o = ToObj(this), key = ownKeys({ [k]: 0 })[0];
      for (; o !== null; o = getProto(o)) { var d = getOwnDesc(o, key); if (d) return accessorHalf(d, "set"); }
    }
  };
  def(Object.prototype, "__defineGetter__", legacyAccessors.__defineGetter__);
  def(Object.prototype, "__defineSetter__", legacyAccessors.__defineSetter__);
  def(Object.prototype, "__lookupGetter__", legacyAccessors.__lookupGetter__);
  def(Object.prototype, "__lookupSetter__", legacyAccessors.__lookupSetter__);

  // ---- 22.1.2.2 String.fromCodePoint, 22.1.2.4 String.raw (ToString as a template literal does it) ----
  var fromCharCode = String.fromCharCode, floor = Math.floor, min = Math.min;
  var stringStatics = {
    fromCodePoint(codePoint) {
      var s = "";
      for (var i = 0; i < arguments.length; i++) {
        var c = +arguments[i];
        if (c !== c || c === Infinity || c === -Infinity || c !== (c < 0 ? -floor(-c) : floor(c)) || c < 0 || c > 0x10FFFF)
          throw new RangeErr("Invalid code point " + c);
        if (c < 0x10000) s += fromCharCode(c);
        else { c -= 0x10000; s += fromCharCode(0xD800 + (c >> 10), 0xDC00 + (c & 0x3FF)); }
      }
      return s;
    },
    raw(template) {
      if (template === undefined || template === null) throw new TypeErr("String.raw requires a template object");
      var raw = ToObj(template).raw;
      if (raw === undefined || raw === null) throw new TypeErr("String.raw requires a template object with raw strings");
      var literals = ToObj(raw), len = +literals.length;
      len = len !== len || len <= 0 ? 0 : (len === Infinity ? 9007199254740991 : min(floor(len), 9007199254740991));
      if (len === 0) return "";
      var r = "";
      for (var i = 0; ; i++) {
        r += `${literals[i]}`;
        if (i + 1 === len) return r;
        if (i + 1 < arguments.length) r += `${arguments[i + 1]}`;
      }
    }
  };
  def(String, "fromCodePoint", stringStatics.fromCodePoint);
  def(String, "raw", stringStatics.raw);

  // ---- 21.3.2.34 Math.sumPrecise ( items ): the exact sum rounded once (Shewchuk's partials, the 2^1024 overflow
  // counted apart, then Python fsum's half-even correction) ----
  var abs = Math.abs, MAX_DOUBLE = 1.7976931348623157e308, PENULTIMATE_DOUBLE = 1.7976931348623155e308;
  var MAX_ULP = MAX_DOUBLE - PENULTIMATE_DOUBLE, TWO_1023 = 8.98846567431158e307;
  var mathStatics = {
    sumPrecise(items) {
      // GetIterator(items, sync): its method read once, here; the loop steps it (and closes it on a throw) through a
      // record of its own
      var m = getMethod(items, SymIterator, "Math.sumPrecise: argument is not iterable");
      if (m === undefined) throw new TypeErr("Math.sumPrecise: argument is not iterable");
      var source = { __proto__: null };
      source[SymIterator] = function () { return apply(m, items, []); };
      var partials = [], overflow = 0, state = 0;   // 0 minus zero, 1 finite, 2 +Infinity, 3 -Infinity, 4 NaN
      var hi, lo, x, y, t, i, used;
      for (var value of source) {
        if (typeof value !== "number") throw new TypeErr("Math.sumPrecise: an item is not a number");
        if (state === 4) continue;
        if (value !== value) state = 4;
        else if (value === Infinity) state = state === 3 ? 4 : 2;
        else if (value === -Infinity) state = state === 2 ? 4 : 3;
        else if ((value !== 0 || 1 / value > 0) && (state === 0 || state === 1)) {
          state = 1;
          x = value; used = 0;
          for (i = 0; i < partials.length; i++) {
            y = partials[i];
            if (abs(x) < abs(y)) { t = x; x = y; y = t; }
            hi = x + y; lo = y - (hi - x);
            if (hi === Infinity || hi === -Infinity) {
              var sign = hi === Infinity ? 1 : -1;
              overflow += sign;
              x = (x - sign * TWO_1023) - sign * TWO_1023;
              if (abs(x) < abs(y)) { t = x; x = y; y = t; }
              hi = x + y; lo = y - (hi - x);
            }
            if (lo !== 0) partials[used++] = lo;
            x = hi;
          }
          partials.length = used;
          if (x !== 0) push(partials, x);
        }
      }
      if (state === 4) return NaN;
      if (state === 2) return Infinity;
      if (state === 3) return -Infinity;
      if (state === 0) return -0;
      var n = partials.length - 1;
      hi = 0; lo = 0;
      if (overflow !== 0) {
        var next = n >= 0 ? partials[n] : 0;
        n--;
        if (abs(overflow) > 1 || (overflow > 0 && next > 0) || (overflow < 0 && next < 0))
          return overflow > 0 ? Infinity : -Infinity;
        x = overflow * TWO_1023; y = next / 2;
        hi = x + y; lo = y - (hi - x);
        lo *= 2;
        if (abs(2 * hi) === Infinity) {
          if (hi > 0) return hi === TWO_1023 && lo === -(MAX_ULP / 2) && n >= 0 && partials[n] < 0 ? MAX_DOUBLE : Infinity;
          return hi === -TWO_1023 && lo === MAX_ULP / 2 && n >= 0 && partials[n] > 0 ? -MAX_DOUBLE : -Infinity;
        }
        if (lo !== 0) { partials[n + 1] = lo; n++; lo = 0; }
        hi *= 2;
      }
      while (n >= 0) {
        x = hi; y = partials[n]; n--;
        hi = x + y; lo = y - (hi - x);
        if (lo !== 0) break;
      }
      if (n >= 0 && ((lo < 0 && partials[n] < 0) || (lo > 0 && partials[n] > 0))) {
        y = lo * 2; x = hi + y;
        if (y === x - hi) hi = x;
      }
      return hi;
    }
  };
  def(Math, "sumPrecise", mathStatics.sumPrecise);

  // ---------------- enum declarations (TC39 proposal-enum, as GocciaScript has them) ----------------
  // opIntrinsic INTRINSIC_ENUM_FINALIZE: the end of the proposal's desugaring. e is the enum object itself (made with
  // a null prototype, which an initializer may have changed), on which the declaration defined each member in turn,
  // enumerable but neither writable nor configurable, and names the member names in declaration order, each once.
  // Each member must be a Number, String, Symbol or BigInt (checked here, after every initializer ran); Symbol.iterator yields
  // [name, value] entries in declaration order ("for each declared enum member, in document order", which no
  // object's own-key order keeps) and Symbol.toStringTag is the name; then e is made non-extensible. A member cannot
  // be missing or changed here: once defined it is non-configurable, so an initializer could neither delete nor
  // redefine it
  var preventExtensions = Object.preventExtensions, ArrayValues = Array.prototype.values;
  var SymToStringTag = Symbol.toStringTag;
  function enumFinalize(e, name, names) {
    var entries = [];
    for (var i = 0; i < names.length; i++) {
      var k = names[i], v = e[k], t = typeof v;
      if (t !== "number" && t !== "string" && t !== "symbol" && t !== "bigint")
        throw new TypeErr("Enum member '" + k + "' must be a number, string, symbol, or bigint");
      push(entries, [k, v]);
    }
    var iterate = { "[Symbol.iterator]"() { return apply(ArrayValues, entries, []); } }["[Symbol.iterator]"];
    defineProperty(e, SymIterator, { __proto__: null, value: iterate, writable: false, enumerable: false, configurable: false });
    defineProperty(e, SymToStringTag, { __proto__: null, value: name, writable: false, enumerable: false, configurable: false });
    preventExtensions(e);
    return e;
  }

  // ---------------- pattern matching (TC39 proposal-pattern-matching, as GocciaScript has it) ----------------
  // the compiler lowers is / match patterns to control flow and these helpers (opIntrinsic, INTRINSIC_MATCH_*)
  var SymCustomMatcher = Symbol("Symbol.customMatcher");
  defineProperty(Symbol, "customMatcher", { __proto__: null, value: SymCustomMatcher, writable: false, enumerable: false, configurable: false });
  var fnToString = Function.prototype.toString;
  var getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor, ObjectCtor = Object;
  // a matcher's Symbol.customMatcher method, undefined when it has none
  function customMatcherOf(m) {
    if (!isObject(m)) return undefined;
    var f = m[SymCustomMatcher];
    if (f === undefined || f === null) return undefined;
    if (!isCallable(f)) throw new TypeErr("Symbol.customMatcher must be callable");
    return f;
  }
  // a class (or a built-in constructor) matches its instances; a plain function only itself
  function isClassLike(f) {
    if (!isCallable(f) || !isConstructor(f)) return false;
    var src;
    try { src = apply(fnToString, f, []); } catch (e) { return false; }
    return apply(strSlice, src, [0, 5]) === "class" || apply(strSlice, src, [-15]) === "[native code] }";
  }
  // the built-in constructors whose patterns test a value's type: 0 when m is none of them
  function typeMatch(m, v) {
    if (m === ObjectCtor) return isObject(v) ? 1 : 2;
    if (m === ArrayCtor) return isArray(v) ? 1 : 2;
    if (m === StringCtor) return typeof v === "string" ? 1 : 2;
    if (m === NumberCtor) return typeof v === "number" ? 1 : 2;
    if (m === BooleanCtor) return typeof v === "boolean" ? 1 : 2;
    if (m === FunctionCtor) return isCallable(v) ? 1 : 2;
    if (m === BigIntCtor) return typeof v === "bigint" ? 1 : 2;
    if (m === SymbolCtor) return typeof v === "symbol" ? 1 : 2;
    return 0;
  }
  function matchValue(subject, m) {
    var f = customMatcherOf(m);
    if (f !== undefined) return !!apply(f, m, [subject, { matchType: "boolean" }]);
    var t = typeMatch(m, subject);
    if (t !== 0) return t === 1;
    if (isClassLike(m)) return subject instanceof m;
    return subject === m ? (subject !== 0 || 1 / subject === 1 / m) : (subject !== subject && m !== m);
  }
  function matchHas(subject, key) {
    if (subject === undefined || subject === null) return false;
    return key in ObjectCtor(subject);
  }
  // an iterable's values as an array; undefined when the value is not iterable
  function matchList(v) {
    if (v === undefined || v === null) return undefined;
    var m = ObjectCtor(v)[SymIterator];
    if (m === undefined || m === null) return undefined;
    if (!isCallable(m)) throw notIterable(v);
    var it = apply(m, v, []);
    if (!isObject(it)) throw new TypeErr("Result of the Symbol.iterator method is not an object");
    var next = it.next, out = [];
    for (;;) {
      var r = callNext(next, it);
      if (!isObject(r)) throw new TypeErr("Iterator result is not an object");
      if (r.done) return out;
      push(out, r.value);
    }
  }
  function matchExtract(subject, m) {
    var f = customMatcherOf(m);
    if (f === undefined) {
      if (isClassLike(m)) return subject instanceof m ? [] : false;
      throw new TypeErr("Extractor pattern requires a custom matcher");
    }
    var r = apply(f, m, [subject, { matchType: "extractor" }]);
    if (r === true) return [];
    if (r === false) return false;
    var list = matchList(r);
    if (list === undefined) throw new TypeErr("Extractor pattern result must be true, false, or iterable");
    return list;
  }
  // an object pattern's rest: the subject's own enumerable properties but the keys matched
  function matchRest(subject, keys) {
    var out = {}, src = ObjectCtor(subject), own = ownKeys(src);
    for (var i = 0; i < own.length; i++) {
      var k = own[i], skip = false;
      for (var j = 0; j < keys.length; j++) {
        var x = keys[j];
        if (typeof x !== "symbol") x = "" + x;
        if (x === k) { skip = true; break; }
      }
      if (skip) continue;
      var d = getOwnPropertyDescriptor(src, k);
      if (d !== undefined && d.enumerable)
        CreateDataPropertyOrThrow(out, k, src[k]);
    }
    return out;
  }
  // a new array of a's elements from start on (Array.prototype.slice would look up a's constructor and Symbol.species)
  function matchSlice(a, start) {
    var r = [];
    for (var i = start; i < a.length; i++) CreateDataPropertyOrThrow(r, r.length, a[i]);
    return r;
  }
  function matchFail() { throw new TypeErr("No pattern matched"); }


  // ---------------- decorators (TC39 proposal-decorators, as GocciaScript has them) ----------------
  // the compiler calls these through opIntrinsic (INTRINSIC_DEC_*): a decorated class definition's session holds its
  // class (a class decorator can replace it), its metadata object and the initializers its decorators added
  var SymMetadata = Symbol("Symbol.metadata"), symDescription = Object.getOwnPropertyDescriptor(Symbol.prototype, "description").get;
  defineProperty(Symbol, "metadata", { __proto__: null, value: SymMetadata, writable: false, enumerable: false, configurable: false });
  function decBegin(cls, parent, name) {
    var pm = null;
    if (isObject(parent)) { var m = parent[SymMetadata]; if (isObject(m)) pm = m; }
    // a name from a computed key (a symbol's description in brackets)
    // the symbol's [[Description]] through the captured getter (SetFunctionName, 10.2.9)
    if (typeof name === "symbol") { var desc = apply(symDescription, name, []); name = desc === undefined ? "" : "[" + desc + "]"; }
    // fieldInits and fieldExtra are read and filled by an element's index (listAt, decField): made without a
    // prototype when a field or auto-accessor is first decorated (null until then), so that an index accessor a
    // script put on Array.prototype or Object.prototype is not reached. The others are appended to with
    // defineProperty and read within their length.
    return { cls: cls, orig: cls, proto: cls.prototype, name: name, meta: create(pm), fieldInits: null,
      fieldExtra: null, instInits: [], staticInits: [], classInits: [] };
  }
  // a context's addInitializer: adds to list until its decorator has returned
  function makeAddInitializer(state, list) {
    return {
      addInitializer(fn) {
        if (state.done) throw new TypeErr("Cannot add initializers after decoration has completed");
        if (!isCallable(fn)) throw new TypeErr("Initializer must be a function");
        push(list, fn);
      }
    }.addInitializer;
  }
  function listAt(lists, i) { var l = lists[i]; if (l === undefined) { l = newList(); lists[i] = l; } return l; }
  function runAll(list, self) { for (var i = 0; i < list.length; i++) apply(list[i], self, []); }
  var RETURN_MESSAGES = { method: "Method decorator must return a function or undefined",
    getter: "Getter decorator must return a function or undefined",
    setter: "Setter decorator must return a function or undefined",
    field: "Field decorator must return a function or undefined" };
  // one decorator of element idx (kind method, getter, setter, field or accessor; flags 1 static, 2 private): the
  // element's value after it (a private element's method or accessor half; a public one is redefined here)
  function decElement(sess, dec, idx, kind, key, flags, value, pn) {
    if (!isCallable(dec)) throw new TypeErr("Decorator must be a function");
    var isStatic = (flags & 1) !== 0, isPrivate = (flags & 2) !== 0;
    var target = isStatic ? sess.orig : sess.proto, fieldLike = kind === "field" || kind === "accessor";
    var acc = {
      get(o) { return isPrivate ? privGet(o, pn) : o[key]; },
      set(o, v) { if (isPrivate) privSet(o, pn, v); else o[key] = v; },
      has(o) { return isPrivate ? privHas(o, pn) : key in o; }
    };
    // its get, set and has defined by the literal (CreateDataPropertyOrThrow): an assignment would reach a setter a
    // script put on Object.prototype
    var access = kind === "setter" ? { set: acc.set, has: acc.has }
      : fieldLike ? { get: acc.get, set: acc.set, has: acc.has } : { get: acc.get, has: acc.has };
    var state = { done: false };
    if (fieldLike && sess.fieldInits === null) { sess.fieldInits = newList(); sess.fieldExtra = newList(); }
    var list = fieldLike ? listAt(sess.fieldExtra, idx) : isStatic ? sess.staticInits : sess.instInits;
    // a computed key that is an integer stays a number for the element's own definition (opToPropKey); the context
    // names the element by its property key, a string or a symbol (CreateDecoratorContextObject)
    var ctx = { kind: kind, name: typeof key === "number" ? "" + key : key, static: isStatic,
      private: isPrivate, access: access, metadata: sess.meta, addInitializer: makeAddInitializer(state, list) };
    if (kind === "accessor") {
      if (isPrivate) value = { get() { return privGet(this, pn); }, set(v) { privSet(this, pn, v); } };
      else { var d = getOwnPropertyDescriptor(target, key); value = { get: accessorHalf(d, "get"), set: accessorHalf(d, "set") }; }
    } else if (!isPrivate && kind !== "field") {
      var cd = getOwnPropertyDescriptor(target, key);
      // (a later element of the same name may have replaced the one decorated: read only what the descriptor owns)
      if (cd !== undefined) value = kind === "method" ? dataValue(cd) : accessorHalf(cd, kind === "getter" ? "get" : "set");
    }
    var r;
    r = apply(dec, undefined, [value, ctx]);
    state.done = true;   // a decorator that threw never finished its decoration
    if (kind === "accessor") {
      if (r === undefined) return value;
      if (!isObject(r)) throw new TypeErr("Accessor decorator must return an object or undefined");
      var g = r.get, st = r.set, init = r.init;
      if (g !== undefined && !isCallable(g)) throw new TypeErr("Accessor decorator get must be a function");
      if (st !== undefined && !isCallable(st)) throw new TypeErr("Accessor decorator set must be a function");
      if (init !== undefined) {
        if (!isCallable(init)) throw new TypeErr("Accessor decorator init must be a function");
        push(listAt(sess.fieldInits, idx), init);
      }
      var nv = { get: g !== undefined ? g : value.get, set: st !== undefined ? st : value.set };
      if (!isPrivate) defineProperty(target, key, { __proto__: null, get: nv.get, set: nv.set, enumerable: true, configurable: true });
      return nv;
    }
    if (r === undefined) return value;
    if (!isCallable(r)) throw new TypeErr(RETURN_MESSAGES[kind]);
    if (kind === "field") { push(listAt(sess.fieldInits, idx), r); return undefined; }
    if (!isPrivate) {
      if (kind === "method") defineProperty(target, key, { __proto__: null, value: r, writable: true, enumerable: false, configurable: true });
      else {
        var od = getOwnPropertyDescriptor(target, key);
        if (kind === "getter") defineProperty(target, key, { __proto__: null, get: r, set: od !== undefined ? accessorHalf(od, "set") : undefined, enumerable: false, configurable: true });
        else defineProperty(target, key, { __proto__: null, get: od !== undefined ? accessorHalf(od, "get") : undefined, set: r, enumerable: false, configurable: true });
      }
    }
    return r;
  }
  function decClass(sess, dec) {
    if (!isCallable(dec)) throw new TypeErr("Decorator must be a function");
    var state = { done: false };
    var ctx = { kind: "class", name: sess.name, addInitializer: makeAddInitializer(state, sess.classInits), metadata: sess.meta };
    var r;
    r = apply(dec, undefined, [sess.cls, ctx]);
    state.done = true;
    if (r !== undefined) {
      if (!isConstructor(r)) throw new TypeErr("Class decorator must return a class or undefined");
      sess.cls = r;
    }
  }
  // a field's (or auto-accessor's) initial value through the initializers its decorators returned
  function decField(sess, idx, self, v) {
    var l = sess.fieldInits === null ? undefined : sess.fieldInits[idx];
    if (l !== undefined) for (var i = 0; i < l.length; i++) v = apply(l[i], self, [v]);
    return v;
  }
  function decFieldExtra(sess, idx, self) { var l = sess.fieldExtra === null ? undefined : sess.fieldExtra[idx]; if (l !== undefined) runAll(l, self); }
  function decInstance(sess, self) { runAll(sess.instInits, self); }
  function decStatic(sess) { runAll(sess.staticInits, sess.orig); }
  // the decorated class, its Symbol.metadata defined
  function decFinish(sess) {
    defineProperty(sess.cls, SymMetadata, { __proto__: null, value: sess.meta, writable: false, enumerable: false, configurable: true });
    return sess.cls;
  }
  function decClassInits(sess) { runAll(sess.classInits, sess.cls); }

  // opIntrinsic's helpers, in INTRINSIC_* order (Goccia.VM)
  return [enumFinalize, matchValue, matchHas, matchExtract, matchList, matchRest, matchSlice, matchFail,
    decBegin, decElement, decClass, decField, decFieldExtra, decInstance, decStatic, decFinish, decClassInits];
})
