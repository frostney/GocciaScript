// Event, EventTarget, AbortController and AbortSignal (DOM Standard), and the global object as an EventTarget with
// HTML's ErrorEvent, "report an exception", reportError and onerror, and its PromiseRejectionEvent, unhandledrejection
// and rejectionhandled events with onunhandledrejection and onrejectionhandled, for the CLI host, as GocciaScript has
// them: attributes and operations are enumerable, as Web IDL defines them (ADR 0275, which replaces ADR 0104's
// deviation), an exception no error listener cancels is the run's uncaught error (ADR 0260), and a rejection no
// unhandledrejection listener cancels still fails the run (ADR 0282). Called once per realm with the global object, the
// host's natives (n) and the preludes' shared internals (makeDOMException, webIDL, webGlobal, timers). EventTarget, the global's
// own members and the reporting of errors and rejections are set up here; Event, CustomEvent, ErrorEvent,
// PromiseRejectionEvent, AbortController and AbortSignal by a deferred build on the first use of one of them or of what
// needs them (ADR 0269).
(function (G, n, shared) {
  'use strict';
  const makeDOMException = shared.makeDOMException, webIDL = shared.webIDL, webGlobal = shared.webGlobal;
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into these interfaces
  const { TypeError, String, Number } = G;
  const defineProperty = Object.defineProperty, getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor, ReflectApply = Reflect.apply, MathMax = Math.max;
  const ObjectCreate = Object.create, ObjectSetPrototypeOf = Object.setPrototypeOf, ObjectGetPrototypeOf = Object.getPrototypeOf;
  const MathTrunc = Math.trunc;
  const uncurry = Function.prototype.bind.bind(Function.prototype.call);
  const StringPrototypeSplit = uncurry(String.prototype.split), StringPrototypeSlice = uncurry(String.prototype.slice);
  const StringPrototypeLastIndexOf = uncurry(String.prototype.lastIndexOf);
  const ObjectHasOwn = Object.hasOwn;
  const NumberIsFinite = Number.isFinite, MAX_SAFE_INTEGER = Number.MAX_SAFE_INTEGER;
  // the engine's WeakRef (builtins5 installs it before any host prelude runs), for AbortSignal's weak source links
  const WeakRefCtor = G.WeakRef, weakDeref = G.WeakRef.prototype.deref;
  const hidden = (o, k, v) => defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true });
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  const copyList = (list) => { const r = []; for (let i = 0; i < list.length; i++) append(r, list[i]); return r; };
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');
  const ObjectProto = Object.prototype, SymToStringTag = Symbol.toStringTag;
  const lazy = n.lazy, force = lazy.force;
  // a promise's [[PromiseIsHandled]] and state, and the record of a notification about it (ADR 0282)
  const promiseHandled = n.promiseHandled, promiseState = n.promiseState;
  const nextRejected = n.nextRejected, rejectionNotified = n.rejectionNotified;
  // Web IDL unsigned long: ToNumber, which throws for a BigInt or a Symbol, then truncated modulo 2^32
  const toUint32 = (v) => { const x = +v; return NumberIsFinite(x) ? MathTrunc(x) >>> 0 : 0; };

  // ---------------- an event's internal slots ----------------
  let eventState;   // the event's internal record, for EventTarget
  let isTrustedGetter;   // the one getter every event's own isTrusted property shares
  // the EventInit dictionary: null and undefined are an empty one
  const eventInit = (dict, what) => {
    if (dict !== undefined && dict !== null && !isObject(dict))
      throw new TypeError(`Failed to construct '${what}': The provided value is not of type '${what}Init'.`);
    return dict === undefined || dict === null ? { __proto__: null } : dict;
  };
  // modules.js's Web IDL conversions: DOMString and USVString (a Symbol is a TypeError), and a sequence
  const toDOMString = shared.toDOMString, toUSVString = shared.toUSVString, sequenceOf = shared.sequenceOf;
  const SymIterator = Symbol.iterator;
  // A WebIDL constructor converts its arguments, then creates its object from new.target's "prototype", or from
  // the interface's own prototype when that is not an object; it never calls the constructor's current parent. A
  // class constructor would create its object first, from its parent, so Event and CustomEvent extend null, whose
  // constructor creates nothing: each makes its object with createFrom and returns it stamped by its slots class,
  // which gives the object the interface's internal slots as a private field.
  class Stamp extends null { constructor(o) { return o; } }
  const createFrom = (newTarget, fallback) => { const p = newTarget.prototype; return ObjectCreate(isObject(p) ? p : fallback); };
  class EventSlots extends Stamp {
    #s;
    constructor(o, type, bubbles, cancelable, composed) {
      super(o);
      this.#s = { type, bubbles, cancelable, composed, target: null, currentTarget: null, phase: 0,
        canceled: false, stop: false, stopNow: false, dispatching: false, inPassive: false, trusted: false,
        timeStamp: n.performanceNow() };
      // [LegacyUnforgeable]: an own, enumerable, non-configurable accessor on each event, as Web IDL defines an
      // unforgeable attribute (ADR 0275), with one getter for all of them
      defineProperty(this, 'isTrusted', { __proto__: null, get: isTrustedGetter, enumerable: true, configurable: false });
    }
    static { eventState = (e) => (isObject(e) && #s in e ? e.#s : undefined); }
  }
  // ---------------- EventTarget ----------------
  let reportException;   // HTML "report an exception", defined with the global's error event below
  // an EventTarget's internal slots, its listener list, as a private field its constructor stamps on the new object;
  // the global object is stamped the same way, so it is an EventTarget too (WinterTC Minimum Common API § 6)
  let listOf;
  class TargetSlots extends Stamp {
    #l;
    constructor(o) { super(o); this.#l = []; }
    static { listOf = (t) => (isObject(t) && #l in t ? t.#l : undefined); }
  }
  function findListener(list, type, callback, capture) {
    for (let i = 0; i < list.length; i++) {
      const x = list[i];
      if (!x.removed && x.type === type && x.callback === callback && x.capture === capture) return x;
    }
    return undefined;
  }
  function removeListener_(list, l) {
    l.removed = true;
    let i = 0;
    while (i < list.length && list[i] !== l) i++;
    if (i === list.length) return;
    for (; i + 1 < list.length; i++) list[i] = list[i + 1];
    list.length--;
  }
  // DOM § 2.9 "dispatch" for a target with no parent, and "inner invoke": an exception a listener throws is reported
  // (HTML "report an exception"), never thrown out of the dispatch
  function dispatch(target, list, event, s) {
    s.dispatching = true;
    s.target = target;
    s.currentTarget = target;
    s.phase = 2;
    try {
      // the listeners when the dispatch started; one removed meanwhile does not run
      const listeners = copyList(list);
      for (let i = 0; i < listeners.length; i++) {
        const l = listeners[i];
        if (l.removed || l.type !== s.type) continue;
        if (s.stopNow) break;
        if (l.once) removeListener_(list, l);
        if (l.passive) s.inPassive = true;
        try {
          if (typeof l.callback === 'function') ReflectApply(l.callback, target, [event]);
          else {
            const handle = l.callback.handleEvent;
            if (typeof handle !== 'function') throw new TypeError('handleEvent is not a function');
            ReflectApply(handle, l.callback, [event]);
          }
        } catch (e) {
          reportException(e);
        } finally {
          s.inPassive = false;
        }
      }
    } finally {
      s.dispatching = false;
      s.currentTarget = null;
      s.phase = 0;
      s.stop = false;
      s.stopNow = false;
    }
    return !s.canceled;
  }
  function flatten(options, withPassive) {
    if (!isObject(options)) return { capture: !!options, once: false, passive: false, signal: null };
    const capture = !!options.capture;
    if (!withPassive) return { capture };
    const once = !!options.once, passive = !!options.passive;
    const signal = options.signal;
    if (signal !== undefined && !isAbortSignal(signal))
      throw new TypeError("Failed to execute 'addEventListener' on 'EventTarget': member signal is not of type 'AbortSignal'.");
    return { capture, once, passive, signal: signal === undefined ? null : signal };
  }
  class EventTarget {
    constructor() { return new TargetSlots(this); }
    // Web IDL "create an operation function": a this value that is undefined or null is the realm's global object,
    // so a bare addEventListener() acts on the global, which is an EventTarget
    static #check(t, what) {
      const list = listOf(t === undefined || t === null ? G : t);
      if (list === undefined) throw new TypeError(`EventTarget.prototype.${what}: Illegal invocation`);
      return list;
    }
    addEventListener(type, callback, options = undefined) {
      const list = EventTarget.#check(this, 'addEventListener');
      if (arguments.length < 2) throw new TypeError("Failed to execute 'addEventListener' on 'EventTarget': 2 arguments required.");
      type = toDOMString(type);
      if (callback !== null && callback !== undefined && !isObject(callback))
        throw new TypeError("Failed to execute 'addEventListener' on 'EventTarget': parameter 2 is not of type 'Object'.");
      const o = flatten(options, true);
      if (callback === null || callback === undefined) return;
      if (o.signal !== null && force(group).isAborted(o.signal)) return;
      if (findListener(list, type, callback, o.capture) !== undefined) return;
      const l = { type, callback, capture: o.capture, once: o.once, passive: o.passive, signal: o.signal, removed: false };
      append(list, l);
      if (o.signal !== null) force(group).onAbort(o.signal, () => removeListener_(list, l));
    }
    removeEventListener(type, callback, options = undefined) {
      const list = EventTarget.#check(this, 'removeEventListener');
      if (arguments.length < 2) throw new TypeError("Failed to execute 'removeEventListener' on 'EventTarget': 2 arguments required.");
      type = toDOMString(type);
      if (callback !== null && callback !== undefined && !isObject(callback))
        throw new TypeError("Failed to execute 'removeEventListener' on 'EventTarget': parameter 2 is not of type 'Object'.");
      const o = flatten(options, false);
      const l = findListener(list, type, callback, o.capture);
      if (l !== undefined) removeListener_(list, l);
    }
    dispatchEvent(event) {
      const target = this === undefined || this === null ? G : this;
      const list = EventTarget.#check(target, 'dispatchEvent');
      const s = eventState(event);
      if (s === undefined) throw new TypeError("Failed to execute 'dispatchEvent' on 'EventTarget': parameter 1 is not of type 'Event'.");
      if (s.dispatching) throw makeDOMException("Failed to execute 'dispatchEvent' on 'EventTarget': The event is already being dispatched.", 'InvalidStateError');
      // an event a script dispatches is not trusted
      s.trusted = false;
      return dispatch(target, list, event, s);
    }
  }
  defineProperty(EventTarget.prototype, SymToStringTag, { __proto__: null, value: 'EventTarget', configurable: true });
  webIDL(EventTarget, ['addEventListener', 'removeEventListener', 'dispatchEvent']);
  // EventTarget's own methods, for AbortSignal's internal steps (a script may replace the prototype's)
  const addListener = EventTarget.prototype.addEventListener, removeListener = EventTarget.prototype.removeEventListener;
  // whether v is an AbortSignal: through the group, built or not, so the check counts the same instructions either way
  const isAbortSignal = (v) => isObject(v) && force(group).isAbortSignal(v);

  // ---------------- Event, CustomEvent, AbortSignal, AbortController and ErrorEvent ----------------
  // built on the first use of one of them, of an AbortSignal check or of an error report (deferred set-up, ADR 0269);
  // the build reads only what the lines above captured
  const group = lazy.group(() => {
    // fires an event the engine creates itself, which is trusted (DOM § 2.10 "fire an event")
    const fireEvent = (t, type) => { const event = new Event(type); const s = eventState(event); s.trusted = true; return dispatch(t, listOf(t), event, s); };
    class Event extends null {
      constructor(type, eventInitDict = undefined) {
        if (arguments.length < 1) throw new TypeError("Failed to construct 'Event': 1 argument required, but only 0 present.");
        type = toDOMString(type);
        const init = eventInit(eventInitDict, 'Event');
        const bubbles = !!init.bubbles, cancelable = !!init.cancelable, composed = !!init.composed;
        return new EventSlots(createFrom(new.target, Event.prototype), type, bubbles, cancelable, composed);
      }
      static #of(e, what) {
        const s = eventState(e);
        if (s === undefined) throw new TypeError(`Event.prototype.${what}: Illegal invocation`);
        return s;
      }
      get type() { return Event.#of(this, 'type').type; }
      get target() { return Event.#of(this, 'target').target; }
      get srcElement() { return Event.#of(this, 'srcElement').target; }
      get currentTarget() { return Event.#of(this, 'currentTarget').currentTarget; }
      get eventPhase() { return Event.#of(this, 'eventPhase').phase; }
      get bubbles() { return Event.#of(this, 'bubbles').bubbles; }
      get cancelable() { return Event.#of(this, 'cancelable').cancelable; }
      get composed() { return Event.#of(this, 'composed').composed; }
      get defaultPrevented() { return Event.#of(this, 'defaultPrevented').canceled; }
      get returnValue() { return !Event.#of(this, 'returnValue').canceled; }
      set returnValue(v) { const s = Event.#of(this, 'returnValue'); if (!v && s.cancelable && !s.inPassive) s.canceled = true; }
      get cancelBubble() { return Event.#of(this, 'cancelBubble').stop; }
      set cancelBubble(v) { if (v) Event.#of(this, 'cancelBubble').stop = true; }
      get timeStamp() { return Event.#of(this, 'timeStamp').timeStamp; }
      composedPath() { const s = Event.#of(this, 'composedPath'); return s.dispatching && s.currentTarget !== null ? [s.currentTarget] : []; }
      stopPropagation() { Event.#of(this, 'stopPropagation').stop = true; }
      stopImmediatePropagation() { const s = Event.#of(this, 'stopImmediatePropagation'); s.stop = true; s.stopNow = true; }
      preventDefault() { const s = Event.#of(this, 'preventDefault'); if (s.cancelable && !s.inPassive) s.canceled = true; }
      // DOM § 2.2 "initialize": an event being dispatched is left as it is
      initEvent(type, bubbles = false, cancelable = false) {
        const s = Event.#of(this, 'initEvent');
        if (arguments.length < 1) throw new TypeError("Failed to execute 'initEvent' on 'Event': 1 argument required, but only 0 present.");
        type = toDOMString(type);
        bubbles = !!bubbles;
        cancelable = !!cancelable;
        if (s.dispatching) return;
        s.stop = false; s.stopNow = false; s.canceled = false; s.trusted = false; s.target = null;
        s.type = type; s.bubbles = bubbles; s.cancelable = cancelable;
      }
      static {
        // a named function, so it reads as "get isTrusted"
        isTrustedGetter = getOwnPropertyDescriptor({ get isTrusted() { return Event.#of(this, 'isTrusted').trusted; } }, 'isTrusted').get;
      }
    }
    ObjectSetPrototypeOf(Event.prototype, ObjectProto);
    defineProperty(Event.prototype, SymToStringTag, { __proto__: null, value: 'Event', configurable: true });
    webIDL(Event, ['type', 'target', 'srcElement', 'currentTarget', 'eventPhase', 'bubbles', 'cancelable', 'composed',
      'defaultPrevented', 'returnValue', 'cancelBubble', 'timeStamp', 'composedPath', 'stopPropagation',
      'stopImmediatePropagation', 'preventDefault', 'initEvent']);
    // the eventPhase constants, on the interface and its prototype (WebIDL constants)
    const PHASES = [['NONE', 0], ['CAPTURING_PHASE', 1], ['AT_TARGET', 2], ['BUBBLING_PHASE', 3]];
    for (let i = 0; i < PHASES.length; i++) {
      const d = { __proto__: null, value: PHASES[i][1], writable: false, enumerable: true, configurable: false };
      defineProperty(Event, PHASES[i][0], d);
      defineProperty(Event.prototype, PHASES[i][0], d);
    }

    // ---------------- CustomEvent ----------------
    let customState;   // the CustomEvent's own record ({ detail }), or undefined
    class CustomEventSlots extends Stamp {
      #c;
      constructor(o, detail) { super(o); this.#c = { detail }; }
      static { customState = (e) => (isObject(e) && #c in e ? e.#c : undefined); }
    }
    class CustomEvent extends null {
      constructor(type, eventInitDict = undefined) {
        if (arguments.length < 1) throw new TypeError("Failed to construct 'CustomEvent': 1 argument required, but only 0 present.");
        type = toDOMString(type);
        // CustomEventInit: EventInit's members first, then detail, each read once
        const init = eventInit(eventInitDict, 'CustomEvent');
        const bubbles = !!init.bubbles, cancelable = !!init.cancelable, composed = !!init.composed;
        const detail = init.detail;
        const o = new EventSlots(createFrom(new.target, CustomEvent.prototype), type, bubbles, cancelable, composed);
        return new CustomEventSlots(o, detail === undefined ? null : detail);
      }
      static #of(e, what) {
        const c = customState(e);
        if (c === undefined) throw new TypeError(`CustomEvent.prototype.${what}: Illegal invocation`);
        return c;
      }
      get detail() { return CustomEvent.#of(this, 'detail').detail; }
      initCustomEvent(type, bubbles = false, cancelable = false, detail = null) {
        const c = CustomEvent.#of(this, 'initCustomEvent');
        if (arguments.length < 1) throw new TypeError("Failed to execute 'initCustomEvent' on 'CustomEvent': 1 argument required, but only 0 present.");
        type = toDOMString(type);
        if (eventState(this).dispatching) return;
        ReflectApply(initEvent, this, [type, bubbles, cancelable]);
        c.detail = detail;
      }
    }
    // CustomEvent inherits from Event as an interface, but constructing one never calls Event (or whatever a script
    // makes CustomEvent's parent)
    ObjectSetPrototypeOf(CustomEvent, Event);
    ObjectSetPrototypeOf(CustomEvent.prototype, Event.prototype);
    const initEvent = Event.prototype.initEvent;
    defineProperty(CustomEvent.prototype, SymToStringTag, { __proto__: null, value: 'CustomEvent', configurable: true });
    webIDL(CustomEvent, ['detail', 'initCustomEvent']);

    // ---------------- AbortSignal and AbortController ----------------
    // what the AbortSignal class gives fetch.js, the timers and EventTarget, filled in by its static block
    const signals = { __proto__: null, isAbortSignal: undefined, onAbort: undefined, isAborted: undefined,
      expireTimeouts: undefined, abortReason: undefined, signalRemaining: undefined };
    let signalAbort, createSignal;
    let nextTimeoutOrder = 0;
    // AbortSignal has no constructor a script can call: the engine makes each signal, an EventTarget's object that the
    // slots class below stamps with the signal's internal slots, its private fields. As with Event, making one never
    // calls AbortSignal's current parent, which a script may replace (a parent's constructor could hand back an object of
    // the script's own to be stamped): the public class extends null, and it is defined inside the slots class so that
    // its methods read the slots class's fields
    let AbortSignal;
    class AbortSignalSlots extends Stamp {
      #aborted = false;
      #reason = undefined;
      #algorithms = [];
      #onabort = null;
      #onabortListener = null;
      #deadline = -1;   // AbortSignal.timeout's: the hrNow time its fetch's I/O is bounded by (ADR 0258)
      #timeoutOrder = -1;   // AbortSignal.timeout's: its timer's place among timers due at the same time
      // DOM § 3.2: a signal AbortSignal.any() made is dependent; it links only to signals that are not, its sources.
      // It holds them weakly (WeakRefs), as the standard's weak set does, so a source nothing else reaches can be
      // collected; a source holds its dependents strongly, so a dependent lives while a source can still abort it.
      #dependent = false;
      #sources = [];
      #dependents = [];
      constructor(o) { super(o); }
      #timeOut() {
        this.#signalAbort(makeDOMException('The operation timed out.', 'TimeoutError'));
      }
      // DOM § 3.2 "signal abort": the signal and every dependent not yet aborted take the reason first; then the
      // signal runs its abort steps, and then each of those dependents in order. A dependent that has its reason
      // drops its sources, which it no longer needs. A listener's exception is reported, as any listener's is; one an
      // abort algorithm throws does not stop the other signals' steps: the first one is thrown after them all.
      #signalAbort(reason) {
        if (this.#aborted) return;
        // the reason first: an abort that is refused the memory for it has not happened
        this.#reason = reason === undefined ? makeDOMException('This operation was aborted', 'AbortError') : reason;
        this.#aborted = true;
        const toAbort = [];
        const dependents = this.#dependents;
        for (let i = 0; i < dependents.length; i++) {
          const d = dependents[i];
          if (d.#aborted) continue;
          d.#reason = this.#reason;
          d.#aborted = true;
          d.#sources = [];
          append(toAbort, d);
        }
        this.#dependents = [];
        this.#sources = [];
        let threw = false, error;
        const run = (signal) => {
          try { signal.#runAbortSteps(); } catch (e) { if (!threw) { threw = true; error = e; } }
        };
        run(this);
        for (let i = 0; i < toAbort.length; i++) run(toAbort[i]);
        if (threw) throw error;
      }
      // "run the abort steps": the abort algorithms, then the abort event
      #runAbortSteps() {
        const algorithms = this.#algorithms;
        this.#algorithms = [];
        for (let i = 0; i < algorithms.length; i++) algorithms[i]();
        fireEvent(this, 'abort');
      }
      #linkTo(source) {
        const sources = this.#sources;
        for (let i = 0; i < sources.length; i++) if (ReflectApply(weakDeref, sources[i], []) === source) return;
        append(sources, new WeakRefCtor(source));
        append(source.#dependents, this);
      }
      static {
        AbortSignal = class AbortSignal extends null {
          constructor() { throw new TypeError('Illegal constructor'); }
          static #check(s, what) {
            if (!isObject(s) || !(#aborted in s)) throw new TypeError(`AbortSignal.prototype.${what}: Illegal invocation`);
          }
          static #create() { return new AbortSignalSlots(new TargetSlots(ObjectCreate(AbortSignal.prototype))); }
          get aborted() { AbortSignal.#check(this, 'aborted'); return this.#aborted; }
          get reason() { AbortSignal.#check(this, 'reason'); return this.#reason; }
          throwIfAborted() { AbortSignal.#check(this, 'throwIfAborted'); if (this.#aborted) throw this.#reason; }
          get onabort() { AbortSignal.#check(this, 'onabort'); return this.#onabort; }
          set onabort(v) {
            AbortSignal.#check(this, 'onabort');
            const fn = typeof v === 'function' ? v : null;
            if (fn === null) {
              if (v !== null && v !== undefined && !isObject(v)) return;
              if (this.#onabortListener !== null) { ReflectApply(removeListener, this, ['abort', this.#onabortListener]); this.#onabortListener = null; }
              this.#onabort = null;
              return;
            }
            this.#onabort = fn;
            if (this.#onabortListener === null) {
              // one listener for the attribute keeps its place when the handler is replaced
              this.#onabortListener = (event) => { const h = this.#onabort; if (h !== null) return ReflectApply(h, this, [event]); };
              ReflectApply(addListener, this, ['abort', this.#onabortListener]);
            }
          }
          static abort(reason = undefined) {
            const s = AbortSignal.#create();
            s.#aborted = true;
            s.#reason = reason === undefined ? makeDOMException('This operation was aborted', 'AbortError') : reason;
            return s;
          }
          static timeout(milliseconds) {
            if (arguments.length < 1) throw new TypeError("Failed to execute 'timeout' on 'AbortSignal': 1 argument required, but only 0 present.");
            // Web IDL [EnforceRange] unsigned long long: ToNumber, which unary plus is (a BigInt or a Symbol is a
            // TypeError), NaN and the infinities a TypeError, then truncated before the range is checked (so -0.5 is 0)
            let ms = +milliseconds;
            if (!NumberIsFinite(ms) || (ms = MathTrunc(ms) + 0) < 0 || ms > MAX_SAFE_INTEGER)
              throw new TypeError("Failed to execute 'timeout' on 'AbortSignal': Value is outside the 'unsigned long long' value range.");
            // DOM § 3.2 AbortSignal.timeout: the signal aborts on a timer task after ms ("run steps after a timeout"),
            // never before the code that created it yields. The timer is the host's, so fake timers do not move it
            // (ADR 0258); the deadline bounds a fetch's I/O, and the fetch pump aborts the signal once it has passed
            const s = AbortSignal.#create();
            s.#deadline = n.hrNow() + ms;
            s.#timeoutOrder = nextTimeoutOrder++;
            shared.timers.add(() => { if (!s.#aborted) s.#timeOut(); }, ms, [], false, true);
            return s;
          }
          static any(signals) {
            if (arguments.length < 1) throw new TypeError("Failed to execute 'any' on 'AbortSignal': 1 argument required, but only 0 present.");
            // Web IDL sequence<AbortSignal>: an object with a callable @@iterator (anything else is a TypeError), each
            // item checked as its iterator gives it, so a bad item stops the iteration there
            const method = isObject(signals) ? signals[SymIterator] : undefined;
            if (typeof method !== 'function') throw new TypeError("Failed to execute 'any' on 'AbortSignal': The provided value cannot be converted to a sequence.");
            const list = sequenceOf(signals, method, (x) => {
              if (!isObject(x) || !(#aborted in x)) throw new TypeError("Failed to execute 'any' on 'AbortSignal': member is not of type 'AbortSignal'.");
              return x;
            }, "execute 'any' on 'AbortSignal'");
            // DOM § 3.2.1 "create a dependent abort signal"
            const s = AbortSignal.#create();
            for (let i = 0; i < list.length; i++) if (list[i].#aborted) { s.#aborted = true; s.#reason = list[i].#reason; return s; }
            s.#dependent = true;
            for (let i = 0; i < list.length; i++) {
              const x = list[i];
              if (!x.#dependent) s.#linkTo(x);
              else {
                for (let j = 0; j < x.#sources.length; j++) {
                  const source = ReflectApply(weakDeref, x.#sources[j], []);
                  if (source !== undefined) s.#linkTo(source);
                }
              }
            }
            return s;
          }
          static {
            signalAbort = (s, reason) => s.#signalAbort(reason);
            createSignal = () => AbortSignal.#create();
            signals.isAbortSignal = (v) => #aborted in v;
            signals.onAbort = (s, fn) => { if (!s.#aborted) append(s.#algorithms, fn); };
            signals.isAborted = (s) => s.#aborted;
            // the fetch pump found a deadline passed while requests waited on their signals: the timer tasks of the timeout
            // signals past their deadlines, on the real clock (hrNow) the pump waits by. A dependent signal (AbortSignal.any's)
            // has no deadline of its own: its sources that are timeout signals do. Every due one among all the waiting
            // requests' signals times out in the order their timer tasks would run, by deadline and then by creation, so
            // the source due first aborts first and its reason is the one its dependents take (#2635)
            signals.expireTimeouts = (list) => {
              const now = n.hrNow();
              const due = [];
              const consider = (source) => {
                if (source === undefined || source.#deadline < 0 || source.#aborted || now < source.#deadline) return;
                // insertion keeps due sorted; a repeat has the same key, so the scan meets it
                let i = due.length;
                while (i > 0) {
                  const d = due[i - 1];
                  if (d === source) return;
                  if (d.#deadline < source.#deadline || (d.#deadline === source.#deadline && d.#timeoutOrder < source.#timeoutOrder)) break;
                  i--;
                }
                append(due, undefined);
                for (let j = due.length - 1; j > i; j--) due[j] = due[j - 1];
                due[i] = source;
              };
              for (let i = 0; i < list.length; i++) {
                const s = list[i];
                if (!s.#dependent) consider(s);
                else for (let j = 0; j < s.#sources.length; j++) {
                  const source = ReflectApply(weakDeref, s.#sources[j], []);
                  // its source's abort was refused memory before it came to s
                  if (source !== undefined && source.#aborted) { s.#signalAbort(source.#reason); break; }
                  consider(source);
                }
              }
              for (let i = 0; i < due.length; i++) if (!due[i].#aborted) due[i].#timeOut();
            };
            signals.abortReason = (s) => s.#reason;
            // the milliseconds left on an AbortSignal.timeout signal, for fetch's worker: for a dependent signal the least
            // left on its sources that are timeout signals; -1 for a signal with no deadline
            const remaining = (s) => s.#deadline < 0 ? -1 : MathMax(0, s.#deadline - n.hrNow());
            signals.signalRemaining = (s) => {
              if (!s.#dependent) return remaining(s);
              let least = -1;
              for (let i = 0; i < s.#sources.length; i++) {
                const source = ReflectApply(weakDeref, s.#sources[i], []);
                const left = source === undefined ? -1 : remaining(source);
                if (left >= 0 && (least < 0 || left < least)) least = left;
              }
              return least;
            };
          }
        };
      }
    }
    // AbortSignal inherits from EventTarget as an interface
    ObjectSetPrototypeOf(AbortSignal, EventTarget);
    ObjectSetPrototypeOf(AbortSignal.prototype, EventTarget.prototype);
    defineProperty(AbortSignal.prototype, SymToStringTag, { __proto__: null, value: 'AbortSignal', configurable: true });
    webIDL(AbortSignal, ['aborted', 'reason', 'onabort', 'throwIfAborted'], ['abort', 'timeout', 'any']);

    class AbortController {
      #signal;
      constructor() { this.#signal = createSignal(); }
      static #check(c, what) {
        if (!isObject(c) || !(#signal in c)) throw new TypeError(`AbortController.prototype.${what}: Illegal invocation`);
      }
      get signal() { AbortController.#check(this, 'signal'); return this.#signal; }
      abort(reason = undefined) { AbortController.#check(this, 'abort'); signalAbort(this.#signal, reason); }
    }
    defineProperty(AbortController.prototype, SymToStringTag, { __proto__: null, value: 'AbortController', configurable: true });
    webIDL(AbortController, ['signal', 'abort']);

    // ---------------- ErrorEvent ----------------
    // HTML § 8.1.4.7 ErrorEvent: message, filename, lineno, colno and error
    let errorState;   // the ErrorEvent's own record, or undefined
    class ErrorEventSlots extends Stamp {
      #r;
      constructor(o, r) { super(o); this.#r = r; }
      static { errorState = (e) => (isObject(e) && #r in e ? e.#r : undefined); }
    }
    class ErrorEvent extends null {
      constructor(type, eventInitDict = undefined) {
        if (arguments.length < 1) throw new TypeError("Failed to construct 'ErrorEvent': 1 argument required, but only 0 present.");
        type = toDOMString(type);
        // ErrorEventInit: EventInit's members, then its own in lexicographic order, each read once and converted
        // before the next is read, as Web IDL converts a dictionary
        const init = eventInit(eventInitDict, 'ErrorEvent');
        const bubbles = !!init.bubbles, cancelable = !!init.cancelable, composed = !!init.composed;
        const r = { colno: 0, error: undefined, filename: '', lineno: 0, message: '' };
        let v = init.colno;
        if (v !== undefined) r.colno = toUint32(v);
        r.error = init.error;
        v = init.filename;
        if (v !== undefined) r.filename = toUSVString(v);
        v = init.lineno;
        if (v !== undefined) r.lineno = toUint32(v);
        v = init.message;
        if (v !== undefined) r.message = toDOMString(v);
        const o = new EventSlots(createFrom(new.target, ErrorEvent.prototype), type, bubbles, cancelable, composed);
        return new ErrorEventSlots(o, r);
      }
      static #of(e, what) {
        const r = errorState(e);
        if (r === undefined) throw new TypeError(`ErrorEvent.prototype.${what}: Illegal invocation`);
        return r;
      }
      get message() { return ErrorEvent.#of(this, 'message').message; }
      get filename() { return ErrorEvent.#of(this, 'filename').filename; }
      get lineno() { return ErrorEvent.#of(this, 'lineno').lineno; }
      get colno() { return ErrorEvent.#of(this, 'colno').colno; }
      get error() { return ErrorEvent.#of(this, 'error').error; }
    }
    ObjectSetPrototypeOf(ErrorEvent, Event);
    ObjectSetPrototypeOf(ErrorEvent.prototype, Event.prototype);
    defineProperty(ErrorEvent.prototype, SymToStringTag, { __proto__: null, value: 'ErrorEvent', configurable: true });
    webIDL(ErrorEvent, ['message', 'filename', 'lineno', 'colno', 'error']);

    // ---------------- PromiseRejectionEvent ----------------
    // HTML § 8.1.4.7 PromiseRejectionEvent: promise and reason
    let rejectionState;   // the PromiseRejectionEvent's own record ({ promise, reason }), or undefined
    class PromiseRejectionEventSlots extends Stamp {
      #p;
      constructor(o, r) { super(o); this.#p = r; }
      static { rejectionState = (e) => (isObject(e) && #p in e ? e.#p : undefined); }
    }
    class PromiseRejectionEvent extends null {
      constructor(type, eventInitDict) {
        if (arguments.length < 2)
          throw new TypeError(`Failed to construct 'PromiseRejectionEvent': 2 arguments required, but only ${arguments.length} present.`);
        type = toDOMString(type);
        // PromiseRejectionEventInit: EventInit's members, then promise (required, an object) and reason, each read once
        const init = eventInit(eventInitDict, 'PromiseRejectionEvent');
        const bubbles = !!init.bubbles, cancelable = !!init.cancelable, composed = !!init.composed;
        const promise = init.promise;
        if (promise === undefined)
          throw new TypeError("Failed to construct 'PromiseRejectionEvent': Failed to read the 'promise' property from 'PromiseRejectionEventInit': Required member is undefined.");
        if (!isObject(promise))
          throw new TypeError("Failed to construct 'PromiseRejectionEvent': Failed to read the 'promise' property from 'PromiseRejectionEventInit': The provided value is not of type 'object'.");
        const reason = init.reason;
        const o = new EventSlots(createFrom(new.target, PromiseRejectionEvent.prototype), type, bubbles, cancelable, composed);
        return new PromiseRejectionEventSlots(o, { promise, reason });
      }
      static #of(e, what) {
        const r = rejectionState(e);
        if (r === undefined) throw new TypeError(`PromiseRejectionEvent.prototype.${what}: Illegal invocation`);
        return r;
      }
      get promise() { return PromiseRejectionEvent.#of(this, 'promise').promise; }
      get reason() { return PromiseRejectionEvent.#of(this, 'reason').reason; }
    }
    ObjectSetPrototypeOf(PromiseRejectionEvent, Event);
    ObjectSetPrototypeOf(PromiseRejectionEvent.prototype, Event.prototype);
    defineProperty(PromiseRejectionEvent.prototype, SymToStringTag, { __proto__: null, value: 'PromiseRejectionEvent', configurable: true });
    webIDL(PromiseRejectionEvent, ['promise', 'reason']);
    lazy.resolve(G, 'PromiseRejectionEvent', PromiseRejectionEvent);
    lazy.resolve(G, 'ErrorEvent', ErrorEvent);
    lazy.resolve(G, 'Event', Event);
    lazy.resolve(G, 'CustomEvent', CustomEvent);
    lazy.resolve(G, 'AbortController', AbortController);
    lazy.resolve(G, 'AbortSignal', AbortSignal);
    return {
      __proto__: null, isAbortSignal: signals.isAbortSignal, onAbort: signals.onAbort, isAborted: signals.isAborted,
      expireTimeouts: signals.expireTimeouts, abortReason: signals.abortReason, signalRemaining: signals.signalRemaining,
      newSignal: () => createSignal(), abortSignal: (s, reason) => signalAbort(s, reason),
      errorState,
      // the trusted error event "report an exception" fires at the global
      errorEvent: (r) => new ErrorEventSlots(new EventSlots(ObjectCreate(ErrorEvent.prototype), 'error', false, true, false), r),
      // a promise rejection event the host fires at the global: unhandledrejection (cancelable) or rejectionhandled
      rejectionEvent: (type, cancelable, promise, reason) => new PromiseRejectionEventSlots(
        new EventSlots(ObjectCreate(PromiseRejectionEvent.prototype), type, false, cancelable, false), { promise, reason }),
    };
  });

  // ---------------- the global object ----------------
  // The global object is an EventTarget (WinterTC Minimum Common API § 6, as WorkerGlobalScope is one): it has the
  // internal slots, and EventTarget.prototype in its prototype chain
  new TargetSlots(G);
  ObjectSetPrototypeOf(G, EventTarget.prototype);
  const globalListeners = listOf(G);

  // the raw job queue: a job that throws is the run's uncaught error (a test runner's, its unit's)
  const enqueueJob = G.queueMicrotask;
  const uncaught = (e) => { ReflectApply(enqueueJob, undefined, [() => { throw e; }]); };

  // an own data property's value, read from its descriptor without reaching Object.prototype (an accessor's
  // descriptor has no own value); undefined for none
  const dataValue = (d) => (d !== undefined && ObjectHasOwn(d, 'value') ? d.value : undefined);
  // the location of an error's first located stack frame, "    at name (file:line:column)", for the event
  function locationOf(e) {
    const loc = { filename: '', lineno: 0, colno: 0 };
    if (!isObject(e)) return loc;
    const stack = dataValue(getOwnPropertyDescriptor(e, 'stack'));
    if (typeof stack !== 'string') return loc;
    const lines = StringPrototypeSplit(stack, '\n');
    for (let i = 1; i < lines.length; i++) {
      const line = lines[i];
      if (line.length === 0) continue;
      const close = line.length - 1;
      if (line[close] !== ')') continue;
      const open = StringPrototypeLastIndexOf(line, '(');
      if (open < 0) continue;
      const at = StringPrototypeSlice(line, open + 1, close);
      const c2 = StringPrototypeLastIndexOf(at, ':');
      const c1 = c2 > 0 ? StringPrototypeLastIndexOf(at, ':', c2 - 1) : -1;
      if (c1 <= 0) continue;
      loc.filename = StringPrototypeSlice(at, 0, c1);
      loc.lineno = toUint32(StringPrototypeSlice(at, c1 + 1, c2));
      loc.colno = toUint32(StringPrototypeSlice(at, c2 + 1));
      return loc;
    }
    return loc;
  }
  // the string value of the nearest data property named key on o or its prototypes, undefined for none (an accessor,
  // another type, or no property); the walk stops after PROTO_DEPTH objects, as a Proxy's getPrototypeOf trap can give a
  // chain that never ends
  const PROTO_DEPTH = 64;
  function inherited(o, key) {
    let p = o;
    for (let depth = 0; p !== null && depth < PROTO_DEPTH; depth++) {
      const d = getOwnPropertyDescriptor(p, key);
      if (d !== undefined) { const value = dataValue(d); return typeof value === 'string' ? value : undefined; }
      p = ObjectGetPrototypeOf(p);
    }
    return undefined;
  }
  // a message describing the error, as a browser words it ("Uncaught TypeError: x is not a function"); reading the
  // error runs no getter of its own. Where name or message is no string data property (a DOMException's are prototype
  // getters) it is the name or message the host recorded when it made the error, as the console and the uncaught-error
  // report read them
  function messageOf(e) {
    if (!isObject(e)) return `Uncaught ${String(e)}`;
    let name = inherited(e, 'name'), text = inherited(e, 'message');
    if (name === undefined || text === undefined) {
      const header = n.errorHeader(e);
      if (header !== undefined) { if (name === undefined) name = header[0]; if (text === undefined) text = header[1]; }
    }
    const label = name || 'Error';
    return !text ? `Uncaught ${label}` : `Uncaught ${label}: ${text}`;
  }

  // HTML "report an exception" on the global: an ErrorEvent named error, cancelable, at the global object. True when
  // a listener canceled it (handled); an exception reported while the global is already reporting one ("error
  // reporting mode") is not handled. One that is not handled is the run's uncaught error, as in Deno: GocciaScript has
  // no developer console apart from the run's output to report it to (ADR 0260)
  let reporting = false;
  function fireError(e) {
    if (reporting) return false;
    reporting = true;
    try {
      // a Proxy's traps may throw while the error is read: the event then has no message or location
      let loc = { filename: '', lineno: 0, colno: 0 }, message = 'Uncaught exception';
      try { loc = locationOf(e); message = messageOf(e); } catch (_) { /* the defaults above */ }
      const event = force(group).errorEvent({ colno: loc.colno, error: e, filename: loc.filename, lineno: loc.lineno, message });
      const st = eventState(event);
      st.trusted = true;
      return !dispatch(G, globalListeners, event, st);
    } finally {
      reporting = false;
    }
  }
  // a listener's exception and reportError's: one not handled becomes the uncaught error once the current job ends
  reportException = (e) => { if (!fireError(e)) uncaught(e); };
  // a timer's or a queued callback's exception: one not handled is thrown on, and fails the run (or the test runner's
  // unit) where it did before (ADR 0214)
  const reportOrThrow = (e) => { if (!fireError(e)) throw e; };
  shared.reportOrThrow = reportOrThrow;

  // Web IDL's operation functions and attribute accessors of the global object: an undefined or null this is the
  // global object, and any other value but the global object is a TypeError
  const checkGlobal = (t, what) => {
    if (t !== undefined && t !== null && t !== G) throw new TypeError(`${what}: Illegal invocation`);
  };

  // HTML § 8.1.7.3 reportError(e) and § 8.1.7 queueMicrotask, whose callback is invoked with "report". Methods, as a
  // Web IDL operation function has no [[Construct]]: new reportError(e) throws before reporting anything
  const { reportError, queueMicrotask } = {
    reportError(e) {
      checkGlobal(this, 'reportError');
      if (arguments.length < 1) throw new TypeError("Failed to execute 'reportError': 1 argument required, but only 0 present.");
      reportException(e);
    },
    queueMicrotask(callback) {
      if (arguments.length < 1) throw new TypeError("Failed to execute 'queueMicrotask': 1 argument required, but only 0 present.");
      if (typeof callback !== 'function') throw new TypeError('queueMicrotask argument must be a function');
      ReflectApply(enqueueJob, undefined, [() => {
        try { ReflectApply(callback, undefined, []); } catch (e) { reportOrThrow(e); }
      }]);
    }
  };

  // the event handler processing algorithm's "cancel the event", through the event's own state rather than its
  // (replaceable) preventDefault method
  const cancel = (event) => { const st = eventState(event); if (st.cancelable && !st.inPassive) st.canceled = true; };
  // An event handler IDL attribute of the global object (HTML § 8.1.8.1), for events of the given type: setting a
  // handler activates it, a listener added once, which calls the handler through invoke; setting null deactivates it,
  // removing that listener, so a handler set again is a new listener at the end of the list. As a [Global]
  // interface's attribute it is an own accessor of the global object
  function handlerAttribute(name, type, invoke) {
    let handler = null, listener = null;
    const d = getOwnPropertyDescriptor({
      get [name]() { checkGlobal(this, name); return handler; },
      set [name](v) {
        checkGlobal(this, name);
        const fn = isObject(v) ? v : null;
        handler = fn;
        if (fn === null) {
          if (listener !== null) {
            ReflectApply(removeListener, G, [type, listener]);
            listener = null;
          }
          return;
        }
        if (listener === null) {
          listener = (event) => {
            const h = handler;
            if (h !== null && typeof h === 'function') invoke(h, event);
          };
          ReflectApply(addListener, G, [type, listener]);
        }
      },
    }, name);
    // Web IDL §3.8 / §3.7.6: an attribute of a [Global] interface is an own, enumerable, configurable accessor
    defineProperty(G, name, { __proto__: null, get: d.get, set: d.set, enumerable: true, configurable: true });
  }
  // an EventHandler's call: with the event, and a return value of false cancels it
  const invokeHandler = (h, event) => { if (ReflectApply(h, G, [event]) === false) cancel(event); };
  // onerror, an OnErrorEventHandler: for an ErrorEvent named error it is called with (message, source, lineno, colno,
  // error), and a return value of true cancels the event
  handlerAttribute('onerror', 'error', (h, event) => {
    const r = force(group).errorState(event);
    if (r !== undefined && eventState(event).type === 'error') {
      if (ReflectApply(h, G, [r.message, r.filename, r.lineno, r.colno, r.error]) === true) cancel(event);
    } else invokeHandler(h, event);
  });
  // rejected promises are the engine's, which tells the first realm of them all: a further one (Goccia.HostAPI
  // CreateHostRealm) has no handler that would never be called
  if (shared.furtherRealm !== true) {
    handlerAttribute('onunhandledrejection', 'unhandledrejection', invokeHandler);
    handlerAttribute('onrejectionhandled', 'rejectionhandled', invokeHandler);
  }

  // ---------------- the global object's promise rejection events ----------------
  // whether the global object has a listener for events of type: without one, firing an event there is not observable,
  // so the host's events are not made
  const listening = (type) => {
    for (let i = 0; i < globalListeners.length; i++) if (globalListeners[i].type === type && !globalListeners[i].removed) return true;
    return false;
  };
  // fires a trusted PromiseRejectionEvent at the global object; false when a listener canceled it
  function fireRejection(type, cancelable, promise) {
    if (!listening(type)) return true;
    const event = force(group).rejectionEvent(type, cancelable, promise, promiseState(promise)[1]);
    const st = eventState(event);
    st.trusted = true;
    return dispatch(G, globalListeners, event, st);
  }
  // One rejection task, which the host runs in order (Goccia.Promise TakeRejectionTask, ADR 0282): the task HTML's
  // "notify about rejected promises" (§ 8.1.4.7) queues for a list of promises, or the one § 8.1.6.4's
  // HostPromiseRejectionTracker queues when a promise in the outstanding rejected promises set gets a handler. For each
  // promise of a list that still has no handler it fires a cancelable unhandledrejection; one still without a handler
  // then joins the outstanding set, and one whose event was not canceled stays the run's (or the test runner's unit's)
  // failure, the report a browser would write to its console (ADR 0124)
  shared.rejectionTask = (task, handled) => {
    if (handled) { fireRejection('rejectionhandled', false, task); return; }
    for (let p = nextRejected(task); p; p = nextRejected(task)) {
      if (promiseHandled(p)) continue;
      const notCanceled = fireRejection('unhandledrejection', true, p);
      rejectionNotified(p, !notCanceled);
    }
  };

  webGlobal(G, 'reportError', reportError);
  webGlobal(G, 'queueMicrotask', queueMicrotask);
  lazy.property(group, G, 'ErrorEvent', 5);
  lazy.property(group, G, 'PromiseRejectionEvent', 5);
  lazy.property(group, G, 'Event', 5);
  lazy.property(group, G, 'CustomEvent', 5);
  hidden(G, 'EventTarget', EventTarget);
  lazy.property(group, G, 'AbortController', 5);
  lazy.property(group, G, 'AbortSignal', 5);
  // for fetch.js and the timers: through the group, built or not, so a call counts the same instructions either way
  shared.isAbortSignal = isAbortSignal;
  shared.onAbort = (s, fn) => force(group).onAbort(s, fn);
  shared.isAborted = (s) => force(group).isAborted(s);
  shared.expireTimeouts = (list) => force(group).expireTimeouts(list);
  shared.abortReason = (s) => force(group).abortReason(s);
  shared.signalRemaining = (s) => force(group).signalRemaining(s);
  // a signal of the engine's own, for a fetch handler (Goccia.FetchHandler), and its abort
  shared.newSignal = () => force(group).newSignal();
  shared.abortSignal = (s, reason) => force(group).abortSignal(s, reason);
  shared.EventTarget = EventTarget;
  shared.runtimeGlobals.push('EventTarget', 'Event', 'CustomEvent', 'ErrorEvent', 'PromiseRejectionEvent', 'AbortController', 'AbortSignal', 'reportError');
})
