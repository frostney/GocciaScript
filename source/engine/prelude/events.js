// Event, EventTarget, AbortController and AbortSignal (DOM Standard) for the CLI host, as GocciaScript has
// them: accessors are not enumerable (ADR 0104), and an exception a listener throws propagates out of
// dispatchEvent. Called once per realm with the global object, the host's natives (n) and the preludes' shared
// internals (DOMException, timers).
(function (G, n, shared) {
  'use strict';
  const DOMException = shared.DOMException;
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into these interfaces
  const { TypeError, String, Number } = G;
  const defineProperty = Object.defineProperty, getOwnPropertyDescriptor = Object.getOwnPropertyDescriptor, ReflectApply = Reflect.apply, MathMax = Math.max;
  const ObjectCreate = Object.create, ObjectSetPrototypeOf = Object.setPrototypeOf;
  const NumberIsFinite = Number.isFinite, MAX_SAFE_INTEGER = Number.MAX_SAFE_INTEGER;
  // the engine's WeakRef (builtins5 installs it before any host prelude runs), for AbortSignal's weak source links
  const WeakRefCtor = G.WeakRef, weakDeref = G.WeakRef.prototype.deref;
  const hidden = (o, k, v) => defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: false, configurable: true });
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  const copyList = (list) => { const r = []; for (let i = 0; i < list.length; i++) append(r, list[i]); return r; };
  const isObject = (v) => v !== null && (typeof v === 'object' || typeof v === 'function');

  // ---------------- Event ----------------
  let eventState;   // the event's internal record, for EventTarget
  let isTrustedGetter;   // the one getter every event's own isTrusted property shares
  // the EventInit dictionary: null and undefined are an empty one
  const eventInit = (dict, what) => {
    if (dict !== undefined && dict !== null && !isObject(dict))
      throw new TypeError(`Failed to construct '${what}': The provided value is not of type '${what}Init'.`);
    return dict === undefined || dict === null ? { __proto__: null } : dict;
  };
  // WebIDL's DOMString conversion: ToString, which throws for a symbol
  const toDOMString = (v) => {
    if (typeof v === 'symbol') throw new TypeError('Cannot convert a Symbol value to a string');
    return String(v);
  };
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
        timeStamp: n.hrNow() };
      // [LegacyUnforgeable]: an own, non-configurable accessor on each event, with one getter for all of them;
      // not enumerable, as this runtime's accessors are not (ADR 0104)
      defineProperty(this, 'isTrusted', { __proto__: null, get: isTrustedGetter, enumerable: false, configurable: false });
    }
    static { eventState = (e) => (isObject(e) && #s in e ? e.#s : undefined); }
  }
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
  ObjectSetPrototypeOf(Event.prototype, Object.prototype);
  Object.defineProperty(Event.prototype, Symbol.toStringTag, { __proto__: null, value: 'Event', configurable: true });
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
  Object.defineProperty(CustomEvent.prototype, Symbol.toStringTag, { __proto__: null, value: 'CustomEvent', configurable: true });

  // ---------------- EventTarget ----------------
  let listenersOf;   // the target's listener list, for AbortSignal
  let fireEvent;   // (target, type): fire a trusted event, for AbortSignal
  function flatten(options, withPassive) {
    if (!isObject(options)) return { capture: !!options, once: false, passive: false, signal: null };
    const capture = !!options.capture;
    if (!withPassive) return { capture };
    const once = !!options.once, passive = !!options.passive;
    const signal = options.signal;
    if (signal !== undefined && !shared.isAbortSignal(signal))
      throw new TypeError("Failed to execute 'addEventListener' on 'EventTarget': member signal is not of type 'AbortSignal'.");
    return { capture, once, passive, signal: signal === undefined ? null : signal };
  }
  class EventTarget {
    #listeners = [];
    constructor() {}
    static #check(t, what) {
      if (!isObject(t) || !(#listeners in t)) throw new TypeError(`EventTarget.prototype.${what}: Illegal invocation`);
    }
    addEventListener(type, callback, options = undefined) {
      EventTarget.#check(this, 'addEventListener');
      if (arguments.length < 2) throw new TypeError("Failed to execute 'addEventListener' on 'EventTarget': 2 arguments required.");
      if (typeof type === 'symbol') throw new TypeError('Cannot convert a Symbol value to a string');
      type = String(type);
      if (callback !== null && callback !== undefined && !isObject(callback))
        throw new TypeError("Failed to execute 'addEventListener' on 'EventTarget': parameter 2 is not of type 'Object'.");
      const o = flatten(options, true);
      if (callback === null || callback === undefined) return;
      if (o.signal !== null && shared.isAborted(o.signal)) return;
      if (this.#find(type, callback, o.capture) !== undefined) return;
      const l = { type, callback, capture: o.capture, once: o.once, passive: o.passive, signal: o.signal, removed: false };
      append(this.#listeners, l);
      if (o.signal !== null) shared.onAbort(o.signal, () => this.#remove(l));
    }
    removeEventListener(type, callback, options = undefined) {
      EventTarget.#check(this, 'removeEventListener');
      if (arguments.length < 2) throw new TypeError("Failed to execute 'removeEventListener' on 'EventTarget': 2 arguments required.");
      if (typeof type === 'symbol') throw new TypeError('Cannot convert a Symbol value to a string');
      type = String(type);
      if (callback !== null && callback !== undefined && !isObject(callback))
        throw new TypeError("Failed to execute 'removeEventListener' on 'EventTarget': parameter 2 is not of type 'Object'.");
      const o = flatten(options, false);
      const l = this.#find(type, callback, o.capture);
      if (l !== undefined) this.#remove(l);
    }
    #find(type, callback, capture) {
      const list = this.#listeners;
      for (let i = 0; i < list.length; i++) {
        const x = list[i];
        if (!x.removed && x.type === type && x.callback === callback && x.capture === capture) return x;
      }
      return undefined;
    }
    #remove(l) {
      l.removed = true;
      const list = this.#listeners;
      let i = 0;
      while (i < list.length && list[i] !== l) i++;
      if (i === list.length) return;
      for (; i + 1 < list.length; i++) list[i] = list[i + 1];
      list.length--;
    }
    dispatchEvent(event) {
      EventTarget.#check(this, 'dispatchEvent');
      const s = eventState(event);
      if (s === undefined) throw new TypeError("Failed to execute 'dispatchEvent' on 'EventTarget': parameter 1 is not of type 'Event'.");
      if (s.dispatching) throw new DOMException("Failed to execute 'dispatchEvent' on 'EventTarget': The event is already being dispatched.", 'InvalidStateError');
      // an event a script dispatches is not trusted
      s.trusted = false;
      return this.#dispatch(event, s);
    }
    #dispatch(event, s) {
      s.dispatching = true;
      s.target = this;
      s.currentTarget = this;
      s.phase = 2;
      try {
        // the listeners when the dispatch started; one removed meanwhile does not run
        const listeners = copyList(this.#listeners);
        for (let i = 0; i < listeners.length; i++) {
          const l = listeners[i];
          if (l.removed || l.type !== s.type) continue;
          if (s.stopNow) break;
          if (l.once) this.#remove(l);
          if (l.passive) s.inPassive = true;
          try {
            if (typeof l.callback === 'function') ReflectApply(l.callback, this, [event]);
            else {
              const handle = l.callback.handleEvent;
              if (typeof handle !== 'function') throw new TypeError('handleEvent is not a function');
              ReflectApply(handle, l.callback, [event]);
            }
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
    static {
      listenersOf = (t) => t.#listeners;
      // fires an event the engine creates itself, which is trusted (DOM § 2.10 "fire an event")
      fireEvent = (t, type) => { const event = new Event(type); const s = eventState(event); s.trusted = true; return t.#dispatch(event, s); };
    }
  }
  Object.defineProperty(EventTarget.prototype, Symbol.toStringTag, { __proto__: null, value: 'EventTarget', configurable: true });
  // EventTarget's own methods, for AbortSignal's internal steps (a script may replace the prototype's)
  const addListener = EventTarget.prototype.addEventListener, removeListener = EventTarget.prototype.removeEventListener;
  void listenersOf;

  // ---------------- AbortSignal and AbortController ----------------
  let creating = false;
  let signalAbort;
  let nextTimeoutOrder = 0;
  class AbortSignal extends EventTarget {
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
    constructor() {
      if (!creating) throw new TypeError('Illegal constructor');
      super();
    }
    static #check(s, what) {
      if (!isObject(s) || !(#aborted in s)) throw new TypeError(`AbortSignal.prototype.${what}: Illegal invocation`);
    }
    static #create() {
      creating = true;
      try { return new AbortSignal(); } finally { creating = false; }
    }
    #timeOut() {
      this.#deadline = -1;
      this.#signalAbort(new DOMException('The operation timed out.', 'TimeoutError'));
    }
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
    // DOM § 3.2 "signal abort": the signal and every dependent not yet aborted take the reason first; then the
    // signal runs its abort steps, and then each of those dependents in order. A dependent that has its reason
    // drops its sources, which it no longer needs. An exception from one signal's steps (a listener's, which
    // propagates here as dispatchEvent's does) does not stop the others': the first one is thrown after them all.
    #signalAbort(reason) {
      if (this.#aborted) return;
      this.#aborted = true;
      this.#reason = reason === undefined ? new DOMException('This operation was aborted', 'AbortError') : reason;
      const toAbort = [];
      const dependents = this.#dependents;
      for (let i = 0; i < dependents.length; i++) {
        const d = dependents[i];
        if (d.#aborted) continue;
        d.#aborted = true;
        d.#reason = this.#reason;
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
    static abort(reason = undefined) {
      const s = AbortSignal.#create();
      s.#aborted = true;
      s.#reason = reason === undefined ? new DOMException('This operation was aborted', 'AbortError') : reason;
      return s;
    }
    static timeout(milliseconds) {
      if (arguments.length < 1) throw new TypeError("Failed to execute 'timeout' on 'AbortSignal': 1 argument required, but only 0 present.");
      const ms = Number(milliseconds);
      if (!NumberIsFinite(ms) || ms < 0 || ms > MAX_SAFE_INTEGER)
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
      // WebIDL sequence<AbortSignal>: the argument's own iterator
      const list = [...signals];
      for (let i = 0; i < list.length; i++) if (!isObject(list[i]) || !(#aborted in list[i])) throw new TypeError("Failed to execute 'any' on 'AbortSignal': member is not of type 'AbortSignal'.");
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
      shared.isAbortSignal = (v) => isObject(v) && #aborted in v;
      shared.onAbort = (s, fn) => { if (!s.#aborted) append(s.#algorithms, fn); };
      shared.isAborted = (s) => s.#aborted;
      // the fetch pump found a deadline passed while requests waited on their signals: the timer tasks of the timeout
      // signals past their deadlines, on the wall clock the requests' I/O keeps. A dependent signal (AbortSignal.any's)
      // has no deadline of its own: its sources that are timeout signals do. Every due one among all the waiting
      // requests' signals times out in the order their timer tasks would run, by deadline and then by creation, so
      // the source due first aborts first and its reason is the one its dependents take (#2635)
      shared.expireTimeouts = (signals) => {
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
        for (let i = 0; i < signals.length; i++) {
          const s = signals[i];
          if (!s.#dependent) consider(s);
          else for (let j = 0; j < s.#sources.length; j++) consider(ReflectApply(weakDeref, s.#sources[j], []));
        }
        for (let i = 0; i < due.length; i++) if (!due[i].#aborted && due[i].#deadline >= 0) due[i].#timeOut();
      };
      shared.abortReason = (s) => s.#reason;
      // the milliseconds left on an AbortSignal.timeout signal, for fetch's worker: for a dependent signal the least
      // left on its sources that are timeout signals; -1 for a signal with no deadline
      const remaining = (s) => s.#deadline < 0 ? -1 : MathMax(0, s.#deadline - n.hrNow());
      shared.signalRemaining = (s) => {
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
  }
  Object.defineProperty(AbortSignal.prototype, Symbol.toStringTag, { __proto__: null, value: 'AbortSignal', configurable: true });

  class AbortController {
    #signal;
    constructor() {
      creating = true;
      try { this.#signal = new AbortSignal(); } finally { creating = false; }
    }
    static #check(c, what) {
      if (!isObject(c) || !(#signal in c)) throw new TypeError(`AbortController.prototype.${what}: Illegal invocation`);
    }
    get signal() { AbortController.#check(this, 'signal'); return this.#signal; }
    abort(reason = undefined) { AbortController.#check(this, 'abort'); signalAbort(this.#signal, reason); }
  }
  Object.defineProperty(AbortController.prototype, Symbol.toStringTag, { __proto__: null, value: 'AbortController', configurable: true });

  hidden(G, 'Event', Event);
  hidden(G, 'CustomEvent', CustomEvent);
  hidden(G, 'EventTarget', EventTarget);
  hidden(G, 'AbortController', AbortController);
  hidden(G, 'AbortSignal', AbortSignal);
  shared.Event = Event;
  shared.EventTarget = EventTarget;
  shared.runtimeGlobals.push('EventTarget', 'Event', 'CustomEvent', 'AbortController', 'AbortSignal');
})
