// goccia:semver for the CLI host: node-semver's main export over lwpt's Semver package
// (SemVer 2.0.0), as Goccia.HostSemver binds it. The parsing and comparing are the package's, reached through the
// n.semver(op, ...) dispatcher, which answers in JSON (a parse error throws a TypeError or an Error). Called once per realm with the global object, the host's natives (n) and the preludes' shared
// internals; registers the module.
(function (G, n, shared) {
  'use strict';
  // what the functions below call, captured before any script runs: a script that replaces a prototype method or a
  // global does not reach into the module
  const { TypeError, String, Number, Symbol } = G;
  const ArrayJoin = Array.prototype.join;
  const JSONParse = JSON.parse, JSONStringify = JSON.stringify, ArrayIsArray = Array.isArray, ObjectCreate = Object.create;
  const ObjectHasOwn = Object.hasOwn, ObjectSetPrototypeOf = Object.setPrototypeOf, ObjectKeys = Object.keys;
  const lazyGroup = n.lazy.group, force = n.lazy.force;
  const ReflectApply = Reflect.apply, defineProperty = Object.defineProperty, semverOp = n.semver;
  // a list append that defines the index (a setter on Array.prototype must not see it)
  const append = (list, v) => { defineProperty(list, list.length, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true }); };
  // the dispatcher's answer for op and the arguments after it (spreading them would look up the array iterator)
  const call = function (op) { return JSONParse(ReflectApply(semverOp, n, arguments)); };

  // The rest builds the module on its first import (deferred set-up, ADR 0266): the build reads only the captures
  // above.
  const group = lazyGroup(() => {
    // options as node-semver's parseOptions reads them: falsy is none, anything else that is not an object is loose
    function optionsOf(v) {
      const o = { loose: false, includePrerelease: false, rtl: false };
      if (!v) return o;
      if (typeof v !== 'object') { o.loose = true; return o; }
      o.loose = !!v.loose;
      o.includePrerelease = !!v.includePrerelease;
      o.rtl = !!v.rtl;
      return o;
    }
    const bits = (o) => (o.loose ? 1 : 0) | (o.includePrerelease ? 2 : 0) | (o.rtl ? 4 : 0);
    const optionsObject = (o) => ({ loose: o.loose, includePrerelease: o.includePrerelease, rtl: o.rtl });
    const typeError = (m) => new TypeError(m);
    // a list of versions as JSON for the dispatcher: a SemVer stands for the text of its fields
    function list(v) {
      if (!ArrayIsArray(v)) throw typeError('Expected an array of versions');
      // no prototype: JSON.stringify reads a list's toJSON, which a script may have put on Array.prototype or
      // Object.prototype
      const r = ObjectSetPrototypeOf([], null);
      // Array.prototype.sort puts undefined last without comparing it, and no range takes it
      for (let i = 0; i < v.length; i++) if (v[i] !== undefined) append(r, v[i] instanceof SemVer ? semverText(v[i]) : String(v[i]));
      return JSONStringify(r);
    }

    // ---------------- the classes ----------------
    // an object's field: a new one defined as an assignment would make it (assigning would reach a setter a script put
    // on Object.prototype), an own one assigned (inc() updates a version in place, keeping its attributes)
    const field = (o, k, v) => {
      if (ObjectHasOwn(o, k)) o[k] = v;
      else defineProperty(o, k, { __proto__: null, value: v, writable: true, enumerable: true, configurable: true });
    };
    function writeSemver(target, r) {
      field(target, 'options', optionsObject(r.options));
      field(target, 'loose', r.options.loose);
      field(target, 'includePrerelease', r.options.includePrerelease);
      field(target, 'raw', r.raw);
      field(target, 'version', r.version);
      field(target, 'major', r.major);
      field(target, 'minor', r.minor);
      field(target, 'patch', r.patch);
      field(target, 'prerelease', r.prerelease);
      field(target, 'build', r.build);
      return target;
    }
    const semverObject = (r) => writeSemver(ObjectCreate(SemVer.prototype), r);
    // the semver of a comparator that takes any version, as node-semver's Comparator.ANY
    const ANY = Symbol('SemVer ANY');
    function comparatorObject(c) {
      const o = ObjectCreate(Comparator.prototype);
      field(o, 'options', optionsObject(c.options));
      field(o, 'loose', c.options.loose);
      field(o, 'operator', c.operator);
      field(o, 'semver', c.any ? ANY : semverObject(c.semver));
      field(o, 'value', c.value);
      return o;
    }
    function rangeObject(r) {
      const o = ObjectCreate(Range.prototype);
      field(o, 'options', optionsObject(r.options));
      field(o, 'loose', r.options.loose);
      field(o, 'includePrerelease', r.options.includePrerelease);
      field(o, 'raw', r.raw);
      field(o, 'range', r.range);
      const set = [];
      for (let i = 0; i < r.set.length; i++) {
        const cs = r.set[i], row = [];
        for (let j = 0; j < cs.length; j++) append(row, comparatorObject(cs[j]));
        append(set, row);
      }
      field(o, 'set', set);
      return o;
    }
    // a SemVer as text for the dispatcher: made from its fields, which node-semver's methods read too, so a script's
    // edit of one counts. A loose version of 256 characters can gain a "-" that way and be too long to read again: its
    // raw text stands for it.
    const semverText = (v) => {
      let text = `${v.major}.${v.minor}.${v.patch}`;
      if (v.prerelease.length) text += `-${ReflectApply(ArrayJoin, v.prerelease, ['.'])}`;
      if (v.build && v.build.length) text += `+${ReflectApply(ArrayJoin, v.build, ['.'])}`;
      return text.length > 256 ? String(v.raw) : text;
    };
    const semverBits = (v) => bits(optionsOf(v.options));

    // new SemVer(version, options): a SemVer of the same options is that SemVer; another one is read again from its
    // version; anything but text is a TypeError
    function semverOf(version, options) {
      const o = optionsOf(options);
      if (version instanceof SemVer) {
        if (version.loose === o.loose && version.includePrerelease === o.includePrerelease) return version;
        version = version.version;
      } else if (typeof version !== 'string') {
        throw typeError(`Invalid version. Must be a string. Got type "${typeof version}".`);
      }
      return semverObject(call('semver', version, bits(o)));
    }
    // the text of a version argument for the dispatcher, which reads it with the call's options
    function versionText(version) {
      if (version instanceof SemVer) return String(version.version);
      if (typeof version !== 'string') throw typeError(`Invalid version. Must be a string. Got type "${typeof version}".`);
      return version;
    }
    // what node-semver's range.trim() or comp.trim() throws for a value that is not text
    const notText = (v, name, method) => typeError(v === undefined || v === null
      ? `Cannot read properties of ${v} (reading '${method}')` : `${name}.${method} is not a function`);
    // the text of a range argument, as new Range(range) reads it
    function rangeText(range) {
      if (range instanceof Range) return String(range.raw);
      if (range instanceof Comparator) return String(range.value);
      if (typeof range !== 'string') throw notText(range, 'range', 'trim');
      return range;
    }

    function SemVer(version, options) { return semverOf(version, options); }
    function Comparator(comp, options) {
      const o = optionsOf(options);
      if (comp instanceof Comparator) {
        if (comp.loose === o.loose) return comp;
        comp = comp.value;
      }
      if (typeof comp !== 'string') throw notText(comp, 'comp', 'trim');
      return comparatorObject(call('comparator', comp, bits(o)));
    }
    function Range(range, options) {
      const o = optionsOf(options);
      if (range instanceof Range) {
        if (range.loose === o.loose && range.includePrerelease === o.includePrerelease) return range;
        return rangeObject(call('range', String(range.raw), bits(o)));
      }
      if (range instanceof Comparator) return rangeObject(call('range', String(range.value), bits(optionsOf(range.options))));
      if (typeof range !== 'string') throw notText(range, 'range', 'trim');
      return rangeObject(call('range', range, bits(o)));
    }
    const def = (proto, name, fn, length) => {
      defineProperty(fn, 'name', { __proto__: null, value: name, configurable: true });
      defineProperty(fn, 'length', { __proto__: null, value: length, configurable: true });
      defineProperty(proto, name, { __proto__: null, value: fn, writable: true, enumerable: false, configurable: true });
    };
    def(SemVer.prototype, 'format', function () {
      let v = `${this.major}.${this.minor}.${this.patch}`;
      if (this.prerelease.length) v += `-${ReflectApply(ArrayJoin, this.prerelease, ['.'])}`;
      field(this, 'version', v);
      return v;
    }, 0);
    def(SemVer.prototype, 'toString', function () { return this.version; }, 0);
    // compare, compareMain, comparePre and compareBuild: another SemVer as it is, else read with this one's options
    const semverMethod = (name) => function (other) {
      if (other instanceof SemVer) return call('semverMethod', name, semverText(this), semverBits(this), 1, semverText(other), semverBits(other));
      if (typeof other !== 'string') throw typeError(`Invalid version. Must be a string. Got type "${typeof other}".`);
      return call('semverMethod', name, semverText(this), semverBits(this), 0, other, 0);
    };
    def(SemVer.prototype, 'compare', semverMethod('compare'), 1);
    def(SemVer.prototype, 'compareMain', semverMethod('compareMain'), 1);
    def(SemVer.prototype, 'comparePre', semverMethod('comparePre'), 1);
    def(SemVer.prototype, 'compareBuild', semverMethod('compareBuild'), 1);
    // the identifier and identifierBase as the dispatcher's flags: 1 identifier truthy, 2 truthy and not text,
    // 4 identifierBase === false, 8 Number(identifierBase) truthy
    const incFlags = (identifier, identifierBase) => (identifier ? 1 : 0) | (identifier && typeof identifier !== 'string' ? 2 : 0) |
      (identifierBase === false ? 4 : 0) | (Number(identifierBase) ? 8 : 0);
    def(SemVer.prototype, 'inc', function (release, identifier, identifierBase) {
      if (typeof release !== 'string') throw notText(release, 'release', 'startsWith');
      const r = call('incStrict', semverText(this), semverBits(this), release, identifier ? String(identifier) : '',
        incFlags(identifier, identifierBase), String(this.raw));
      writeSemver(this, r);
      return this;
    }, 1);
    defineProperty(Comparator, 'ANY', { __proto__: null, get: () => ANY, enumerable: false, configurable: true });
    def(Comparator.prototype, 'toString', function () { return this.value; }, 0);
    // a comparator for the dispatcher as node-semver holds it: its operator and its SemVer (fields and options),
    // not its value read again, which can be another text (a loose version gains a "-" before its prerelease)
    const comparatorArgs = (c) => (c.semver === ANY || !(c.semver instanceof SemVer)
      ? [1, String(c.operator), '', 0, bits(optionsOf(c.options))]
      : [0, String(c.operator), semverText(c.semver), semverBits(c.semver), bits(optionsOf(c.options))]);
    def(Comparator.prototype, 'test', function (version) {
      if (this.semver === ANY || version === ANY) return true;
      if (typeof version === 'string' || version instanceof SemVer) {
        const a = comparatorArgs(this);
        return call('comparatorTest', a[0], a[1], a[2], a[3], a[4], argText(version, optionsOf(this.options)));
      }
      throw typeError(`Invalid version. Must be a string. Got type "${typeof version}".`);
    }, 1);
    def(Comparator.prototype, 'intersects', function (comp, options) {
      if (!(comp instanceof Comparator)) throw typeError('a Comparator is required');
      const a = comparatorArgs(this), b = comparatorArgs(comp);
      return call('comparatorIntersects', a[0], a[1], a[2], a[3], a[4], b[0], b[1], b[2], b[3], b[4], bits(optionsOf(options)));
    }, 1);
    def(Range.prototype, 'toString', function () { return this.range; }, 0);
    def(Range.prototype, 'format', function () { return this.range; }, 0);
    def(Range.prototype, 'test', function (version) {
      if (!version) return false;
      return call('rangeTest', String(this.raw), bits(optionsOf(this.options)), argText(version, optionsOf(this.options)));
    }, 1);
    def(Range.prototype, 'intersects', function (range, options) {
      if (!(range instanceof Range)) throw typeError('a Range is required');
      return call('rangeIntersects', String(this.raw), bits(optionsOf(this.options)), String(range.raw),
        bits(optionsOf(range.options)), bits(optionsOf(options)));
    }, 1);

    // ---------------- the functions ----------------
    // each as node-semver's: a function that answers null for a version it cannot read catches, the others throw
    const nullable = (v) => (v === '' ? null : v);
    const orNull = (f) => { try { return f(); } catch (e) { return null; } };
    // the element of a list whose version text the dispatcher chose (the first of that text)
    const pickFrom = (vs, text) => {
      if (text === '') return null;
      for (let i = 0; i < vs.length; i++) {
        const t = vs[i] instanceof SemVer ? semverText(vs[i]) : String(vs[i]);
        if (t === text) return vs[i];
      }
      return text;
    };
    // the two versions of compare and compareBuild as text for the dispatcher, which reads them with the call's
    // options: a SemVer of those options as its fields have it, another by its version; the first is read before the second's
    // type is refused, as new SemVer(a) runs before new SemVer(b)
    const isVersion = (v) => typeof v === 'string' || v instanceof SemVer;
    function argText(v, o) {
      if (v instanceof SemVer) return v.loose === o.loose && v.includePrerelease === o.includePrerelease ? semverText(v) : String(v.version);
      return versionText(v);
    }
    // sort and rsort sort the list in place, as Array.prototype.sort does: undefined goes last and is not compared
    const sortList = (versions, options, direction) => {
      const o = optionsOf(options), given = [], texts = ObjectSetPrototypeOf([], null);
      for (let i = 0; i < versions.length; i++) if (versions[i] !== undefined) append(given, versions[i]);
      if (given.length > 1) {
        for (let i = 0; i < given.length; i++) append(texts, argText(given[i], o));
        const order = call('sort', JSONStringify(texts), bits(o), direction);
        for (let i = 0; i < order.length; i++) versions[i] = given[order[i]];
      } else if (given.length === 1) {
        versions[0] = given[0];
      }
      for (let i = given.length; i < versions.length; i++) versions[i] = undefined;
      return versions;
    };
    function pair(a, b, loose) {
      const o = optionsOf(loose), x = argText(a, o);
      if (!isVersion(b)) call('semver', x, bits(o));
      return [x, argText(b, o), bits(o)];
    }
    // two range arguments as text: the first is read before the second's type is refused
    function rangePair(a, b, options) {
      const o = bits(optionsOf(options)), x = rangeText(a);
      if (typeof b !== 'string' && !(b instanceof Range) && !(b instanceof Comparator)) call('range', x, o);
      return [x, rangeText(b), o];
    }
    const fns = {
      valid(version, options) { const v = fns.parse(version, options); return v === null ? null : v.version; },
      clean(version, options) {
        if (typeof version !== 'string') throw typeError('version.trim is not a function');
        return nullable(call('clean', version, bits(optionsOf(options))));
      },
      parse(version, options) { return version instanceof SemVer ? version : orNull(() => semverOf(version, options)); },
      inc(version, release, options, identifier, identifierBase) {
        if (typeof options === 'string') { identifierBase = identifier; identifier = options; options = undefined; }
        if (typeof release !== 'string') return null;
        const text = version instanceof SemVer ? version.version : version;
        if (typeof text !== 'string') return null;
        return call('inc', text, bits(optionsOf(options)), release, identifier ? String(identifier) : '', incFlags(identifier, identifierBase));
      },
      prerelease(version, options) {
        const v = fns.parse(version, options);
        return v !== null && v.prerelease.length ? v.prerelease : null;
      },
      major(a, loose) { return semverOf(a, loose).major; },
      minor(a, loose) { return semverOf(a, loose).minor; },
      patch(a, loose) { return semverOf(a, loose).patch; },
      intersects(r1, r2, options) { const p = rangePair(r1, r2, options); return call('intersects', p[0], p[1], p[2]); },
      gt(a, b, loose) { return fns.compare(a, b, loose) > 0; },
      gte(a, b, loose) { return fns.compare(a, b, loose) >= 0; },
      lt(a, b, loose) { return fns.compare(a, b, loose) < 0; },
      lte(a, b, loose) { return fns.compare(a, b, loose) <= 0; },
      eq(a, b, loose) { return fns.compare(a, b, loose) === 0; },
      neq(a, b, loose) { return fns.compare(a, b, loose) !== 0; },
      cmp(a, op, b, loose) {
        if (op === '===' || op === '!==') {
          if (typeof a === 'object' && a !== null) a = a.version;
          if (typeof b === 'object' && b !== null) b = b.version;
          return op === '===' ? a === b : a !== b;
        }
        if (op === '' || op === '=' || op === '==') return fns.eq(a, b, loose);
        if (op === '!=') return fns.neq(a, b, loose);
        if (op === '>') return fns.gt(a, b, loose);
        if (op === '>=') return fns.gte(a, b, loose);
        if (op === '<') return fns.lt(a, b, loose);
        if (op === '<=') return fns.lte(a, b, loose);
        throw typeError(`Invalid operator: ${op}`);
      },
      compare(a, b, loose) { const p = pair(a, b, loose); return call('compare', p[0], p[1], p[2]); },
      rcompare(a, b, loose) { return fns.compare(b, a, loose); },
      compareBuild(a, b, loose) { const p = pair(a, b, loose); return call('compareBuild', p[0], p[1], p[2]); },
      compareLoose(a, b) { return fns.compare(a, b, true); },
      diff(version1, version2) {
        const text = (v) => (v instanceof SemVer ? semverText(v) : versionText(v)), a = text(version1);
        if (!isVersion(version2)) call('semver', a, 0);
        return nullable(call('diff', a, text(version2)));
      },
      sort(list_, loose) { return sortList(list_, loose, 1); },
      rsort(list_, loose) { return sortList(list_, loose, -1); },
      validRange(range, options) { return orNull(() => nullable(call('validRange', rangeText(range), bits(optionsOf(options))))); },
      satisfies(version, range, options) {
        let text;
        try { text = rangeText(range); } catch (e) { return false; }
        if (!version) return false;
        // a version of another type is refused only once the range reads
        if (!isVersion(version) && fns.validRange(range, options) === null) return false;
        return call('satisfies', argText(version, optionsOf(options)), text, bits(optionsOf(options)));
      },
      maxSatisfying(versions, range, options) {
        const text = orNull(() => rangeText(range));
        return text === null ? null : pickFrom(versions, call('maxSatisfying', list(versions), text, bits(optionsOf(options))));
      },
      minSatisfying(versions, range, options) {
        const text = orNull(() => rangeText(range));
        return text === null ? null : pickFrom(versions, call('minSatisfying', list(versions), text, bits(optionsOf(options))));
      },
      minVersion(range, loose) { const v = call('minVersion', rangeText(range), bits(optionsOf(loose))); return v === null ? null : semverObject(v); },
      gtr(version, range, options) { return call('gtr', argText(version, optionsOf(options)), rangeText(range), bits(optionsOf(options))); },
      ltr(version, range, options) { return call('ltr', argText(version, optionsOf(options)), rangeText(range), bits(optionsOf(options))); },
      outside(version, range, hilo, options) { return call('outside', argText(version, optionsOf(options)), rangeText(range), String(hilo), bits(optionsOf(options))); },
      simplifyRange(versions, range, options) {
        // node-semver sorts the caller's list, and undefined, sorted last, ends the last run
        const v = sortList(versions, options, 0), first = v[0], ranges = [];
        let min = null, max = null;
        const close = (end) => {
          if (min === null) return;
          append(ranges, min === end ? `${min}` : end === null ? (min === first ? '*' : `>=${min}`)
            : min === first ? `<=${end}` : `${min} - ${end}`);
          min = null;
        };
        for (let i = 0; i < v.length; i++) {
          if (fns.satisfies(v[i], range, options)) { max = v[i]; if (min === null) min = max; }
          else close(max);
        }
        close(null);
        const simplified = ReflectApply(ArrayJoin, ranges, [' || ']);
        const original = range !== null && range !== undefined && typeof range.raw === 'string' ? range.raw : String(range);
        return simplified.length < original.length ? simplified : range;
      },
      subset(sub, dom, options) {
        if (sub === dom) return true;
        const p = rangePair(sub, dom, options);
        return call('subset', p[0], p[1], p[2]);
      },
      toComparators(range, options) { return call('toComparators', rangeText(range), bits(optionsOf(options))); },
      coerce(version, options) {
        if (version instanceof SemVer) return version;
        if (typeof version === 'number') version = String(version);
        if (typeof version !== 'string') return null;
        const r = call('coerce', version, bits(optionsOf(options)));
        return r === null ? null : semverObject(r);
      }
    };
    const lengths = { __proto__: null, inc: 2, clean: 1, intersects: 2, gt: 2, gte: 2, lt: 2, lte: 2, eq: 2, neq: 2, cmp: 3, compare: 2, rcompare: 2,
      compareBuild: 2, compareLoose: 2, diff: 2, satisfies: 2, maxSatisfying: 2, minSatisfying: 2, gtr: 2, ltr: 2, outside: 3,
      simplifyRange: 2, subset: 2 };
    const fnNames = ObjectKeys(fns);
    for (let i = 0; i < fnNames.length; i++) defineProperty(fns[fnNames[i]], 'length', { __proto__: null, value: lengths[fnNames[i]] !== undefined ? lengths[fnNames[i]] : 1, configurable: true });

    // defined, not assigned: a setter a script put on Object.prototype must not see the names
    const pick = (names) => { const o = {}; for (let i = 0; i < names.length; i++) CreateDataPropertyOrThrow(o, names[i], fns[names[i]]); return o; };
    const ns = {
      SemVer, Comparator, Range,
      SEMVER_SPEC_VERSION: '2.0.0',
      RELEASE_TYPES: ['major', 'premajor', 'minor', 'preminor', 'patch', 'prepatch', 'prerelease'],
      ...fns,
      classes: { Comparator, Range, SemVer, comparator: Comparator, range: Range, semver: SemVer },
      functions: pick(['clean', 'cmp', 'coerce', 'compare', 'compareBuild', 'compareLoose', 'diff', 'eq', 'gt', 'gte', 'inc',
        'lt', 'lte', 'major', 'minor', 'neq', 'parse', 'patch', 'prerelease', 'rcompare', 'rsort', 'satisfies', 'sort', 'valid']),
      ranges: pick(['gtr', 'intersects', 'ltr', 'maxSatisfying', 'minSatisfying', 'minVersion', 'outside', 'simplifyRange',
        'subset', 'toComparators', 'validRange'])
    };
    return ns;
  });
  shared.hostModules['goccia:semver'] = () => force(group);
})
