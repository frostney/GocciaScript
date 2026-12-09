// Temporal and Intl are set up on their first use in the engine's realm (ADR 0266) and at once in a realm
// $262.createRealm makes. An intrinsic one realm asks of another (GetPrototypeFromConstructor with a new.target whose
// prototype is not an object) is the other realm's own, whether that realm has built it yet or not: the first two
// constructs below reach this realm's Temporal.PlainDate.prototype and Intl.Collator.prototype before anything here
// has used Temporal or Intl. Run with goccia --test262 --harness '$262.js' (for $262.createRealm), with deferred
// set-up and with GOCCIA_LAZY_SETUP=0; the last line is the result.
"use strict";
let bad = 0;
function check(what, got, want) { if (!Object.is(got, want)) { bad++; console.log('FAIL', what, String(got), String(want)); } }

const other = $262.createRealm().global;
const mine = function () {};
mine.prototype = null;
const theirs = new other.Function();
theirs.prototype = null;

// this realm's intrinsics asked for from the other realm's constructors, before this realm's first use
const date = Reflect.construct(other.Temporal.PlainDate, [2020, 1, 2], mine);
const collator = Reflect.construct(other.Intl.Collator, [], mine);
check('this realm builds its PlainDate.prototype for another realm', Object.getPrototypeOf(date), Temporal.PlainDate.prototype);
check('this realm builds its Collator.prototype for another realm', Object.getPrototypeOf(collator), Intl.Collator.prototype);
check('the date is a date', date.day, 2);

// the other way: the other realm's, this realm's built now
const duration = Reflect.construct(Temporal.Duration, [1], theirs);
const locale = Reflect.construct(Intl.Locale, ['de'], theirs);
check('the other realm\'s Duration.prototype', Object.getPrototypeOf(duration), other.Temporal.Duration.prototype);
check('the other realm\'s Locale.prototype', Object.getPrototypeOf(locale), other.Intl.Locale.prototype);

// each realm keeps its own
check('two Temporal namespaces', Temporal === other.Temporal, false);
check('two Intl namespaces', Intl === other.Intl, false);
check('two toLocaleString methods', Number.prototype.toLocaleString === other.Number.prototype.toLocaleString, false);
check('this realm\'s toLocaleString formats', (1234.5).toLocaleString('en'), '1,234.5');
check('the other realm\'s toLocaleString formats', other.eval('(1234.5).toLocaleString("en")'), '1,234.5');
console.log(bad === 0 ? 'ok' : 'failed: ' + bad);
