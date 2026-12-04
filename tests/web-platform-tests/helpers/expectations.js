// The subtests of the generated web-platform-tests suites that are expected
// not to pass, keyed by the suite's WPT path (with its variant, if it runs
// one) and then by the subtest's name as testharness.js names it:
//
// - { issue: <number> }: a known failure, tracked by that issue. Its runner
//   test fails once the subtest passes, so the entry goes with the fix.
// - { leftOut: "<reason>" }: a subtest that cannot run here, such as one that
//   needs a DOM, a server or an API GocciaScript does not ship. It is skipped.
//
// #2595: AbortSignal.timeout(0) is already aborted when it returns.
// #2596: the global object is not an EventTarget.
// #2599: GocciaTestRunner does not fire a setInterval started while a file
//   loads until the tests run.
// #2607: structuredClone ignores its transfer option.
// #2608: structuredClone drops an error's cause.
// #2609: there is no File interface.
// #2610: structuredClone refuses a Blob.
export default {
  "encoding/encodeInto.any.js": {
    "encodeInto() and a detached output buffer": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
  },
  "dom/abort/timeout.any.js": {
    "AbortSignal.timeout() returns a non-aborted signal": { issue: 2595 },
  },
  "dom/events/EventTarget-removeEventListener.any.js": {
    "removing a null event listener should succeed": { issue: 2596 },
  },
  "html/webappapis/atob/base64.any.js": {
    "atob() setup.": { leftOut: "its atob() subtests come from fetch/data-urls/resources/base64.json, which it fetches from wptserve by a relative URL" },
  },
  "html/webappapis/microtask-queuing/queue-microtask-exceptions.any.js": {
    "It rethrows exceptions": { issue: 2596 },
  },
  "html/webappapis/structured-clone/structured-clone.any.js": {
    "Object with non-configurable property": { leftOut: "passes even when the clone keeps the property non-configurable: after deleting it, the test checks for a property named \"prop\" rather than the one it deleted" },
    "Transferring a non-transferable platform object fails": { leftOut: "passes only because a Blob cannot be cloned at all (#2610), while the transfer list is ignored (#2607)" },
    "Error object": { issue: 2608 },
    "EvalError object": { issue: 2608 },
    "RangeError object": { issue: 2608 },
    "ReferenceError object": { issue: 2608 },
    "SyntaxError object": { issue: 2608 },
    "TypeError object": { issue: 2608 },
    "URIError object": { issue: 2608 },
    "Blob basic": { issue: 2610 },
    "Blob unpaired high surrogate (invalid utf-8)": { issue: 2610 },
    "Blob unpaired low surrogate (invalid utf-8)": { issue: 2610 },
    "Blob paired surrogates (invalid utf-8)": { issue: 2610 },
    "Blob empty": { issue: 2610 },
    "Blob NUL": { issue: 2610 },
    "Array Blob object, Blob basic": { issue: 2610 },
    "Array Blob object, Blob unpaired high surrogate (invalid utf-8)": { issue: 2610 },
    "Array Blob object, Blob unpaired low surrogate (invalid utf-8)": { issue: 2610 },
    "Array Blob object, Blob paired surrogates (invalid utf-8)": { issue: 2610 },
    "Array Blob object, Blob empty": { issue: 2610 },
    "Array Blob object, Blob NUL": { issue: 2610 },
    "Array Blob object, two Blobs": { issue: 2610 },
    "Object Blob object, Blob basic": { issue: 2610 },
    "Object Blob object, Blob unpaired high surrogate (invalid utf-8)": { issue: 2610 },
    "Object Blob object, Blob unpaired low surrogate (invalid utf-8)": { issue: 2610 },
    "Object Blob object, Blob paired surrogates (invalid utf-8)": { issue: 2610 },
    "Object Blob object, Blob empty": { issue: 2610 },
    "Object Blob object, Blob NUL": { issue: 2610 },
    "File basic": { issue: 2609 },
    "An object whose interface is deleted from the global must still deserialize": { issue: 2610 },
    "A subclass instance will deserialize as its closest serializable superclass": { issue: 2609 },
    "Growable SharedArrayBuffer": { leftOut: "compares the clone as an ArrayBuffer, which a SharedArrayBuffer is not; a browser passes only by refusing the clone outside cross-origin isolation" },
    "ArrayBuffer": { issue: 2607 },
    "MessagePort": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
    "ImageBitmap": { leftOut: "needs OffscreenCanvas, as GocciaScript has no canvas" },
    "OffscreenCanvas": { leftOut: "needs OffscreenCanvas, as GocciaScript has no canvas" },
    "A detached ArrayBuffer cannot be transferred": { issue: 2607 },
    "A detached platform object cannot be transferred": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
    "An object whose interface is deleted from the global object must still be received": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
    "A subclass instance will be received as its closest transferable superclass": { leftOut: "needs ReadableStream, which GocciaScript does not ship (#1562)" },
    "Resizable ArrayBuffer is transferable": { issue: 2607 },
    "Length-tracking TypedArray is transferable": { issue: 2607 },
    "Length-tracking DataView is transferable": { issue: 2607 },
  },
  "html/webappapis/timers/cleartimeout-clearinterval.any.js": {
    "Clear interval with clearTimeout": { leftOut: "passes even when clearTimeout does nothing: the interval it clears does not fire while the file loads (#2599), so the test's own timeout ends it first" },
  },
  "html/webappapis/timers/missing-timeout-setinterval.any.js": {
    "Calling setInterval with no interval should be the same as if called with 0 interval": { issue: 2599 },
    "Calling setInterval with undefined interval should be the same as if called with 0 interval": { issue: 2599 },
  },
  "html/webappapis/timers/setinterval-settimeout-clamping.any.js": {
    "setInterval(0) before setTimeout(0)": { issue: 2599 },
  },
};
