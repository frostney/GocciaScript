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
// #2609: there is no File interface.
// #2610: structuredClone refuses a Blob.
// #2642: Headers combines repeated names when it stores them, and iterates a
//   snapshot through a generator.
// #2643: Headers has no guard.
// #2644: a Response made by script reports type "basic", and its constructor
//   accepts any statusText.
// #2645: fetch() refuses data: URLs.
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
    "MessagePort": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
    "ImageBitmap": { leftOut: "needs OffscreenCanvas, as GocciaScript has no canvas" },
    "OffscreenCanvas": { leftOut: "needs OffscreenCanvas, as GocciaScript has no canvas" },
    "A detached platform object cannot be transferred": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
    "An object whose interface is deleted from the global object must still be received": { leftOut: "needs MessageChannel, which GocciaScript does not ship (#1562)" },
    "A subclass instance will be received as its closest transferable superclass": { leftOut: "needs ReadableStream, which GocciaScript does not ship (#1562)" },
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
  "fetch/api/basic/historical.any.js": {
    "'type' getter should not exist on Request objects": { leftOut: "constructs a Request, which GocciaScript does not ship" },
  },
  "fetch/api/basic/scheme-data.any.js": {
    "Fetching data:,response%27s%20body is OK": { issue: 2645 },
    "Fetching data:,response%27s%20body is OK (same-origin)": { issue: 2645 },
    "Fetching data:,response%27s%20body is OK (cors)": { issue: 2645 },
    "Fetching data:text/plain;base64,cmVzcG9uc2UncyBib[...] is OK": { issue: 2645 },
    "Fetching data:image/png;base64,cmVzcG9uc2UncyBib2[...] is OK": { issue: 2645 },
    "Fetching [POST] data:,response%27s%20body is OK": { issue: 2645 },
    "Fetching [HEAD] data:,response%27s%20body is OK": { issue: 2645 },
  },
  "fetch/api/basic/stream-safe-creation.any.js": {
    "throwing Object.prototype.start accessor should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "Object.prototype.start accessor returning invalid value should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "throwing Object.prototype.type accessor should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "Object.prototype.type accessor returning invalid value should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "throwing Object.prototype.size accessor should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "Object.prototype.size accessor returning invalid value should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "throwing Object.prototype.highWaterMark accessor should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "Object.prototype.highWaterMark accessor returning invalid value should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "Object.prototype.start function which errors the stream should not affect stream creation by 'fetch'": { leftOut: "fetches the test's own location, which wptserve serves" },
    "throwing Object.prototype.start accessor should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.start accessor returning invalid value should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.type accessor should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.type accessor returning invalid value should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.size accessor should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.size accessor returning invalid value should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.highWaterMark accessor should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.highWaterMark accessor returning invalid value should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.start function which errors the stream should not affect stream creation by 'request'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.start accessor should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.start accessor returning invalid value should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.type accessor should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.type accessor returning invalid value should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.size accessor should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.size accessor returning invalid value should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.highWaterMark accessor should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.highWaterMark accessor returning invalid value should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.start function which errors the stream should not affect stream creation by 'consumeEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.start accessor should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.start accessor returning invalid value should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.type accessor should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.type accessor returning invalid value should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.size accessor should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.size accessor returning invalid value should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "throwing Object.prototype.highWaterMark accessor should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.highWaterMark accessor returning invalid value should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Object.prototype.start function which errors the stream should not affect stream creation by 'consumeNonEmptyRequest'": { leftOut: "constructs a Request, which GocciaScript does not ship" },
  },
  "fetch/api/basic/text-utf8.any.js": {
    "UTF-8 with BOM with Request.text()": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-8 with BOM with fetched data (UTF-8 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-8 with BOM with fetched data (UTF-16 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-8 with BOM (Request object)": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-8 without BOM with Request.text()": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-8 without BOM with fetched data (UTF-8 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-8 without BOM with fetched data (UTF-16 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-8 without BOM (Request object)": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-16BE with BOM decoded as UTF-8 with Request.text()": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-16BE with BOM decoded as UTF-8 with fetched data (UTF-8 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-16BE with BOM decoded as UTF-8 with fetched data (UTF-16 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-16BE with BOM decoded as UTF-8 (Request object)": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-16LE with BOM decoded as UTF-8 with Request.text()": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-16LE with BOM decoded as UTF-8 with fetched data (UTF-8 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-16LE with BOM decoded as UTF-8 with fetched data (UTF-16 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-16LE with BOM decoded as UTF-8 (Request object)": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-16 without BOM decoded as UTF-8 with Request.text()": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "UTF-16 without BOM decoded as UTF-8 with fetched data (UTF-8 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-16 without BOM decoded as UTF-8 with fetched data (UTF-16 charset)": { leftOut: "fetches from wptserve by a relative URL" },
    "UTF-16 without BOM decoded as UTF-8 (Request object)": { leftOut: "constructs a Request, which GocciaScript does not ship" },
  },
  "fetch/api/headers/header-forbidden-compression-dictionary.tentative.any.js": {
    "Available-Dictionary is a forbidden request header name": { leftOut: "constructs a Request, which GocciaScript does not ship" },
    "Dictionary-ID is a forbidden request header name": { leftOut: "constructs a Request, which GocciaScript does not ship" },
  },
  "fetch/api/headers/header-setcookie.any.js": {
    "Headers iterator does not combine set-cookie headers": { issue: 2642 },
    "Headers iterator does not combine set-cookie & set-cookie2 headers": { issue: 2642 },
    "Headers iterator preserves set-cookie ordering": { issue: 2642 },
    "Headers iterator preserves per header ordering, but sorts keys alphabetically": { issue: 2642 },
    "Headers iterator preserves per header ordering, but sorts keys alphabetically (and ignores value ordering)": { issue: 2642 },
    "Headers iterator is correctly updated with set-cookie changes": { issue: 2642 },
    "Headers iterator is correctly updated with set-cookie changes #2": { issue: 2642 },
    "Headers.prototype.append works for set-cookie": { issue: 2642 },
    "Headers.prototype.getSetCookie with multiple headers": { issue: 2642 },
    "Headers.prototype.getSetCookie with two equal headers": { issue: 2642 },
    "Headers.prototype.getSetCookie preserves header ordering": { issue: 2642 },
    "Adding Set-Cookie headers normalizes their value": { issue: 2642 },
    "Set-Cookie is a forbidden response header": { issue: 2643 },
  },
  "fetch/api/headers/headers-basic.any.js": {
    "Create headers with existing headers with custom iterator": { issue: 2642 },
    "Check keys method": { issue: 2642 },
    "Check values method": { issue: 2642 },
    "Check entries method": { issue: 2642 },
    "Iteration skips elements removed while iterating": { issue: 2642 },
    "Removing elements already iterated over causes an element to be skipped during iteration": { issue: 2642 },
    "Appending a value pair during iteration causes it to be reached during iteration": { issue: 2642 },
    "Prepending a value pair before the current element position causes it to be skipped during iteration and adds the current element a second time": { issue: 2642 },
  },
  "fetch/api/response/json.any.js": {
    "Ensure the correct JSON parser is used": { issue: 2645 },
    "Ensure UTF-16 results in an error": { leftOut: "fetches from wptserve by a relative URL" },
  },
  "fetch/api/response/response-clone.any.js": {
    "Check Response's clone with default values, without body": { issue: 2644 },
    "Check original response's body after cloning": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check cloned response's body": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Cloned responses should provide the same data": { leftOut: "fetches from wptserve by a relative URL" },
    "Cancelling stream should not affect cloned one": { leftOut: "fetches from wptserve by a relative URL" },
    "Check response clone use structureClone for teed ReadableStreams (Int8Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Int16Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Int32Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (ArrayBufferchunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Uint8Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Uint8ClampedArraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Uint16Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Uint32Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (BigInt64Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (BigUint64Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Float16Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Float32Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (Float64Arraychunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Check response clone use structureClone for teed ReadableStreams (DataViewchunk)": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
  },
  "fetch/api/response/response-error.any.js": {
    "Throws TypeError when responseInit's statusText is \n": { issue: 2644 },
    "Throws TypeError when responseInit's statusText is \u0100": { issue: 2644 },
  },
  "fetch/api/response/response-init-001.any.js": {
    "Check default value for type attribute": { issue: 2644 },
  },
  "fetch/api/response/response-init-contenttype.any.js": {
    "Default Content-Type for Response with FormData body": { leftOut: "needs FormData, which GocciaScript does not ship" },
    "Default Content-Type for Response with ReadableStream body": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
    "Can override Content-Type for Response with FormData body": { leftOut: "needs FormData, which GocciaScript does not ship" },
    "Can override Content-Type for Response with ReadableStream body": { leftOut: "reads the body as a ReadableStream, which GocciaScript does not ship (#1562)" },
  },
  "fetch/api/response/response-static-error.any.js": {
    "the 'guard' of the Headers instance should be immutable": { issue: 2643 },
  },
  "fetch/api/response/response-static-json.any.js": {
    "Check response returned by static json() with init undefined": { issue: 2644 },
    "Check response returned by static json() with init {\"status\":400}": { issue: 2644 },
    "Check response returned by static json() with init {\"statusText\":\"foo\"}": { issue: 2644 },
    "Check response returned by static json() with init {\"headers\":{}}": { issue: 2644 },
    "Check response returned by static json() with init {\"headers\":{\"content-type\":\"foo/bar\"}}": { issue: 2644 },
    "Check response returned by static json() with init {\"headers\":{\"x-foo\":\"bar\"}}": { issue: 2644 },
  },
  "fetch/api/response/response-static-redirect.any.js": {
    "Check default redirect response": { issue: 2644 },
    "Check response returned by static method redirect(), status = 301": { issue: 2644 },
    "Check response returned by static method redirect(), status = 302": { issue: 2644 },
    "Check response returned by static method redirect(), status = 303": { issue: 2644 },
    "Check response returned by static method redirect(), status = 307": { issue: 2644 },
    "Check response returned by static method redirect(), status = 308": { issue: 2644 },
  },
};
