// Stands in for web-platform-tests' common/sab.js in the generated suites.
//
// WPT's createBuffer makes a SharedArrayBuffer through
// WebAssembly.Memory({ shared: true }), because browsers expose the
// SharedArrayBuffer constructor only to cross-origin isolated pages.
// GocciaScript has no WebAssembly JavaScript API and always exposes the
// constructor, so this createBuffer calls it; it is otherwise the same.
const createBuffer = (() => {
  return (type, length, opts) => {
    if (type === "ArrayBuffer") {
      return new ArrayBuffer(length, opts);
    } else if (type === "SharedArrayBuffer") {
      return new SharedArrayBuffer(length, opts);
    } else {
      throw new Error("type has to be ArrayBuffer or SharedArrayBuffer");
    }
  };
})();
