// InitBuiltins's ErrorType compared its unrooted Parent parameter against ErrorProto after NewProtoObject and
// MakeCtor allocated: when the first minor collection fell inside ErrorType, ErrorProto moved to old space while
// Parent kept its nursery address, so SetProto(Ctor, ErrorCtorV) was skipped and the NativeError constructor
// inherited Function.prototype instead of Error (RangeError at 16 KB, AggregateError at 17 KB, and a ShadowRealm's
// AggregateError at 32 KB; #2738). ErrProto_ToString also kept the coerced name string unrooted across message.toString().
// ShadowRealm is always enabled in build/engine/goccia script mode (under GocciaRunner pass --unsafe-shadowrealm and
// --compat-traditional-for-loop, which the for(;;) loop below needs there). Prints ok.
const nativeErrors = [TypeError, RangeError, SyntaxError, ReferenceError, EvalError, URIError, AggregateError];
for (const C of nativeErrors) {
  if (Object.getPrototypeOf(C) !== Error)
    throw new Error("main realm " + C.name + " [[Prototype]] is not Error");
  if (Object.getPrototypeOf(C.prototype) !== Error.prototype)
    throw new Error("main realm " + C.name + ".prototype [[Prototype]] is not Error.prototype");
}

for (let i = 0; i < 4; i++) {
  const realm = new ShadowRealm();
  const bad = realm.evaluate(`(() => {
    const ctors = [TypeError, RangeError, SyntaxError, ReferenceError, EvalError, URIError, AggregateError];
    const failures = [];
    for (const C of ctors) {
      if (Object.getPrototypeOf(C) !== Error) failures.push(C.name);
      if (Object.getPrototypeOf(C.prototype) !== Error.prototype) failures.push(C.name + ".prototype");
    }
    return failures.join(",");
  })()`);
  if (bad !== "") throw new Error("ShadowRealm " + i + " bad error prototypes: " + bad);
}

const errorLike = {
  name: {
    toString() {
      return "Custom" + "Name";
    },
  },
  message: {
    toString() {
      const junk = [];
      for (let i = 0; i < 500; i++) junk.push({ i, s: "x" + i });
      return "msg" + junk.length;
    },
  },
};
const rendered = Error.prototype.toString.call(errorLike);
if (rendered !== "CustomName: msg500") throw new Error("Error.prototype.toString returned " + rendered);

console.log("ok");
