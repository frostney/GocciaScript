/*---
description: PromiseRejectionEvent construction and members, and dispatching one to a listener on the global object
---*/

import { bench, group } from "goccia:microbench";

const PROMISE = Promise.resolve();
const REASON = new TypeError("boom");
const INIT = { promise: PROMISE, reason: REASON, cancelable: true };
const EVENT = new PromiseRejectionEvent("unhandledrejection", INIT);

group("PromiseRejectionEvent", () => {
  bench("PromiseRejectionEvent with a promise", () => {
    new PromiseRejectionEvent("unhandledrejection", { promise: PROMISE });
  });

  bench("PromiseRejectionEvent with every member", () => {
    new PromiseRejectionEvent("unhandledrejection", INIT);
  });

  bench("read every member", () => {
    EVENT.promise;
    EVENT.reason;
  });

  // a listener on the global object that cancels the event, as one handling unhandled rejections would
  bench("dispatch to a cancelling global listener", ({ *setup() {
    const listener = (event) => {
      event.preventDefault();
    };
    globalThis.addEventListener("unhandledrejection", listener);
    try {
      yield () => {
        globalThis.dispatchEvent(new PromiseRejectionEvent("unhandledrejection", INIT));
      };
    } finally {
      globalThis.removeEventListener("unhandledrejection", listener);
    }
  } }).setup);
});
