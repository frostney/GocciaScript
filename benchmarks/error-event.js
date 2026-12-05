/*---
description: ErrorEvent construction and members, and reportError to the global error event
---*/

import { bench, group } from "goccia:microbench";

const ERROR = new TypeError("boom");
const INIT = { message: "m", filename: "file.js", lineno: 3, colno: 4, error: ERROR };
const EVENT = new ErrorEvent("error", INIT);

group("ErrorEvent", () => {
  bench("empty ErrorEvent", () => {
    new ErrorEvent("error");
  });

  bench("ErrorEvent with every member", () => {
    new ErrorEvent("error", INIT);
  });

  bench("read every member", () => {
    EVENT.message;
    EVENT.filename;
    EVENT.lineno;
    EVENT.colno;
    EVENT.error;
  });
});

group("reportError", () => {
  // a listener that cancels the event keeps each report handled, so the run goes on
  bench("report an Error to a cancelling listener", ({ *setup() {
    const listener = (event) => {
      event.preventDefault();
    };
    globalThis.addEventListener("error", listener);
    try {
      yield () => {
        reportError(ERROR);
      };
    } finally {
      globalThis.removeEventListener("error", listener);
    }
  } }).setup);
});
