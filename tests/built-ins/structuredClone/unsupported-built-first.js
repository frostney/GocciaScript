/*---
description: structuredClone refuses the web platform's objects whose set-up ran before the first clone of an object
features: [structuredClone, URL, TextEncoder, EventTarget, Blob, fetch]
---*/

// made before any clone: each object's class is defined by a deferred build (ADR 0269), which runs here, before
// structuredClone is first called
const made = [
  new URL("http://example.com/"),
  new URLSearchParams("a=1"),
  new TextEncoder(),
  new TextDecoder(),
  new Event("x"),
  new AbortController(),
  new AbortController().signal,
  new Headers(),
  new Response("x"),
];
const blob = new Blob(["ab"]);

const expectDataCloneError = (value) => {
  let error;
  try {
    structuredClone(value);
  } catch (e) {
    error = e;
  }
  expect(error instanceof DOMException).toBe(true);
  expect(error.name).toBe("DataCloneError");
};

test("an object made before the first clone is refused", () => {
  made.forEach(expectDataCloneError);
});

test("a Blob made before the first clone still clones", () => {
  expect(structuredClone(blob).size).toBe(2);
});
