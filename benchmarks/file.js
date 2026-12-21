/*---
description: Blob and File construction and structuredClone benchmarks
---*/

import { bench, group } from "goccia:microbench";

const TEXT = "The quick brown fox jumps over the lazy dog. ".repeat(10);
const BYTES = new Uint8Array(4096).fill(7);
const BLOB = new Blob([TEXT, BYTES], { type: "text/plain" });
const FILE = new File([TEXT, BYTES], "fox.txt", { type: "text/plain", lastModified: 0 });

group("Blob and File creation", () => {
  bench("empty Blob", () => {
    new Blob();
  });

  bench("Blob from a string and bytes", () => {
    new Blob([TEXT, BYTES], { type: "text/plain" });
  });

  bench("File from a string and bytes", () => {
    new File([TEXT, BYTES], "fox.txt", { type: "text/plain", lastModified: 0 });
  });

  bench("File from a Blob", () => {
    new File([BLOB], "copy.txt");
  });

  bench("slice of a File", () => {
    FILE.slice(10, 400, "text/plain");
  });
});

group("Blob and File structuredClone", () => {
  bench("clone a Blob", () => {
    structuredClone(BLOB);
  });

  bench("clone a File", () => {
    structuredClone(FILE);
  });

  bench("clone an object holding a File twice", () => {
    structuredClone({ a: FILE, b: FILE });
  });
});
