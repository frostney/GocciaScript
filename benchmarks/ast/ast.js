/*---
description: goccia:ast parse of a TypeScript module and a TSX component, with and without tokens
---*/

import { bench, group } from "goccia:microbench";
import { parse } from "goccia:ast";

const MODULE_SOURCE = Array.from({ length: 20 }, (_, i) => [
  `// entry ${i}`,
  `export const item${i} = { id: ${i}, name: "item-${i}", tags: ["a", "b"] };`,
  `export const total${i} = (values: number[]): number => {`,
  `  let sum = 0;`,
  `  for (const value of values) sum += value * ${i};`,
  `  return sum;`,
  `};`,
].join("\n")).join("\n");

const COMPONENT_SOURCE = Array.from({ length: 10 }, (_, i) => [
  `export const Row${i} = ({ label, items }: { label: string; items: string[] }) => (`,
  `  <section id="row-${i}" /* why */ className={label}>`,
  `    {/* header */}`,
  `    <h2>{label}</h2>`,
  `    <ul>{items.map((item) => <li key={item}>{item}</li>)}</ul>`,
  `  </section>`,
  `);`,
].join("\n")).join("\n");

group("goccia:ast parse", () => {
  bench("parse a TypeScript module", () => {
    parse(MODULE_SOURCE, { fileName: "module.ts" });
  });

  bench("parse a TypeScript module with tokens", () => {
    parse(MODULE_SOURCE, { fileName: "module.ts", tokens: true });
  });

  bench("parse a TSX component", () => {
    parse(COMPONENT_SOURCE, { fileName: "row.tsx", jsx: true });
  });

  bench("parse a TSX component with tokens", () => {
    parse(COMPONENT_SOURCE, { fileName: "row.tsx", jsx: true, tokens: true });
  });
});
