// Finds what the checks miss: it breaks one operator at a time and runs the checks.
// A mutant that survives them is a check to add.
import fs from "fs";
import { runScript } from "goccia";
import { parse } from "goccia:ast";

const SWAPS = { ">=": ">", "<=": "<", "&&": "||", "||": "&&", "+": "-", "-": "+" };

const { root, source } = parse(fs.readFileSync("price.ts", "utf8"), {
  fileName: "price.ts",
  expressions: true,
});

const passes = (text: string): boolean =>
  runScript("/price.check.ts", {
    sandbox: true,
    copy: ["/price.check.ts", { path: "/price.ts", text }],
  }).ok;

if (!passes(source)) throw new Error("price.ts fails its checks before any change");

const nodesOf = (node) => [node, ...node.children.flatMap(nodesOf)];

const isSwappable = ({ operator, children }) => operator in SWAPS && children.length === 2;

for (const node of nodesOf(root).filter(isSwappable)) {
  const [left, right] = node.children;
  const swapped = SWAPS[node.operator];
  const broken = `${source.slice(0, left.end)} ${swapped} ${source.slice(right.start)}`;

  const change = `line ${node.loc.start.line}, ${node.operator} becomes ${swapped}`;
  console.log(`${passes(broken) ? "SURVIVED" : "killed  "}  ${change}`);
}
