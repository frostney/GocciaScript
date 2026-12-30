// A language for prices: JavaScript's syntax, with a meaning of our own.
// What evaluate() has no case for is not part of the language.
import { parse } from "goccia:ast";
import { calculate } from "./money.ts";

export const run = (rule: string, given) => {
  const { root, source } = parse(rule, { expressions: true });
  const names = new Map(Object.entries(given));
  const textOf = (node) => source.slice(node.start, node.end);

  const fail = (node, reason: string) => {
    const { line, column } = node.loc.start;
    throw new Error(`line ${line}, column ${column}: ${reason}`);
  };

  const evaluate = (node) => {
    switch (node.kind) {
      case "NumericLiteral":
        return Number(textOf(node).replaceAll("_", ""));
      case "ParenthesizedExpression":
      case "ExpressionStatement":
        return evaluate(node.children[0]);
      case "Identifier":
        if (!names.has(textOf(node))) fail(node, `there is no ${textOf(node)}`);
        return names.get(textOf(node));
      case "BinaryExpression": {
        const [left, right] = node.children.map(evaluate);
        try {
          return calculate(left, node.operator, right);
        } catch (error) {
          return fail(node, error.message);
        }
      }
      case "ConditionalExpression": {
        const [test, yes, no] = node.children;
        return evaluate(test) ? evaluate(yes) : evaluate(no);
      }
      case "VariableDeclaration": {
        const name = textOf(node).match(/^const (\w+) =/)?.[1];
        if (!name || node.children.length > 1) fail(node, "write: const name = value;");
        names.set(name, evaluate(node.children[0]));
        return undefined;
      }
      default:
        return fail(node, `${node.kind} is not part of this language`);
    }
  };

  return root.children.map(evaluate).at(-1);
};
