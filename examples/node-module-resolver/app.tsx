import { createRequire } from "./require.ts";

// What React expects of the program around it. There is no more of Node here.
globalThis.process = { env: { NODE_ENV: "production" } };
globalThis.MessageChannel = class {
  port1 = {};
  port2 = { postMessage: () => queueMicrotask(() => this.port1.onmessage()) };
};

const require = createRequire("");
const { createElement, useMemo } = require("react");
const { renderToStaticMarkup } = require("react-dom/server");

const Receipt = ({ items }) => {
  const total = useMemo(() => items.reduce((sum, { price }) => sum + price, 0), [items]);
  return (
    <ul className="receipt">
      {items.map(({ name, price }) => <li key={name}>{name}: €{price}</li>)}
      <li>Total: €{total}</li>
    </ul>
  );
};

const items = [{ name: "Espresso", price: 3 }, { name: "Cornetto", price: 2 }];
console.log(renderToStaticMarkup(<Receipt items={items} />));
