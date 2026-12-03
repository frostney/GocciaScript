export type OutputLine = {
  kind: "meta" | "log" | "err" | "out" | "result";
  text: string;
};

export type Example = {
  id: string;
  label: string;
  desc: string;
  code: string;
  runner?: "execute" | "test";
  ext?: "js" | "ts" | "jsx" | "tsx";
};

export const EXAMPLES: Example[] = [
  {
    id: "blank",
    label: "Blank — start from scratch",
    desc: "An empty editor. Tab completes the suggested word.",
    code: `// Write your GocciaScript here.

`,
  },
  {
    id: "types",
    ext: "ts",
    label: "TC39 Type Annotations — types-as-comments semantics",
    desc: "The TC39 Type Annotations proposal lets supported annotations run directly with no runtime effect by default; GocciaScript's optional --strict-types extension adds runtime contracts.",
    code: `// Proposal-compatible default: annotations have no runtime effect.
// Runs directly — no transpilation step.

type Currency = "USD" | "EUR" | "GBP";

interface LineItem {
  sku: string;
  qty: number;
  unit: number;
}

const subtotal = (items: LineItem[]): number =>
  items.reduce((t, it) => t + it.qty * it.unit, 0);

const format = (amount: number, currency: Currency): string => {
  const symbols: Record<Currency, string> = {
    USD: "$", EUR: "€", GBP: "£",
  };
  return \`\${symbols[currency]}\${amount.toFixed(2)}\`;
};

const cart: LineItem[] = [
  { sku: "ESP-01", qty: 2, unit: 2.5 },
  { sku: "LAT-07", qty: 1, unit: 4.0 },
];

console.log("Items:", cart.length);
console.log("Total:", format(subtotal(cart), "EUR"));`,
  },
  {
    id: "enums",
    ext: "ts",
    label: "Enums — TC39 Stage-1 proposal",
    desc: "Enum declarations compile to frozen, null-prototype objects with Symbol.iterator entries and Symbol.toStringTag.",
    code: `// Enum declarations — TC39 Stage-1 proposal
enum OrderStatus {
  Pending = 0,
  Brewing = 1,
  Ready = 2,
  Delivered = 3,
}

enum PaymentMethod {
  Cash = "cash",
  Card = "card",
  Crypto = "crypto",
}

const describe = (status) => {
  switch (status) {
    case OrderStatus.Pending:   return "waiting on barista";
    case OrderStatus.Brewing:   return "in the portafilter";
    case OrderStatus.Ready:     return "ready for pickup";
    case OrderStatus.Delivered: return "enjoy!";
  }
};

console.log(OrderStatus.Brewing, "→", describe(OrderStatus.Brewing));
console.log("Entries:", [...OrderStatus]);
console.log("Paid with:", PaymentMethod.Card);
console.log("Frozen:", Object.isFrozen(OrderStatus));
console.log("Null prototype:", Object.getPrototypeOf(OrderStatus) === null);`,
  },
  {
    id: "generator-style",
    label: "Generators — method shorthand + yield",
    desc: "Generator methods, yield, yield*, and iterator helpers.",
    code: `// Generator method shorthand is default GocciaScript syntax.
const sequences = {
  *numbers(start, count, step = 1) {
    yield* Array.from({ length: count }, (_, i) => start + i * step);
  },

  *playlist() {
    yield "espresso";
    yield* ["latte", "cortado"];
  },
};

const evens = Iterator.from(sequences.numbers(2, 10, 2))
  .map((n) => n * n)
  .filter((n) => n % 3 !== 0)
  .take(5)
  .toArray();

console.log("First filtered squares:", evens);
const queue = [];
for (const drink of sequences.playlist()) {
  queue.push(drink);
}
console.log("Queue:", queue);

let sum = 0;
for (const n of sequences.numbers(1, 5)) {
  sum += n;
}
console.log("Range sum:", sum);`,
  },
  {
    id: "pattern-matching",
    label: "Pattern matching — match / is",
    desc: "TC39 proposal syntax for match clauses and is-pattern filters.",
    code: `// TC39 pattern matching proposal syntax.
const describe = (event) => match (event) {
  { type: "order", items: [const drink, const qty] }:
    \`order: \${qty} x \${drink}\`;
  { type: "error", reason: const reason }:
    \`error: \${reason}\`;
  { type: const type }:
    \`event: \${type}\`;
  default:
    "unknown event";
};

console.log(describe({ type: "order", items: ["espresso", 2] }));
console.log(describe({ type: "error", reason: "beans unavailable" }));
console.log(describe({ type: "tick" }));

const orders = [
  { total: 7,  customer: "Ada" },
  { total: 14, customer: "Lin" },
  { status: "draft" },
];

for (const order is { total: const total } if (total > 10) of orders) {
  console.log("Large order:", order.customer, total);
}`,
  },
  {
    id: "resources",
    label: "Resource management — using / await using",
    desc: "Explicit resource management (ES2027): 'using' and 'await using' bindings auto-dispose at block exit, in reverse declaration order. DisposableStack collects an unknown number of resources.",
    code: `// Explicit resource management — automatic cleanup at block exit.
class Grinder {
  constructor(label) {
    this.label = label;
    console.log(\`→ \${label}: warming up\`);
  }
  grind(beans) {
    return \`\${beans} grounds\`;
  }
  [Symbol.dispose]() {
    console.log(\`← \${this.label}: cleaned\`);
  }
}

class SteamWand {
  constructor() {
    console.log("→ wand: pressurized");
  }
  steam(milk) {
    return \`foamed \${milk}\`;
  }
  async [Symbol.asyncDispose]() {
    await Promise.resolve();
    console.log("← wand: purged");
  }
}

// Resources declared with 'using' / 'await using' auto-dispose
// when the surrounding { } block exits — in reverse declaration order.
{
  using grinder = new Grinder("grinder");
  await using wand = new SteamWand();

  const shot = grinder.grind("Arabica");
  const foam = wand.steam("oat");
  console.log(\`  ☕ \${shot} + \${foam}\`);
  // Block exit:
  //   1. await wand[Symbol.asyncDispose]()
  //   2. grinder[Symbol.dispose]()
}

// DisposableStack collects resources opened in a loop.
{
  using stack = new DisposableStack();
  for (const drink of ["espresso", "cortado"]) {
    stack.use(new Grinder(\`mill: \${drink}\`));
  }
  // 'stack' is itself bound with 'using', so it disposes
  // every enrolled resource (LIFO) when the block ends.
}`,
  },
  {
    id: "test-runner",
    label: "Test runner — describe / test / expect",
    desc: "GocciaTestRunner globals for suites, assertions, and runner output.",
    runner: "test",
    code: `// Runs with GocciaTestRunner, so describe/test/expect are available.
const menu = [
  { name: "espresso", price: 2.5 },
  { name: "latte", price: 4 },
  { name: "cortado", price: 3.5 },
];

const totalFor = (names) =>
  names
    .map((name) => menu.find((item) => item.name === name)?.price ?? 0)
    .reduce((sum, price) => sum + price, 0);

describe("coffee order helpers", () => {
  test("calculates an order total", () => {
    expect(totalFor(["espresso", "latte"])).toBe(6.5);
    expect(totalFor(["unknown"])).toBe(0);
  });

  test("filters orders with pattern matching", () => {
    const orders = [
      { customer: "Ada", total: 7 },
      { customer: "Lin", total: 14 },
      { status: "draft" },
    ];
    const large = [];

    for (const order is { total: const total } if (total > 10) of orders) {
      large.push(\`\${order.customer}:\${total}\`);
    }

    expect(large).toEqual(["Lin:14"]);
  });

  test("calculates a single item order", () => {
    expect(totalFor(["espresso"])).toBe(2.5);
  });
});`,
  },
  {
    id: "coffee",
    label: "CoffeeShop — private fields + class",
    desc: "Classes with hash-prefixed private fields, getters, and array methods — from the README.",
    code: `// CoffeeShop — class with private fields
class CoffeeShop {
  #name = "Goccia Coffee";
  #beans = ["Arabica", "Robusta", "Ethiopian"];
  #prices = { espresso: 2.5, latte: 4.0, cappuccino: 3.75 };

  getMenu() {
    return this.#beans.map((bean) => \`\${bean} blend\`);
  }

  calculateTotal(order) {
    return order.reduce((total, item) => total + (this.#prices[item] ?? 0), 0);
  }

  get name() {
    return this.#name;
  }
}

const shop = new CoffeeShop();
const order = ["espresso", "latte"];
const total = shop.calculateTotal(order);

console.log(\`Welcome to \${shop.name}!\`);
console.log(\`Your order total: $\${total.toFixed(2)}\`);
console.log("Menu:", shop.getMenu());`,
  },
  {
    id: "coffee-typed",
    ext: "ts",
    label: "CoffeeShop · typed — types, enums, private fields",
    desc: "The home-page example. Types-as-comments, enums, interfaces, private fields, getters, and generic Record types — all in one program.",
    code: `// Types-as-comments, enums, private fields — all stock GocciaScript.
type Currency = "USD" | "EUR" | "GBP";

enum DrinkSize {
  Small = "small",
  Medium = "medium",
  Large = "large",
}

interface MenuItem {
  name: string;
  basePrice: number;
}

class CoffeeShop {
  #name: string = "Goccia Coffee";
  #menu: MenuItem[] = [
    { name: "Espresso",   basePrice: 2.5 },
    { name: "Latte",      basePrice: 4.0 },
    { name: "Cappuccino", basePrice: 3.75 },
  ];

  total(items: string[], size: DrinkSize, currency: Currency): string {
    const multiplier =
      size === DrinkSize.Large ? 1.3 :
      size === DrinkSize.Medium ? 1.1 : 1.0;
    const subtotal = items.reduce((sum, item) => {
      const found = this.#menu.find((m) => m.name === item);
      return sum + (found ? found.basePrice * multiplier : 0);
    }, 0);
    const symbols: Record<Currency, string> = { USD: "$", EUR: "€", GBP: "£" };
    return \`\${symbols[currency]}\${subtotal.toFixed(2)}\`;
  }

  get name(): string { return this.#name; }
}

const shop = new CoffeeShop();
const total = shop.total(["Espresso", "Latte"], DrinkSize.Medium, "EUR");
console.log(\`Welcome to \${shop.name}!\`);
console.log(\`Your total: \${total}\`);`,
  },
  {
    id: "fetch",
    label: "Async / await — fetch + Promise",
    desc: "Top-level await, async arrow functions, and a sandboxed fetch (GET, HEAD, and POST; hosts granted with --allow-net).",
    code: `const fetchJoke = async () => {
  const res = await fetch("https://icanhazdadjoke.com/", {
    headers: { Accept: "application/json" },
  });
  const data = await res.json();
  return data.joke;
};

// Top-level await (ES2022+)
const joke = await fetchJoke();
console.log("Today's dad joke:");
console.log(joke);

// Promise.all fans out
const results = await Promise.all([
  Promise.resolve("espresso"),
  Promise.resolve("latte"),
  Promise.resolve("cortado"),
]);
console.log("Brew queue:", results);`,
  },
  {
    id: "temporal",
    label: "Temporal — date math without Date",
    desc: "Temporal API for unambiguous date/time arithmetic and calendar handling.",
    code: `// Today's instant in Rome
const now = Temporal.Now.zonedDateTimeISO("Europe/Rome");
console.log("Now in Rome:", now.toString());

// 90-day project schedule
const kickoff = Temporal.PlainDate.from("2026-05-01");
const milestones = [30, 60, 90].map((days) =>
  kickoff.add({ days }).toString(),
);

console.log("Kickoff:", kickoff.toString());
console.log("Milestones:", milestones);

// Duration between two dates
const delivery = Temporal.PlainDate.from("2026-07-30");
const span = kickoff.until(delivery, { largestUnit: "months" });
console.log("Time to ship:", span.toString());`,
  },
  {
    id: "data",
    label: "Structured data — TOML / YAML / CSV parsers",
    desc: "Parse structured data at runtime via goccia:toml, goccia:yaml, and goccia:csv modules (CLI projects can also import .json, .toml, .yaml, and .csv files directly).",
    code: `// Runtime parsers are import-only goccia: modules, not globals.
import * as TOML from "goccia:toml";
import * as YAML from "goccia:yaml";
import * as CSV from "goccia:csv";

const tomlSource = \`
[server]
host = "www.gocciascript.dev"
port = 8443

[features]
sandbox = true
temporal = true
\`;

const config = TOML.parse(tomlSource);
console.log("TOML host:", config.server.host);
console.log("TOML features:", Object.keys(config.features));

const yamlSource = \`
drink: cortado
ratios:
  espresso: 1
  milk: 1
\`;

const recipe = YAML.parse(yamlSource);
console.log("YAML recipe:", recipe);

const csv = "name,price\\nespresso,2.5\\nlatte,4.0";
const rows = CSV.parse(csv, { headers: true });
console.log("CSV rows:", rows);`,
  },
  {
    id: "binary",
    label: "TypedArrays — binary data",
    desc: "ArrayBuffer + TypedArrays for low-level binary work; all views share the same backing memory.",
    code: `// 16 bytes of backing storage
const buf = new ArrayBuffer(16);

// Two views over the same buffer
const u32 = new Uint32Array(buf);
const u8  = new Uint8Array(buf);

u32[0] = 0xdeadbeef;
u32[1] = 0xc0ffee42;

console.log("u32:", Array.from(u32).map((n) => "0x" + n.toString(16)));
console.log("u8 :", Array.from(u8));

// TextEncoder round-trip
const enc = new TextEncoder();
const bytes = enc.encode("Goccia ☕");
console.log("bytes:", bytes);
console.log("decoded:", new TextDecoder().decode(bytes));`,
  },
  {
    id: "decorators",
    label: "Decorators — class members",
    desc: "Stage-2.7 decorators using object-method shorthand wrappers.",
    code: `const log = (value, context) => {
  return ({
    [context.name](...args) {
      console.log(\`→ \${context.name}(\${args.join(", ")})\`);
      const result = value.apply(this, args);
      console.log(\`← \${result}\`);
      return result;
    },
  })[context.name];
};

const memoize = (value, context) => {
  const cache = new Map();
  return ({
    [context.name](arg) {
      if (cache.has(arg)) return cache.get(arg);
      const result = value.call(this, arg);
      cache.set(arg, result);
      return result;
    },
  })[context.name];
};

class Math2 {
  @log
  @memoize
  fib(n) {
    if (n < 2) return n;
    return this.fib(n - 1) + this.fib(n - 2);
  }
}

const m = new Math2();
console.log("fib(6) =", m.fib(6));`,
  },
  {
    id: "fibfizz",
    label: "FizzBuzz + fibonacci",
    desc: "Classic algorithms — Array methods, default generator method shorthand, and for...of (no traditional for loops).",
    code: `// FizzBuzz via map
const fizzbuzz = (n) =>
  Array.from({ length: n }, (_, i) => {
    const k = i + 1;
    if (k % 15 === 0) return "FizzBuzz";
    if (k % 3 === 0) return "Fizz";
    if (k % 5 === 0) return "Buzz";
    return String(k);
  });

console.log(fizzbuzz(15).join(" "));

// Fibonacci using default generator method shorthand (no --compat-function needed).
const fibonacci = {
  *take(limit) {
    let a = 0;
    let b = 1;
    for (const _ of Array(limit)) {
      yield a;
      [a, b] = [b, a + b];
    }
  },
};

const seq = [];
for (const n of fibonacci.take(10)) {
  seq.push(n);
}
console.log("First 10 fib:", seq);`,
  },
];

const DEFAULT_TOKENS = [
  "const",
  "let",
  "if",
  "else",
  "return",
  "class",
  "extends",
  "new",
  "this",
  "super",
  "import",
  "export",
  "from",
  "as",
  "async",
  "await",
  "for",
  "of",
  "using",
  "switch",
  "case",
  "default",
  "break",
  "continue",
  "try",
  "catch",
  "finally",
  "throw",
  "typeof",
  "instanceof",
  "yield",
  "yield*",
  "match",
  "when",
  "and",
  "or",
  "is",
  "enum",
  "type",
  "interface",
  "console",
  "Math",
  "JSON",
  "Object",
  "Array",
  "Number",
  "String",
  "RegExp",
  "Symbol",
  "Set",
  "Map",
  "WeakMap",
  "WeakSet",
  "Promise",
  "Temporal",
  "Iterator",
  "Proxy",
  "Reflect",
  "ArrayBuffer",
  "SharedArrayBuffer",
  "Uint8Array",
  "Uint8ClampedArray",
  "Int8Array",
  "Int16Array",
  "Uint16Array",
  "Int32Array",
  "Uint32Array",
  "Float32Array",
  "Float64Array",
  "fetch",
  "Headers",
  "Response",
  "URL",
  "URLSearchParams",
  "TextEncoder",
  "TextDecoder",
  "Blob",
  "AbortController",
  "AbortSignal",
  "EventTarget",
  "Event",
  "Error",
  "TypeError",
  "ReferenceError",
  "RangeError",
  "SyntaxError",
  "DOMException",
  "console.log",
  "console.error",
  "console.warn",
  "console.info",
  "console.debug",
  "console.table",
  "Math.PI",
  "Math.E",
  "Math.abs",
  "Math.floor",
  "Math.ceil",
  "Math.round",
  "Math.sqrt",
  "Math.pow",
  "Math.max",
  "Math.min",
  "Math.random",
  "Temporal.Now",
  "Temporal.PlainDate",
  "Temporal.PlainDateTime",
  "Temporal.PlainTime",
  "Temporal.ZonedDateTime",
  "Temporal.Duration",
  "Temporal.Instant",
  "JSON.parse",
  "JSON.stringify",
];

const TEST_TOKENS = [
  "describe",
  "describe.only",
  "describe.skip",
  "test",
  "test.only",
  "test.skip",
  "it",
  "it.only",
  "it.skip",
  "expect",
  "toBe",
  "toEqual",
  "toThrow",
];

const COMPAT_TOKENS = {
  var: ["var"],
  function: ["function", "function*"],
} as const;

export function buildAutocompleteTokens({
  runner,
  compatVar,
  compatFunction,
}: {
  runner: "execute" | "test";
  compatVar: boolean;
  compatFunction: boolean;
}) {
  return [
    ...DEFAULT_TOKENS,
    ...(runner === "test" ? TEST_TOKENS : []),
    ...(compatVar ? COMPAT_TOKENS.var : []),
    ...(compatFunction ? COMPAT_TOKENS.function : []),
  ];
}
