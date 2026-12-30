globalThis.__gocciaAwaitUsingHead = "evaluated";

const events = [];
const resource = {
  async [Symbol.asyncDispose]() {
    events.push("disposed");
  },
};

for (await using held = resource; ; ) {
  events.push(held === resource ? "body" : "other");
  break;
}

export { events };
