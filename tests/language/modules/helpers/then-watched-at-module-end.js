export const seen = [];

Object.defineProperty(Object.prototype, "then", {
  configurable: true,
  get() {
    if (Object.hasOwn(this, "done")) seen.push(this.value);
    return undefined;
  },
});
await 0;
