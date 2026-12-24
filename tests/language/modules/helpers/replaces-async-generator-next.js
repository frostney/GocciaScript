const prototype = Object.getPrototypeOf({ async *g() {} }.g).prototype;
const { next } = prototype;

export const calls = [];
prototype.next = {
  next(...args) {
    calls.push("the script's next");
    return next.apply(this, args);
  },
}.next;

export const restore = () => {
  prototype.next = next;
};
