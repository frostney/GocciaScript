export const fixed = { tag: "fixed" };
export const answer = 42;
export let counter = 0;
export const bump = () => {
  counter = counter + 1;
};
export let named = () => "first";
export const replaceNamed = () => {
  named = () => "second";
};
export class Shape {
  static kind() {
    return "first";
  }
}
export const replaceShape = () => {
  Shape = class {
    static kind() {
      return "second";
    }
  };
};
export const { left, right } = { left: "L", right: "R" };
