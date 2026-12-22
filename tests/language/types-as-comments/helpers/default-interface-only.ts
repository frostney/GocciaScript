// What this module exports is `sides` alone: the interface is a type, so the
// module has no default export.
export const sides = 3;

export default interface Shape {
  sides: number;
}
