interface Names {
  // prettier-ignore
  export
  default<T>(value: T): T;
}

export const names: Names = { export: 1, default: (value) => value };
