// Must not parse: past eight enclosing keys, `[a in` starts a mapped type,
// which takes no `<` without its `>`.
let value: ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in ({ [K in (({ [a in b < c]: z }) => number) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number }) | keyof T]: number });
