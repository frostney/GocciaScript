// Must not parse: `>` has no right operand.
let handler: ({ [a in b >]: z }) => number;
