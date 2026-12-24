// Asymmetric matchers whose samples hold the matcher itself, directly or through other values (#3276).

// an arrayContaining matcher whose sample holds it; pass expect.not for the negated form
export const arrayHolding = (ns = expect) => {
  const sample = [];
  const m = ns.arrayContaining(sample);
  sample.push(m);
  return m;
};

// an objectContaining matcher whose sample holds it under the key self
export const objectHolding = (ns = expect) => {
  const sample = {};
  const m = ns.objectContaining(sample);
  sample.self = m;
  return m;
};

// m1 -> [m2] -> m2 -> [m1]: a cycle through two matchers
export const lengthTwo = () => {
  const s1 = [];
  const s2 = [];
  const m1 = expect.arrayContaining(s1);
  s1.push(expect.arrayContaining(s2));
  s2.push(m1);
  return m1;
};

// an arrayContaining matcher whose sample holds wrap(matcher): a cycle through what wrap builds
export const holdingThrough = (wrap) => {
  const sample = [];
  const m = expect.arrayContaining(sample);
  sample.push(wrap(m));
  return m;
};

// an arrayContaining matcher whose sample holds x and then the matcher
export const holdingWith = (x) => {
  const sample = [x];
  const m = expect.arrayContaining(sample);
  sample.push(m);
  return m;
};

// the expect.extend matcher of the given name, as an asymmetric matcher whose sample holds it
export const extendHolding = (name) => {
  const sample = [];
  const m = expect[name](sample);
  sample.push(m);
  return m;
};
