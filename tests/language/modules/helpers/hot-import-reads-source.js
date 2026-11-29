export let counter = 0;
export const bump = () => {
  counter = counter + 1;
};

export const absPlusEpsilon = (x) => Math.abs(x) + Number.EPSILON;

export let step = (x) => x + 1;
export const replaceStep = (next) => {
  step = next;
};
