// Shared fixtures for String.prototype search method tests that trigger
// garbage collection while converting the position argument.

export const createChurningPosition = (value) => {
  let lastAllocated = null;
  const position = {
    valueOf() {
      Goccia.gc();
      for (const i of Array.from({ length: 200 }, (_, k) => k)) {
        lastAllocated = { i, pad: [i, i + 1, i + 2] };
      }
      return value;
    },
  };
  return {
    position,
    lastIndex: () => lastAllocated.i,
  };
};

export const createCollectingPosition = (value) => {
  let sink = "";
  const position = {
    valueOf() {
      Goccia.gc();
      sink = "zzzzzzzz-" + 1;
      return value;
    },
  };
  return {
    position,
    lastSink: () => sink,
  };
};

export const createCoercedSearch = (prefix, suffix) => ({
  toString() {
    return prefix + suffix;
  },
});
