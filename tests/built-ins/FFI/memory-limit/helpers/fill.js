const thousand = Array.from({ length: 1000 }, (_, i) => i);

/** Calls make(0), make(1), ... up to thousands * 1000 times. */
export const times = (thousands, make) => {
  for (const i of thousand.slice(0, thousands)) for (const k of thousand) make(1000 * i + k);
};

/** Does the same until make throws, with some of the memory limit held back meanwhile; what it threw, or null. */
export const refusalOf = (thousands, make) => {
  const room = [new ArrayBuffer(4 * 1024 * 1024)];
  try {
    times(thousands, make);
    return null;
  } catch (error) {
    return error;
  } finally {
    // the test goes on in this room
    room.length = 0;
  }
};
