// Each connection: how many milliseconds a packet takes, and how many packets never arrive.
export const CONNECTIONS = {
  fibre: { fastest: 5, slowest: 20, lost: 0 },
  "4G": { fastest: 40, slowest: 900, lost: 0.01 },
  train: { fastest: 80, slowest: 4000, lost: 0.1 },
};

// The same seed gives the same numbers, and so the same delays and the same lost packets.
export const randomFrom = (seed: number) => {
  let state = seed * 7919;
  return () => {
    state = (state * 48271) % 2147483647;
    return state / 2147483647;
  };
};
