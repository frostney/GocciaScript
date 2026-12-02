// Top-level code that throws during module evaluation. GocciaTestRunner does
// not collect files in helpers/, so only the importing test evaluates it. The
// throw crosses the dynamic-import boundary as the engine's bytecode-throw
// exception.
class Boom extends Error {
  constructor(message) {
    super(message);
    this.name = "Boom";
  }
}

// Expose the exact instance so the importing test can assert the rejection
// preserves its identity by reference, not merely its name and message.
const boom = new Boom("boom");
globalThis.__gocciaTopLevelThrowValue = boom;
throw boom;

export const unreached = true;
