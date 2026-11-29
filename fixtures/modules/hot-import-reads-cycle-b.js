// Evaluates before cycle-a's body, so cycle-a's `late` is uninitialized here
// (ES2026 16.2.1.7.3.1 InitializeEnvironment created it when the modules were
// linked): every read on these hot paths must throw a ReferenceError.
import { late } from "./hot-import-reads-cycle-a.js";

const range = Array.from({ length: 5000 }, (_, k) => k);

export const readLate = () => late;
export const addLate = (x) => late + x;

export const countErrors = (read) => {
  let errors = 0;
  for (const i of range) {
    try {
      read(i);
    } catch (e) {
      if (e instanceof ReferenceError) errors = errors + 1;
    }
  }
  return errors;
};

export const errorsBeforeInit = countErrors(readLate);
export const addErrorsBeforeInit = countErrors(addLate);

let topLevelErrors = 0;
for (const _ of range) {
  try {
    late;
  } catch (e) {
    if (e instanceof ReferenceError) topLevelErrors = topLevelErrors + 1;
  }
}
export const topLevelErrorsBeforeInit = topLevelErrors;
