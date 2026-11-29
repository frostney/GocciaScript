import {
  addErrorsBeforeInit,
  addLate,
  countErrors,
  errorsBeforeInit,
  readLate,
  topLevelErrorsBeforeInit,
} from "./hot-import-reads-cycle-b.js";

// This module's body is running, but `late`'s declaration has not: the reads
// through cycle-b are still in its temporal dead zone.
export const errorsInOwnBody = countErrors(readLate);
export const addErrorsInOwnBody = countErrors(addLate);
export const late = 7;
export { addErrorsBeforeInit, addLate, errorsBeforeInit, readLate, topLevelErrorsBeforeInit };
