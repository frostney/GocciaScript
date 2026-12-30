/** The functions a program gives a script, on the thread that called `run`. */

import type { HostFunction, Limits } from "./types";
import {
  createValueReader,
  encodeValue,
  fromBytes,
  stringForm,
  toBytes,
} from "./value-copy";

const IDENTIFIER = /^[\p{ID_Start}$_][\p{ID_Continue}$\u200c\u200d]*$/u;
/** The words a module, which is strict code, cannot have as a name. */
const RESERVED = new Set(
  "arguments await break case catch class const continue debugger default delete do else enum eval export extends false finally for function if implements import in instanceof interface let new null package private protected public return static super switch this throw true try typeof var void while with yield".split(
    " ",
  ),
);
/** What the engine takes for a module that is no file. */
const SPECIFIER = /^[a-z][a-z\d+.-]*:./i;

/** The functions of `options`, in the order of their numbers, and the device's
 *  answer that names them (`h` in `Goccia.CLI.HostDevice.pas`). */
export function hostFunctionsOf({ functions = {}, modules = {} }: Limits): {
  functions: HostFunction[];
  names: string;
} {
  const list: HostFunction[] = [];
  let names = "";
  const add = (
    option: string,
    module: string,
    name: string,
    value: unknown,
  ) => {
    if (typeof value !== "function")
      throw new TypeError(
        `${option}: ${JSON.stringify(name)} is not a function`,
      );
    list.push(value as HostFunction);
    names += stringForm(module) + stringForm(name);
  };
  for (const [name, value] of Object.entries(functions)) {
    if (!IDENTIFIER.test(name) || RESERVED.has(name))
      throw new TypeError(
        `functions: ${JSON.stringify(name)} is not a name a script can use; a module can export it`,
      );
    add("functions", "", name, value);
  }
  for (const [specifier, exported] of Object.entries(modules)) {
    if (!SPECIFIER.test(specifier))
      throw new TypeError(
        `modules: ${JSON.stringify(specifier)} is not a specifier with a scheme, such as "app:files"`,
      );
    const entries = Object.entries(exported);
    if (entries.length === 0)
      throw new TypeError(
        `modules: ${JSON.stringify(specifier)} has no functions`,
      );
    for (const [name, value] of entries)
      add(`modules: ${JSON.stringify(specifier)}`, specifier, name, value);
  }
  return { functions: list, names };
}

const isThenable = (value: unknown): value is PromiseLike<unknown> =>
  (typeof value === "object" || typeof value === "function") &&
  value !== null &&
  typeof (value as { then?: unknown }).then === "function";

const errorForm = (error: unknown) => `x${encodeValue(error, 10_000)}`;
const TOO_MUCH = errorForm(
  new RangeError(
    "the results the script has not taken yet hold its memory limit",
  ),
);

/** What a script gets for `error`, which can refuse to be described. */
function thrown(error: unknown, most: number): string {
  try {
    return `x${encodeValue(error, most)}`;
  } catch (refusal) {
    try {
      return errorForm(refusal);
    } catch {
      return errorForm(new Error("the error cannot be passed to a script"));
    }
  }
}

function returned(value: unknown, most: number): string {
  try {
    return `r${encodeValue(value, most)}`;
  } catch (refusal) {
    return thrown(refusal, most);
  }
}

/** Calls the functions of one run as its worker asks. */
export function createHostCaller(functions: readonly HostFunction[]) {
  /** The lengths of the outcomes the script has not taken: its promises can
   *  settle while it is busy. */
  const untaken = new Map<number, number>();
  let held = 0;

  /** `request` is the device's (`c`), and `answer` gets its answer and, for a
   *  promise, what became of it. `id` is the question's. */
  const call = (
    id: number,
    request: Uint8Array,
    answer: (bytes: Uint8Array) => void,
  ): void => {
    let most = 0;
    const settle = (outcome: string) => {
      const kept = held + outcome.length > most + 1 ? TOO_MUCH : outcome;
      untaken.set(id, kept.length);
      held += kept.length;
      answer(toBytes(`${kept[0]}${id}:${kept.slice(1)}`));
    };
    let outcome: string;
    try {
      const reader = createValueReader(fromBytes(request));
      reader.take(1);
      const number = reader.count();
      reader.count(); // the run's time, which its worker looks after
      most = reader.count() || Number.POSITIVE_INFINITY;
      const call = functions[number];
      const result = call(...(reader.value() as unknown[]));
      if (isThenable(result)) {
        Promise.resolve(result).then(
          (value) => settle(returned(value, most)),
          (error) => settle(thrown(error, most)),
        );
        outcome = `p${id}:`;
      } else {
        outcome = returned(result, most);
      }
    } catch (error) {
      outcome = thrown(error, most);
    }
    answer(toBytes(outcome));
  };

  /** The script took what became of that question's promise. */
  const taken = (id: number): void => {
    held -= untaken.get(id) ?? 0;
    untaken.delete(id);
  };
  return { call, taken };
}
