import type { Answer } from "./worker-messages";

/** The answers a worker was sent and has not taken yet. A question can have
 *  two: that its function returned a promise, and what became of that. Its
 *  questions' ids go on from run to run, so a late answer is never another
 *  run's. */
export function createInbox() {
  const answers = new Map<number, Answer["bytes"][]>();
  let asked = 0;
  return {
    nextId: () => ++asked,
    put({ id, bytes }: Answer) {
      const waiting = answers.get(id);
      if (waiting) waiting.push(bytes);
      else answers.set(id, [bytes]);
    },
    /** The first one for `id`; `undefined` while there is none. */
    take(id: number): Answer["bytes"] | undefined {
      const waiting = answers.get(id);
      if (waiting?.length === 1) answers.delete(id);
      return waiting?.shift();
    },
    /** Forgets the answers nobody took. */
    clear: () => answers.clear(),
  };
}
