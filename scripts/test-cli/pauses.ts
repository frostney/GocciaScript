/**
 * Tells a program that is slow from a check that stood still (#4056). A check
 * that times a program by what its own process sees, such as the close of a
 * connection, sees it late when that process, or the whole machine, stops for
 * a while. On hosted Windows runners the process of test-cli-apps.ts stopped
 * for up to 849 ms while a second process on the machine ran on.
 */

const TICK_MS = 10;
/** A tick this late is a pause; Windows' timers are up to 16 ms late by themselves. */
const LATE_MS = 50;

/** Notes when this process stood still, from its construction to stop(). */
export class PauseWatch {
  private readonly pauses: { from: number; to: number }[] = [];
  private last: number;
  private readonly timer: ReturnType<typeof setInterval>;

  constructor(private readonly now: () => number = Date.now) {
    this.last = now();
    this.timer = setInterval(() => this.tick(), TICK_MS);
    this.timer.unref();
  }

  /** Called by the timer, and by between(), which may ask about a pause that has just ended before the timer runs again. */
  tick(): void {
    const now = this.now();
    const due = this.last + TICK_MS;
    if (now - due > LATE_MS) this.pauses.push({ from: due, to: now });
    this.last = now;
  }

  /** For how many ms between `from` and `to` (Date.now()) this process stood still. */
  between(from: number, to: number): number {
    this.tick();
    return this.pauses.reduce((sum, pause) => sum + Math.max(0, Math.min(to, pause.to) - Math.max(from, pause.from)), 0);
  }

  stop(): void {
    clearInterval(this.timer);
  }
}

/** One round of the aborted-fetch check, in ms after the aborts. */
export interface AbortRound {
  /** When the last aborted connection closed, as this process saw it; Infinity when it stayed open. */
  closed: number;
  /** When the request behind the aborted ones was answered. */
  answered: number;
  /** For how long this process stood still until `closed`. */
  paused: number;
}

/**
 * What a round shows: "held", the program kept a slot longer than `heldLimit`;
 * "passed", both limits were met; "late", the round shows neither. The time this
 * process stood still is taken off a late close only to tell "held" from
 * "late", never to pass a round.
 */
export function judgeAbortRound(round: AbortRound, heldLimit: number, answerLimit: number): "passed" | "held" | "late" {
  if (round.closed - round.paused > heldLimit) return "held";
  return round.closed <= heldLimit && round.answered < answerLimit ? "passed" : "late";
}
