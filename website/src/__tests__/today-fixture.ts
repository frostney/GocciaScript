import { afterAll, beforeAll, setSystemTime } from "bun:test";

/** Runs a file's tests on 24 December 2026: the pages name the year of a day in
 *  another one. */
export function onTheDayOfTheFixtures() {
  beforeAll(() => {
    setSystemTime(new Date("2026-12-24T08:00:00Z"));
  });
  afterAll(() => {
    setSystemTime();
  });
}
