// Dates as the site writes them, in UTC. Spelled out here so that the server
// and every browser print the same text, whatever their Intl data.
const MONTHS = [
  "January",
  "February",
  "March",
  "April",
  "May",
  "June",
  "July",
  "August",
  "September",
  "October",
  "November",
  "December",
];

export const DAY_MS = 86_400_000;

/** "2026-12-21". */
export const isoDay = (at: string | number) =>
  new Date(at).toISOString().slice(0, 10);

/** "21 December". */
export function dayAndMonth(at: string | number): string {
  const date = new Date(at);
  return `${date.getUTCDate()} ${MONTHS[date.getUTCMonth()]}`;
}

/** "21 December", with its year if that is not the year of `now`. */
export function dayIn(
  at: string | number,
  now: string | number = Date.now(),
): string {
  const year = new Date(at).getUTCFullYear();
  return year === new Date(now).getUTCFullYear()
    ? dayAndMonth(at)
    : `${dayAndMonth(at)} ${year}`;
}

/** "21 Dec". */
export function shortDay(at: string | number): string {
  const date = new Date(at);
  return `${date.getUTCDate()} ${MONTHS[date.getUTCMonth()].slice(0, 3)}`;
}

/** "21 December, 14:05 UTC", with the year if it is not this one. */
export function dayAndTime(at: string | number): string {
  return `${dayIn(at)}, ${new Date(at).toISOString().slice(11, 16)} UTC`;
}

/** "20 to 23 December", or "29 November to 2 December". */
export function daysFromTo(from: string | number, to: string | number): string {
  const [first, last] = [dayAndMonth(from), dayAndMonth(to)];
  if (first === last) return last;
  const [day, month] = first.split(" ");
  return `${last.endsWith(` ${month}`) ? day : first} to ${last}`;
}
