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

/** "21 December". */
export function dayAndMonth(at: string | number): string {
  const date = new Date(at);
  return `${date.getUTCDate()} ${MONTHS[date.getUTCMonth()]}`;
}

/** "21 Dec". */
export function shortDay(at: string | number): string {
  const date = new Date(at);
  return `${date.getUTCDate()} ${MONTHS[date.getUTCMonth()].slice(0, 3)}`;
}

/** "21 December, 14:05 UTC". */
export function dayAndTime(at: string | number): string {
  return `${dayAndMonth(at)}, ${new Date(at).toISOString().slice(11, 16)} UTC`;
}
