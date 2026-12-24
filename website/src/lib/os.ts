export type OsKey = "macos" | "linux" | "windows";

/** The systems that differ in their commands. */
export type System = "unix" | "windows";

/** Of an `OsKey`, or of a `System` itself. */
export const systemOf = (os: string): System =>
  os === "windows" ? "windows" : "unix";

/** Best-guess `OsKey` from a navigator user-agent string. Falls back
 *  to `"macos"` when the UA can't be classified — most likely on
 *  embedded WebViews where the user is heading to a desktop machine
 *  next anyway. */
export function detectOs(ua: string): OsKey {
  const s = ua.toLowerCase();
  if (s.includes("windows")) return "windows";
  if (s.includes("mac") || s.includes("iphone") || s.includes("ipad")) {
    return "macos";
  }
  if (
    s.includes("linux") ||
    s.includes("android") ||
    s.includes("x11") ||
    s.includes("freebsd") ||
    s.includes("openbsd")
  ) {
    return "linux";
  }
  return "macos";
}
