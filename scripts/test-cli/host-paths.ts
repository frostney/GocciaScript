/**
 * Shared by the checks of paths the host would receive as another name:
 * FFI.open in test-cli-permissions.ts and config extends, confined output,
 * and sandbox paths in test-cli-config.ts.
 */

/** A child process's locale. LC_ALL decides it over LC_CTYPE and LANG. */
export const ASCII_LOCALE = { LC_ALL: "C" };
export const LATIN1_LOCALE = { LC_ALL: "en_US.ISO-8859-1" };
export const LATIN9_LOCALE = { LC_ALL: "en_US.ISO-8859-15" };
export const UTF8_LOCALE = { LC_ALL: "en_US.UTF-8" };

/** The reason a refusal gives after the path, as Goccia.FileUtils' HostPathRefusal and HostPathCodePageRefusal word it. */
export const MALFORMED_PATH = "(the path has an embedded NUL or an unpaired surrogate)";
