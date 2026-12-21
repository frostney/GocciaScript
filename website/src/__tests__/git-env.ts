import { gitEnvironment } from "../../scripts/check-site-paths";

/** An empty git configuration. */
export const EMPTY_GIT_CONFIG = "/dev/null";

/** git's environment for the tests' git commands: no variable of a caller
 *  that names another repository, index or configuration (a git hook sets
 *  them), and no global or system configuration (a machine's may sign
 *  commits or refuse `file://`). */
export function gitEnv(extra: Record<string, string> = {}): NodeJS.ProcessEnv {
  return gitEnvironment({
    GIT_CONFIG_GLOBAL: EMPTY_GIT_CONFIG,
    GIT_CONFIG_NOSYSTEM: "1",
    ...extra,
  });
}
