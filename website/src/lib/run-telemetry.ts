import {
  DEFAULT_EXECUTION_MODE,
  type ExecutionMode,
} from "@/lib/vendor-manifest";

/** The run settings every playground run event carries, server and browser
 *  alike: the requested mode (or the default), the compatibility flags, the
 *  version that ran, and the source's UTF-8 size when known. */
export function runtimeTelemetryProperties(
  request: { mode?: ExecutionMode },
  asi: boolean,
  compatVar: boolean,
  compatFunction: boolean,
  resolvedVersion: string,
  codeBytes?: number,
): Record<string, unknown> {
  return {
    mode: request.mode ?? DEFAULT_EXECUTION_MODE,
    asi,
    compatVar,
    compatFunction,
    version: resolvedVersion,
    ...(codeBytes === undefined ? {} : { codeBytes }),
  };
}
