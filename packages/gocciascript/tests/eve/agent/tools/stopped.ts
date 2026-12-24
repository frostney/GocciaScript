import { defineTool } from "eve/tools";
import { z } from "zod";

export default defineTool({
  description: "Runs a command in the sandbox and stops it after a time.",
  inputSchema: z.object({ command: z.string(), ms: z.number() }),
  async execute({ command, ms }, ctx) {
    const sandbox = await ctx.getSandbox();
    const started = performance.now();
    const { exitCode } = await sandbox
      .run({ command, signal: AbortSignal.timeout(ms) })
      .then(null, () => ({ exitCode: -1 }));
    return { stopped: exitCode !== 0, ms: performance.now() - started };
  },
});
