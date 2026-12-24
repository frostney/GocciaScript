import { defineTool } from "eve/tools";
import { z } from "zod";

export default defineTool({
  description: "Runs a command in the sandbox with text on its standard input.",
  inputSchema: z.object({
    command: z.string(),
    text: z.string(),
    /** Kill it while more input could come, instead of ending the input. */
    kill: z.boolean(),
  }),
  async execute({ command, text, kill }, ctx) {
    const sandbox = await ctx.getSandbox();
    const child = await sandbox.spawn({ command, stdin: true });
    const stdin = child.stdin?.getWriter();
    await stdin?.write(new TextEncoder().encode(text));
    if (kill) await child.kill();
    else await stdin?.close();
    const { exitCode } = await child.wait();
    return { exitCode, stdout: await new Response(child.stdout).text() };
  },
});
