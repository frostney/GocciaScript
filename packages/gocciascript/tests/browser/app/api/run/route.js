import { run } from "gocciascript";
import { goccia } from "gocciascript/just-bash";
import { Bash } from "just-bash";

export const dynamic = "force-dynamic";

/** The package in a server's bundle. */
export async function GET() {
  const { stdout, stderr } = await run(
    "console.log(new Intl.NumberFormat('de-DE').format(1234.5));",
  );
  const bash = new Bash({ customCommands: [goccia()] });
  const shell = await bash.exec("goccia -e 'console.log(1 + 1)'");
  return Response.json([stdout + stderr, shell.stdout + shell.stderr]);
}
