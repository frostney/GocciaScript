import { afterEach, describe, expect, test } from "bun:test";
import {
  mkdirSync,
  mkdtempSync,
  readdirSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

// Runs public/install.ps1 in PowerShell, which GitHub's Linux runners have too.
// A function takes the place of the download, and hands the script a directory
// in place of the archive.

const INSTALL_SCRIPT = resolve(import.meta.dir, "../../public/install.ps1");
const POWERSHELL = Bun.which("pwsh");
/** PowerShell's first start on a CI runner takes over five seconds, which is all
 *  the time a test has by default. Later starts take two. */
const START_MS = 60_000;

const roots: string[] = [];
afterEach(() => {
  for (const root of roots.splice(0))
    rmSync(root, { recursive: true, force: true });
});

function install(version: string, archived: string[]) {
  const root = mkdtempSync(join(tmpdir(), "goccia-install-"));
  roots.push(root);
  const archive = join(root, "archive", `gocciascript-${version}-windows-x64`);
  mkdirSync(archive, { recursive: true });
  for (const name of archived) writeFileSync(join(archive, name), version);
  mkdirSync(join(root, "temp"));
  const proc = Bun.spawnSync(
    [
      POWERSHELL as string,
      "-NoProfile",
      "-Command",
      `function Invoke-WebRequest { }
function Expand-Archive { param($Path, $DestinationPath, [switch]$Force)
  Copy-Item -Recurse "$env:ARCHIVE/*" $DestinationPath }
& "$env:INSTALL_SCRIPT"`,
    ],
    {
      env: {
        ...process.env,
        ARCHIVE: join(root, "archive"),
        INSTALL_SCRIPT,
        TEMP: join(root, "temp"),
        GOCCIA_INSTALL_DIR: join(root, "bin"),
        GOCCIA_VERSION: version,
      },
    },
  );
  expect(proc.stderr.toString()).toBe("");
  expect(proc.exitCode).toBe(0);
  return readdirSync(join(root, "bin")).sort();
}

// On Windows, the script would add the directory to the user's PATH.
describe.skipIf(!POWERSHELL || process.platform === "win32")(
  "install.ps1",
  () => {
    test(
      "installs the three programs with the ICU libraries they load",
      () => {
        expect(
          install("0.21.0", [
            "GocciaRunner.exe",
            "GocciaTestRunner.exe",
            "GocciaREPL.exe",
            "GocciaBundler.exe",
            "ICU-LICENSE.txt",
            "icudt79.dll",
            "icuin79.dll",
            "icuuc79.dll",
          ]),
        ).toEqual([
          "GocciaREPL.exe",
          "GocciaRunner.exe",
          "GocciaTestRunner.exe",
          "ICU-LICENSE.txt",
          "icudt79.dll",
          "icuin79.dll",
          "icuuc79.dll",
        ]);
      },
      START_MS,
    );

    test(
      "installs a release from before the libraries",
      () => {
        expect(
          install("0.17.0", [
            "GocciaRunner.exe",
            "GocciaTestRunner.exe",
            "GocciaREPL.exe",
          ]),
        ).toEqual([
          "GocciaREPL.exe",
          "GocciaRunner.exe",
          "GocciaTestRunner.exe",
        ]);
      },
      START_MS,
    );
  },
);
