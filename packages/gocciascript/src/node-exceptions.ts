import { setFlagsFromString } from "node:v8";
import { browserSupportsWasmExceptions } from "./wasm-capabilities";

/** Make sure that this process can compile the module. */
export function enableWasmExceptions(): void {
  // Node 22 and 24 up to 24.14 have the module's exceptions behind a flag.
  if (
    !browserSupportsWasmExceptions() &&
    Number.parseInt(process.versions.node, 10) >= 22
  )
    setFlagsFromString("--experimental-wasm-exnref");
  if (!browserSupportsWasmExceptions())
    throw new Error(
      `gocciascript needs Node 22.12 or newer, and this is ${process.version}`,
    );
}
