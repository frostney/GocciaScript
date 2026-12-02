import type { WasmRunRequest } from "@/lib/wasm-runner";

/** The page asks the worker for one run on the module at `moduleUrl`. */
export type WasmWorkerRequest = {
  type: "run";
  id: number;
  moduleUrl: string;
  request: WasmRunRequest;
};

/** What the worker reports back, in order: `started` once the module is
 *  loaded and about to run (the page's wall-clock limit starts here), then
 *  `result` with the response body, or `failed` when the module could not
 *  be loaded or run at all. */
export type WasmWorkerResponse =
  | { type: "started"; id: number }
  | { type: "result"; id: number; body: Record<string, unknown> }
  | { type: "failed"; id: number; message: string };
