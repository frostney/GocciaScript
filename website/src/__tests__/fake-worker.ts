import type { WorkerLike } from "@/lib/browser-engine";
import type {
  WasmWorkerRequest,
  WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

/** A worker whose replies the test scripts. */
export class FakeWorker implements WorkerLike {
  onmessage: ((event: MessageEvent<WasmWorkerResponse>) => void) | null = null;
  onerror: ((event: Event) => void) | null = null;
  posted: WasmWorkerRequest[] = [];
  terminated = false;

  postMessage(message: WasmWorkerRequest): void {
    this.posted.push(message);
  }

  terminate(): void {
    this.terminated = true;
  }

  reply(message: WasmWorkerResponse): void {
    this.onmessage?.({ data: message } as MessageEvent<WasmWorkerResponse>);
  }

  /** The id of the last run posted to this worker. */
  get id(): number {
    return this.posted[this.posted.length - 1].id;
  }
}
