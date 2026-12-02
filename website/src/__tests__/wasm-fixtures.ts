/** Tiny WebAssembly modules assembled byte by byte, so tests can exercise a
 *  WASI host and its callers without the real engine modules. */

const encoder = new TextEncoder();

function leb(n: number): number[] {
  const out: number[] = [];
  do {
    let byte = n & 0x7f;
    n >>>= 7;
    if (n !== 0) byte |= 0x80;
    out.push(byte);
  } while (n !== 0);
  return out;
}

const name = (text: string) => {
  const bytes = [...encoder.encode(text)];
  return [...leb(bytes.length), ...bytes];
};

const section = (id: number, content: number[]) => [
  id,
  ...leb(content.length),
  ...content,
];

const HEADER = [0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00];
const VOID_TYPE = [0x60, 0x00, 0x00];

/** A module that only imports the given functions, all of type `() -> ()`. */
export function moduleImporting(
  imports: [string, string][],
): Uint8Array<ArrayBuffer> {
  const entries = imports.flatMap(([module, field]) => [
    ...name(module),
    ...name(field),
    0x00,
    0x00,
  ]);
  return new Uint8Array([
    ...HEADER,
    ...section(1, [1, ...VOID_TYPE]),
    ...section(2, [...leb(imports.length), ...entries]),
  ]);
}

/** A WASI command whose `_start` traps at once (`unreachable`). */
export function trappingCommand(): Uint8Array<ArrayBuffer> {
  const body = [0x00, 0x00, 0x0b];
  return new Uint8Array([
    ...HEADER,
    ...section(1, [1, ...VOID_TYPE]),
    ...section(3, [1, 0]),
    ...section(5, [1, 0x00, 1]),
    ...section(7, [2, ...name("memory"), 0x02, 0, ...name("_start"), 0x00, 0]),
    ...section(10, [1, body.length, ...body]),
  ]);
}

/** A WASI command whose `_start` calls `proc_exit(code)`. */
export function exitingCommand(code: number): Uint8Array<ArrayBuffer> {
  const body = [0x00, 0x41, ...leb(code), 0x10, 0x00, 0x0b];
  return new Uint8Array([
    ...HEADER,
    ...section(1, [2, ...VOID_TYPE, 0x60, 0x01, 0x7f, 0x00]),
    ...section(2, [
      1,
      ...name("wasi_snapshot_preview1"),
      ...name("proc_exit"),
      0x00,
      1,
    ]),
    ...section(3, [1, 0]),
    ...section(5, [1, 0x00, 1]),
    ...section(7, [2, ...name("memory"), 0x02, 0, ...name("_start"), 0x00, 1]),
    ...section(10, [1, body.length, ...body]),
  ]);
}
