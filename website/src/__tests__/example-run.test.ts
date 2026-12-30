import { describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { downloadOf } from "@/components/examples";
import { Connections, serve } from "@/lib/example-connections";
import type { ShownExample } from "@/lib/example-folders";
import {
  type Execute,
  type Files,
  type Printed,
  Replay,
  requestOf,
  runCommands,
} from "@/lib/example-run";
import { EXAMPLE_PROGRAMS } from "@/lib/examples-page";
import type { PageRunResult } from "@/lib/sandbox-engine";
import { runWasmRequest } from "@/lib/wasm-runner";
import type { OutputLine } from "../../../scripts/lib/examples";
import {
  WASM_ICU_DATA_PATH as ICU_DATA,
  WASM_MODULES_AVAILABLE,
  WASM_RUNNER_PATH,
  WASM_TEST_RUNNER_PATH,
} from "./wasm-test-env";

const PUBLIC = path.join(import.meta.dir, "../../public");
const example = (id: string) =>
  EXAMPLE_PROGRAMS.find((one) => one.id === id) as ShownExample;

/** What a run on the page starts with. */
const filesOf = ({ files, pageFilesUrl }: ShownExample): Files => ({
  ...Object.fromEntries(files.map(({ name, text }) => [name, text])),
  ...(pageFilesUrl
    ? JSON.parse(readFileSync(path.join(PUBLIC, pageFilesUrl), "utf8"))
    : {}),
});
/** With its numbers as zeros when they differ from run to run. */
const comparable = (line: string, expected: OutputLine | undefined) =>
  typeof expected === "object" ? line.replace(/\d+(\.\d+)?/g, "0") : line;
const compare = ({ lines }: Printed, output: OutputLine[]) =>
  expect(
    lines.map(({ text }, index) => comparable(text, output[index])),
  ).toEqual(
    output.map((line) =>
      typeof line === "string" ? line : comparable(line.varies, line),
    ),
  );

const result = (more: Partial<PageRunResult>): PageRunResult => ({
  stdout: "",
  stderr: "",
  exitCode: 0,
  ...more,
});

describe("the commands of an example", () => {
  const runs = [
    { command: "GocciaRunner a.ts --copy-rw .=/", output: [] },
    { command: "cat out.txt", output: [] },
    { command: "GocciaTestRunner b.ts", output: [], exitCode: 1 },
    { command: "GocciaRunner c.ts", output: [] },
  ];

  test("each run on the files that the one before has left", async () => {
    const seen: [number, Printed][] = [];
    const programs: (string | undefined)[] = [];
    const left = await runCommands(
      { runs },
      { "a.ts": "1" },
      async (request) => {
        programs.push(request.program);
        const files = { ...request.files, "out.txt": "made\n" };
        const isTest = request.program === "GocciaTestRunner";
        return result({
          files,
          exitCode: isTest ? 1 : 0,
          stderr: "write-back: out.txt\n",
        });
      },
      (index, printed) => seen.push([index, printed]),
    );
    expect(programs).toEqual([
      "GocciaRunner",
      "GocciaTestRunner",
      "GocciaRunner",
    ]);
    expect(seen.map(([, { lines }]) => lines)).toEqual([
      [{ text: "" }],
      [{ text: "made" }],
      [{ text: "" }],
      [{ text: "" }],
    ]);
    expect(left).toEqual({ "a.ts": "1", "out.txt": "made\n" });
  });

  test("end with one that fails unexpectedly", async () => {
    const seen: number[] = [];
    await runCommands(
      { runs },
      {},
      async () => result({ exitCode: 1, stderr: "SyntaxError: no\n" }),
      (index, { lines }) => {
        seen.push(index);
        expect(lines).toContainEqual({
          text: "SyntaxError: no",
          tone: "failed",
        });
      },
    );
    expect(seen).toEqual([0]);
  });

  test("end with one that the page had to stop", async () => {
    const seen: number[] = [];
    await runCommands(
      { runs: [{ ...runs[2] }, runs[3]] },
      {},
      // The exit code is the recorded one, but there are no files.
      async () => result({ exitCode: 1 }),
      (index) => seen.push(index),
    );
    expect(seen).toEqual([0]);
  });

  test("show a line that only looks like one for the page", async () => {
    const printed: Printed[] = [];
    await runCommands(
      { runs: [runs[0]] },
      {},
      async () => result({ stdout: '@page 7 of 9\n@page {"html":"a"}\nEnd\n' }),
      (_index, now) => printed.push(now),
    );
    expect(printed[0].lines.map(({ text }) => text)).toEqual([
      "@page 7 of 9",
      "End",
    ]);
    expect(printed[0].messages).toEqual([{ html: "a" }]);
  });

  test("are the page's own programs and no others", () => {
    for (const command of ["node a.js", ""])
      expect(() => requestOf(command, {})).toThrow("a page runs only");
  });

  test("name the hosts they may reach", () => {
    const { args, allowNet } = requestOf(
      "GocciaRunner a.ts --allow-net=esm.sh,npm.im --module \"m=export default 'x'\"",
      {},
    );
    expect(allowNet).toEqual(["esm.sh", "npm.im"]);
    expect(args.at(-1)).toBe("m=export default 'x'");
  });
});

describe("a replayed program", () => {
  test("gets the events that came while it ran in one run", async () => {
    const runs: number[] = [];
    const replay = new Replay(
      async (events) => {
        runs.push(events.length);
        await Bun.sleep(1);
        return { lines: [], exitCode: 0, messages: [] };
      },
      () => {},
      () => {},
    );
    const first = replay.send({ n: 1 });
    replay.send({ n: 2 });
    replay.send({ n: 3 });
    await first;
    expect(runs).toEqual([1, 3]);
  });

  test("answers a request only from a run that had it", async () => {
    const ends: (() => void)[] = [];
    let connections: Connections;
    const replay = new Replay(
      async (events) => {
        const { promise, resolve } = Promise.withResolvers<void>();
        ends.push(resolve);
        await promise;
        const text = btoa("HTTP/1.1 200 OK\r\n\r\nHi");
        return {
          lines: [],
          exitCode: 0,
          messages: (events as { connection: number }[]).map(
            ({ connection }) => ({ connection, bytes: text }),
          ),
        };
      },
      (printed, seen) => connections.receive(printed, seen),
      () => {},
    );
    connections = new Connections(replay, "localhost:1");
    const first = connections.request("GET", "/1");
    const second = connections.request("GET", "/2");
    ends[0]();
    expect((await first).body).toBe("Hi");
    while (ends.length < 2) await Bun.sleep(1);
    ends[1]();
    expect((await second).body).toBe("Hi");
  });

  test("tells a request that the server ended without an answer", async () => {
    let connections: Connections;
    const replay = new Replay(
      async () => ({ lines: [], exitCode: 1, messages: [] }),
      (printed, seen) => connections.receive(printed, seen),
      () => {},
    );
    connections = new Connections(replay, "localhost:1");
    expect(connections.request("GET", "/")).rejects.toThrow(
      "the server did not answer",
    );
  });
});

describe.skipIf(!WASM_MODULES_AVAILABLE)("in a page", () => {
  const modules = new Map<string, WebAssembly.Module>();
  const moduleAt = (file: string) => {
    const module =
      modules.get(file) ?? new WebAssembly.Module(readFileSync(file));
    modules.set(file, module);
    return module;
  };
  const execute: Execute = async (request) => {
    const isTest = request.program === "GocciaTestRunner";
    const file = isTest ? WASM_TEST_RUNNER_PATH : WASM_RUNNER_PATH;
    return (await runWasmRequest(moduleAt(file as string), request, {
      icuData: ICU_DATA
        ? {
            name: path.basename(ICU_DATA),
            load: () => {
              hasLoadedIcu = true;
              return new Uint8Array(readFileSync(ICU_DATA as string));
            },
          }
        : undefined,
    })) as PageRunResult;
  };

  /** Whether a run has asked for ICU's data. */
  let hasLoadedIcu = false;

  /** The page's own check, by version, is in `examples-page.test.tsx`; the
   *  module here is of the current source. One that imports from the network
   *  needs a browser's requests. */
  const plain = EXAMPLE_PROGRAMS.filter(
    ({ page, runs }) =>
      !page?.instead &&
      runs.every(({ command }) => !command.includes("--allow-net=")),
  );
  test.each(plain.map((one) => [one.id, one] as const))(
    "%s prints what is recorded",
    async (_id, one) => {
      hasLoadedIcu = false;
      const printed: Printed[] = [];
      await runCommands(one, filesOf(one), execute, (_index, now) => {
        printed.push(now);
      });
      expect(printed).toHaveLength(one.runs.length);
      for (const [index, { output, exitCode = 0 }] of one.runs.entries()) {
        compare(printed[index], output);
        expect(printed[index].exitCode).toBe(exitCode);
      }
      if (!ICU_DATA) return;
      // The page names the size of what it downloads.
      const engine = { version: "", module: { url: "" }, icuBytes: 1 };
      expect(downloadOf(one, engine)).toBe(hasLoadedIcu ? 1 : 0);
    },
    60_000,
  );

  /** An example's server, as the page runs it, perhaps with an edited file. */
  function start(id: string, edits: Files = {}) {
    const one = example(id);
    const failures: unknown[] = [];
    const printed: Printed[] = [];
    const served = serve(
      one,
      { ...filesOf(one), ...edits },
      execute,
      (now) => printed.push(now),
      (error) => failures.push(error),
    );
    return { one, ...served, printed, failures };
  }

  test("web-server answers its requests as curl recorded", async () => {
    const { one, replay, connections, printed, failures } = start("web-server");
    await replay.send();
    compare(printed[0], one.runs[0].output);
    const [post, get, missing] = one.page?.requests ?? [];
    const [made, found, none] = one.runs[0].meanwhile ?? [];
    const answers = [];
    for (const { method, path, body } of [post, get, missing])
      answers.push(await connections.request(method, path, body));
    expect(answers[0].head).toStartWith("HTTP/1.1 201");
    expect([answers[0].body]).toEqual(made.output as string[]);
    expect(answers[1].head.split("\n")).toEqual(found.output as string[]);
    expect(answers[2].body.trimEnd()).toBe(none.output[0] as string);
    expect(failures).toEqual([]);
  }, 60_000);

  test("websocket-chat has the two visitors talk", async () => {
    const { connections, failures } = start("websocket-chat");
    const page = await connections.request("GET", "/");
    expect(page.type).toContain("text/html");
    expect(page.body).toContain("new WebSocket(");

    const seen: string[][] = [[], []];
    const open = (index: number, name: string) => {
      const { promise, resolve } = Promise.withResolvers<void>();
      const socket = connections.socket(`/?name=${name}`, {
        onOpen: resolve,
        onMessage: (text) => seen[index].push(text),
        onClose: () => seen[index].push("closed"),
      });
      return { socket, promise };
    };
    const until = async (index: number, count: number) => {
      while (seen[index].length < count) await Bun.sleep(5);
    };
    const ada = open(0, "Ada");
    await ada.promise;
    const bo = open(1, "Bo");
    await bo.promise;
    const long = "a longer text 👋 ".repeat(20);
    ada.socket.send("Hello");
    bo.socket.send(long);
    await until(0, 4);
    bo.socket.close();
    await until(0, 5);
    expect(seen[0]).toEqual([
      "Ada is here",
      "Bo is here",
      "Ada: Hello",
      `Bo: ${long}`,
      "Bo left",
    ]);
    expect(seen[1]).toEqual([
      "Bo is here",
      "Ada: Hello",
      `Bo: ${long}`,
      "closed",
    ]);
    expect(failures).toEqual([]);
  }, 60_000);

  test("a chat that answers late gets the messages in the order the visitors saw", async () => {
    const chat = filesOf(example("websocket-chat"))["chat.ts"];
    const late = chat.replace(
      /(for await \(const text of visitor\)) (.*);/,
      "$1 pause().then(() => $2);",
    );
    expect(late).not.toBe(chat);
    const pause =
      "const pause = () => Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 50).value;";
    const { connections, failures } = start("websocket-chat", {
      "chat.ts": `${late}\n${pause}\n`,
    });
    const seen: string[] = [];
    const opened = Promise.withResolvers<void>();
    const socket = connections.socket("/?name=Ada", {
      onOpen: opened.resolve,
      onMessage: (text) => seen.push(text),
      onClose: () => seen.push("closed"),
    });
    await opened.promise;
    for (const text of ["One", "Two", "Three"]) {
      const count = seen.length;
      socket.send(text);
      while (seen.length === count) await Bun.sleep(5);
    }
    socket.close();
    expect(seen).toEqual([
      "Ada is here",
      "Ada: One",
      "Ada: Two",
      "Ada: Three",
      "closed",
    ]);
    expect(failures).toEqual([]);
  }, 60_000);
});
