// The same three requests twice: with one engine for all of them, and with a new
// one for each, where nothing that a request breaks is there for the next.
import { runScript } from "goccia";
import { answer } from "./app.ts";

const requests = ["/cart", "/old-polyfill", "/cart"];

const answerInNewEngine = (path: string): string => {
  const { ok, stdout, error } = runScript("/handle.ts", {
    sandbox: true,
    copy: [
      "/handle.ts",
      "/app.ts",
      "/request.ts",
      "/goccia.json",
      "/node_modules/hono/dist",
      { path: "/request.txt", text: path },
    ],
  });
  return ok ? stdout.trim() : `500 ${error}`;
};

console.log("a new engine for each request");
for (const path of requests) console.log(`  GET ${path}: ${answerInNewEngine(path)}`);

console.log("one engine for all requests");
for (const path of requests) console.log(`  GET ${path}: ${await answer(path)}`);
