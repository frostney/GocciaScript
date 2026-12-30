// Answers one request, in an engine that is there for nothing else.
import fs from "fs";
import { answer } from "./app.ts";

console.log(await answer(fs.readFileSync("/request.txt", "utf8")));
