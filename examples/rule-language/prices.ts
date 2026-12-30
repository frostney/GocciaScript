import fs from "fs";
import { run } from "./language.ts";
import { Money } from "./money.ts";

const given = { shirts: 2, EUR: new Money(100, "EUR"), USD: new Money(100, "USD") };

for (const path of fs.globSync("rules/*.rule")) {
  try {
    console.log(`${path}: ${run(fs.readFileSync(path, "utf8"), given)}`);
  } catch (error) {
    console.log(`${path}: ${error.message}`);
  }
}
