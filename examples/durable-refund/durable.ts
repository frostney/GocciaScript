// Every finished step is written to a journal. A new process runs the function
// from the top again, and takes the answers of finished steps from there.
import fs from "fs";
import today from "host:today";

const JOURNAL = "journal.json";
const journal = fs.existsSync(JOURNAL) ? JSON.parse(fs.readFileSync(JOURNAL, "utf8")) : [];
let position = 0;

export const step = async (name: string, action) => {
  const finished = journal[position++];
  if (finished) {
    if (finished.name !== name) throw new Error(`The journal has "${finished.name}", the code "${name}"`);
    return finished.answer;
  }
  const answer = await action();
  journal.push({ name, answer });
  fs.writeFileSync(JOURNAL, JSON.stringify(journal, null, 2));
  return answer;
};

// Too early, it waits for a promise that never settles, so the process ends.
export const sleep = async (duration) => {
  const day = Temporal.PlainDate.from(today);
  const wakeUp = await step("sleep", () => day.add(duration).toString());
  if (Temporal.PlainDate.compare(day, wakeUp) >= 0) return;

  console.log(`asleep until ${wakeUp}`);
  await new Promise(() => {});
};
