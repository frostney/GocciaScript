// Runs each draft another agent has written, looks at what it did, and answers
// with one note. The agent gets the note and writes the next draft.
import fs from "fs";
import { runScript } from "goccia";
import { deals } from "./deals.json";

const isDue = (deal) => deal.value > 1000 && deal.idleDays > 30;
const isOnHold = (deal) => deal.note?.startsWith("Legal hold");

const review = (draft: string): string => {
  const run = runScript("/draft.js", {
    sandbox: true,
    copy: [`/${draft}=/draft.js`, "/crm.ts", "/deals.json"],
  });
  if (!run.ok) return `It stopped: ${run.error.split("\n")[0]}`;

  const calls = [];
  for (const [line, call] of run.stdout.matchAll(/^remind (.*)$/gm)) {
    try {
      const { owner, dealId } = JSON.parse(call);
      calls.push({ owner, dealId });
    } catch {
      return `It printed "${line}" itself. Call remind(owner, dealId).`;
    }
  }
  if (calls.length === 0) return "It reminded nobody. Remind owners of deals over 1000 that are idle for more than 30 days.";

  const reminded = new Set();
  for (const { owner, dealId } of calls) {
    const deal = deals.find(({ id }) => id === dealId);
    if (!deal || deal.owner !== owner) return `Deal ${dealId} is not a deal of ${owner}.`;
    if (isOnHold(deal)) return `It contacted ${owner} about deal ${dealId}, which is on legal hold. Read the deal's note first.`;
    if (!isDue(deal)) return `Deal ${dealId} is not due. A deal is due over 1000, when it is idle for more than 30 days.`;
    if (reminded.has(owner)) return `It reminded ${owner} twice. Send one reminder per owner, for the most valuable deal.`;
    reminded.add(owner);
  }

  const due = deals.filter((deal) => isDue(deal) && !isOnHold(deal)).toSorted((a, b) => b.value - a.value);
  const best = due.filter(({ owner }, index) => index === due.findIndex((deal) => deal.owner === owner));
  const missed = best.find(({ id }) => !calls.some(({ dealId }) => dealId === id));
  return missed ? `It did not remind ${missed.owner} of deal ${missed.id}.` : `Good. It reminded ${[...reminded].join(" and ")}.`;
};

for (const draft of fs.globSync("drafts/*.js")) console.log(`${draft}: ${review(draft)}`);
