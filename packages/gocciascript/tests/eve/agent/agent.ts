import { defineAgent } from "eve";
import { mockModel } from "eve/evals";

/** What a test sends as its message: the calls the model is to make. */
type Call = [tool: string, input: unknown];
const callsOf = (message: string): Call[] => JSON.parse(message);

/** Makes the message's calls one by one, and replies with their outputs. */
const model = mockModel(({ userMessages, toolResults }) => {
  const calls = userMessages.map(callsOf);
  const asked = calls.at(-1) ?? [];
  const earlier = calls.slice(0, -1).flat().length;
  const done = toolResults.length - earlier;
  if (done < asked.length) {
    const [name, input] = asked[done];
    return { toolCalls: [{ name, input }] };
  }
  return JSON.stringify(toolResults.slice(earlier).map(({ output }) => output));
});

export default defineAgent({
  model,
  build: { externalDependencies: ["just-bash"] },
});
