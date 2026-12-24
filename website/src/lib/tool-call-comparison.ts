// One task, solved by a model with Bash and jq and with one GocciaScript
// script: every request it takes. `docs/sandbox.md` shows the calls and their
// results, and the Sandbox page has the totals.

export type ToolStep = {
  tool: string;
  call: string;
  result: string;
};

export type ToolDef = {
  type: "function";
  name: string;
  description: string;
  parameters: {
    type: "object";
    properties: Record<string, unknown>;
    required: string[];
  };
};

export type ToolFlow = {
  label: string;
  argName: "command" | "code";
  toolDef: ToolDef;
  steps: ToolStep[];
};

export type ToolFlowKey = "bash" | "goccia";

export const TOOL_CALL_TASK =
  "Summarize the latest transaction batch and find outliers.";

export const LLM_MODEL = "gpt-5";
export const SYSTEM_PROMPT =
  "You are a financial-data analyst. Investigate the latest transaction batch and return a structured summary plus any outliers.";
export const BASH_TOOL_PROMPT = SYSTEM_PROMPT;
export const GOCCIA_TOOL_PROMPT = `${SYSTEM_PROMPT}

The host copies the batch into the sandbox as /transactions.json, an Array<{ id: number, amount: number }>.

The sandbox runs GocciaScript, modern JavaScript and TypeScript. Do not use var, function declarations, while, for (;;), == or !=, and end each statement with a semicolon. Print the answer with console.log.`;
export const USER_TASK = TOOL_CALL_TASK;

export const BASH_TOOL: ToolDef = {
  type: "function",
  name: "bash",
  description: "Execute a shell command and return its stdout.",
  parameters: {
    type: "object",
    properties: {
      command: { type: "string", description: "The shell command to run." },
    },
    required: ["command"],
  },
};

export const RUN_CODE_TOOL: ToolDef = {
  type: "function",
  name: "run_code",
  description:
    "Run a GocciaScript module in a sandbox and return what it prints.",
  parameters: {
    type: "object",
    properties: {
      code: {
        type: "string",
        description: "The source of the module.",
      },
    },
    required: ["code"],
  },
};

export const TOOL_CALL_FLOWS: Record<ToolFlowKey, ToolFlow> = {
  bash: {
    label: "Bash + jq",
    argName: "command",
    toolDef: BASH_TOOL,
    steps: [
      {
        tool: "bash",
        call: "ls /tmp/agent/transactions/",
        result: "transactions.current.json\n",
      },
      {
        tool: "bash",
        call: "cat /tmp/agent/transactions/transactions.current.json",
        result:
          '[{"id":1,"amount":42.5},{"id":2,"amount":-12},{"id":3,"amount":98.34},{"id":4,"amount":-7.5},{"id":5,"amount":312},{"id":6,"amount":18.4},{"id":7,"amount":-298.4},{"id":8,"amount":54.2}]\n',
      },
      {
        tool: "bash",
        call: "jq '[.[].amount] | add' /tmp/agent/transactions/transactions.current.json",
        result: "207.54000000000002\n",
      },
      {
        tool: "bash",
        call: "jq '[.[].amount] | add / length' /tmp/agent/transactions/transactions.current.json",
        result: "25.942500000000003\n",
      },
      {
        tool: "bash",
        call: "jq -c '[.[] | select((.amount | abs) > 280)]' /tmp/agent/transactions/transactions.current.json",
        result: '[{"id":5,"amount":312},{"id":7,"amount":-298.4}]\n',
      },
    ],
  },
  goccia: {
    label: "GocciaScript",
    argName: "code",
    toolDef: RUN_CODE_TOOL,
    steps: [
      {
        tool: "run_code",
        call: `import transactions from "/transactions.json";

const total = transactions.reduce((s, t) => s + t.amount, 0);
const avg = total / transactions.length;
const stdev = Math.sqrt(
  transactions.reduce((s, t) => s + (t.amount - avg) ** 2, 0) / transactions.length,
);
const outliers = transactions.filter((t) => Math.abs(t.amount - avg) > 1.5 * stdev);
console.log(JSON.stringify({ total, avg, outliers }));`,
        result:
          '{"total":207.54000000000002,"avg":25.942500000000003,"outliers":[{"id":5,"amount":312},{"id":7,"amount":-298.4}]}\n',
      },
    ],
  },
};

export const LLM_CALL_TOKENS: Record<
  ToolFlowKey,
  { in: number[]; out: number[] }
> = {
  bash: { in: [108, 166, 313, 386, 461], out: [39, 42, 50, 52, 60] },
  goccia: { in: [193], out: [161] },
};

export function getInstructions(flowKey: ToolFlowKey): string {
  return flowKey === "goccia" ? GOCCIA_TOOL_PROMPT : BASH_TOOL_PROMPT;
}

export function buildFunctionCallOutput(
  flowKey: ToolFlowKey,
  index: number,
): unknown {
  const flow = TOOL_CALL_FLOWS[flowKey];
  const step = flow.steps[index];
  return {
    type: "function_call",
    id: `fc_${index + 1}`,
    call_id: `call_${index + 1}`,
    name: step.tool,
    arguments: JSON.stringify({ [flow.argName]: step.call }),
  };
}

export function buildLlmRequest(flowKey: ToolFlowKey, index: number): unknown {
  const flow = TOOL_CALL_FLOWS[flowKey];
  const input: unknown[] = [{ role: "user", content: USER_TASK }];
  for (let j = 0; j < index; j++) {
    const prev = flow.steps[j];
    input.push(buildFunctionCallOutput(flowKey, j));
    input.push({
      type: "function_call_output",
      call_id: `call_${j + 1}`,
      output: prev.result,
    });
  }
  return {
    model: LLM_MODEL,
    instructions: getInstructions(flowKey),
    input,
    tools: [flow.toolDef],
  };
}
