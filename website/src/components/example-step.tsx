import { Heading } from "@astryxdesign/core/Heading";
import { VStack } from "@astryxdesign/core/VStack";
import { CodePanel } from "@/components/code-panel";
import type { CodeSample } from "@/lib/home";

/** One step of an example: what happens in it, its code, and what that
 *  printed. */
export function ExampleStep({
  number,
  step,
  sample,
  others,
}: {
  number: number;
  step: string;
  sample: CodeSample;
  /** The same step in other languages, for a switch. */
  others?: readonly CodeSample[];
}) {
  return (
    <VStack gap={3}>
      <Heading level={3}>
        {number}. {step}
      </Heading>
      <CodePanel sample={sample} others={others} />
    </VStack>
  );
}
