import { Button } from "@astryxdesign/core/Button";
import { ButtonGroup } from "@astryxdesign/core/ButtonGroup";
import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Link } from "@astryxdesign/core/Link";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { FiguresAsTables } from "@/components/figures";
import { PageSection } from "@/components/page-section";
import {
  type BarGroup,
  BarPlot,
  DotPlot,
  SeriesKey,
} from "@/components/performance-charts";
import { ChoiceLink, CpuPicker } from "@/components/performance-controls";
import { TrendChart } from "@/components/trend-chart";
import type { PerformanceSuite } from "@/lib/performance-dashboard";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import {
  HOW_MEASURED,
  HOW_TO_READ,
  performanceClaim,
  performanceFigures,
  whatIsShown,
  workloadsReading,
} from "@/lib/performance-text";
import {
  type EngineRatios,
  type PerformanceView,
  selectedCpu,
} from "@/lib/performance-view";
import { dayAndMonth } from "@/lib/utc-date";

const SUITES = Object.keys(PERFORMANCE_SUITE_LABELS) as PerformanceSuite[];

/** The page for a suite and a CPU. Only that one is sent, so the choice is in
 *  the address, where it can also be shared. */
export function performanceHref(suite: PerformanceSuite, cpu?: string): string {
  const query = new URLSearchParams();
  if (suite !== "awfy") query.set("suite", suite);
  if (cpu) query.set("cpu", cpu);
  return query.size > 0 ? `/performance?${query}` : "/performance";
}

/** The Performance page. `cpu` is the one the address names, if it names one. */
export function Performance({
  view,
  suite,
  cpu: chosenCpu,
}: {
  view: PerformanceView;
  suite: PerformanceSuite;
  cpu?: string;
}) {
  const data = view.suites[suite];
  const cpu = data && selectedCpu(data, chosenCpu);
  return (
    <VStack as="main">
      <PageSection isTop>
        <VStack gap={8}>
          <PageHead
            title={
              <Heading level={1} type="display-2" textWrap="balance">
                {performanceClaim(view)}
              </Heading>
            }
            text={
              data && cpu ? `${HOW_TO_READ} ${whatIsShown(data)}` : HOW_TO_READ
            }
          >
            <ButtonGroup label="Benchmark suite" size="lg">
              {SUITES.map((key) => (
                <Button
                  key={key}
                  as={ChoiceLink}
                  href={performanceHref(key, chosenCpu)}
                  label={PERFORMANCE_SUITE_LABELS[key]}
                  variant={key === suite ? "choice-on" : "choice"}
                  aria-current={key === suite ? "page" : undefined}
                />
              ))}
            </ButtonGroup>
          </PageHead>
          {data && cpu ? (
            <VStack as="figure" gap={3}>
              <SeriesKey
                jit="With the JIT, the default on Linux x64"
                interpreter="Interpreter only, as on every other platform"
              />
              <DotPlot
                label={`${PERFORMANCE_SUITE_LABELS[suite]}: GocciaScript's time on ${data.cpus.length === 1 ? "one CPU" : `${data.cpus.length} CPUs`}, with QuickJS as 1.00×`}
                rows={data.cpus.map(({ name, runs, ratios }) => ({
                  name,
                  jit: ratios.jit,
                  interpreter: ratios.interpreter,
                  note: runs === 1 ? "one run" : `median of ${runs} runs`,
                }))}
              />
            </VStack>
          ) : (
            <Text as="p" color="secondary">
              {view.message ??
                `There is no complete result for ${PERFORMANCE_SUITE_LABELS[suite]} on a recorded CPU yet.`}
            </Text>
          )}
        </VStack>
      </PageSection>

      {data && data.workloads.length > 0 && (
        <PageSection>
          <VStack gap={8}>
            <PageHead
              title={
                <Heading level={2} type="display-3" textWrap="balance">
                  Workload by workload
                </Heading>
              }
              text={workloadsReading(data)}
            />
            <VStack as="figure" gap={3}>
              <SeriesKey />
              <DotPlot
                label={`GocciaScript's time for each ${PERFORMANCE_SUITE_LABELS[suite]} workload, with QuickJS as 1.00×`}
                rows={data.workloads}
              />
            </VStack>
          </VStack>
        </PageSection>
      )}

      {data && cpu && (
        <PageSection>
          <VStack gap={8}>
            <PageHead
              title={
                <Heading level={2} type="display-3" textWrap="balance">
                  Next to other engines, and over time
                </Heading>
              }
              text="Different CPUs give different ratios, so compare on one."
            >
              <CpuPicker
                cpu={cpu.slug}
                options={data.cpus.map(({ slug, name }) => ({
                  value: slug,
                  label: name,
                  href: performanceHref(suite, slug),
                }))}
              />
            </PageHead>
            <Grid
              columns={{ minWidth: 340, max: 2 }}
              columnGap={10}
              rowGap={10}
            >
              <VStack as="figure" gap={3}>
                <ChartTitle>Since {dayAndMonth(data.since)}</ChartTitle>
                <BarPlot
                  label={`Each engine's time on ${cpu.name}, with QuickJS as 1.00×`}
                  groups={engineGroups(cpu.ratios)}
                />
              </VStack>
              <VStack as="figure" gap={3}>
                <ChartTitle>
                  GocciaScript since {dayAndMonth(data.trendSince)}
                </ChartTitle>
                <SeriesKey />
                <TrendChart
                  key={cpu.slug + suite}
                  label={`GocciaScript's time on ${cpu.name} since ${dayAndMonth(data.trendSince)}, with QuickJS as 1.00×`}
                  points={cpu.trend}
                  since={data.trendSince}
                />
              </VStack>
            </Grid>
          </VStack>
        </PageSection>
      )}

      <PageSection>
        <VStack gap={6}>
          <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={6}>
            <Heading level={2} type="display-3" textWrap="balance">
              How it is measured
            </Heading>
            <VStack gap={5}>
              {HOW_MEASURED.map((text) => (
                <Prose key={text}>{text}</Prose>
              ))}
              <HStack gap={5} wrap="wrap">
                <TextLink href="/docs/benchmarks">Method and commands</TextLink>
                {data && (
                  <TextLink href={data.latest.runUrl}>
                    Raw results of the latest run
                  </TextLink>
                )}
                <TextLink href="/api/performance/dashboard">
                  Every run as JSON
                </TextLink>
              </HStack>
            </VStack>
          </Grid>
          {data && (
            <FiguresAsTables figures={performanceFigures(data, suite, cpu)} />
          )}
        </VStack>
      </PageSection>
    </VStack>
  );
}

/** A heading and the sentence under it, with a control at their right. */
function PageHead({
  title,
  text,
  children,
}: {
  title: ReactNode;
  text: string;
  children?: ReactNode;
}) {
  return (
    <HStack gap={6} wrap="wrap" hAlign="between" vAlign="end">
      <VStack gap={4}>
        {title}
        <VStack maxWidth="38rem">
          <Prose>{text}</Prose>
        </VStack>
      </VStack>
      {children}
    </HStack>
  );
}

function Prose({ children }: { children: ReactNode }) {
  return (
    <Text
      as="p"
      display="block"
      type="large"
      weight="normal"
      color="secondary"
      textWrap="pretty"
    >
      {children}
    </Text>
  );
}

/** Next.js loads a page before it is asked for. A file, such as the JSON of all
 *  runs, is a plain link, so that only a visitor who wants it loads it. */
function TextLink({ href, children }: { href: string; children: ReactNode }) {
  return (
    <Link
      as={href.startsWith("/api/") ? "a" : undefined}
      href={href}
      type="large"
      weight="normal"
      color="primary"
      hasUnderline
    >
      {children}
    </Link>
  );
}

function ChartTitle({ children }: { children: ReactNode }) {
  return <Heading level={3}>{children}</Heading>;
}

function engineGroups(ratios: EngineRatios): BarGroup[] {
  const measured = (
    bars: [string, number | null, ("jit" | "interpreter")?][],
  ): BarGroup["bars"] =>
    bars.flatMap(([name, ratio, series]) =>
      ratio === null ? [] : [{ name, ratio, series }],
    );
  return [
    {
      name: "With a JIT",
      bars: measured([
        ["Node.js", ratios.node],
        ["JavaScriptCore", ratios.jsc],
        ["GocciaScript", ratios.jit, "jit"],
      ]),
    },
    {
      name: "Without a JIT",
      bars: measured([
        ["Node.js", ratios.nodeJitless],
        ["JavaScriptCore", ratios.jscJitless],
        ["GocciaScript", ratios.interpreter, "interpreter"],
        ["QuickJS", 1],
      ]),
    },
  ];
}
