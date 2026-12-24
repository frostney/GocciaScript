import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { StatusDot } from "@astryxdesign/core/StatusDot";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import {
  PageHead,
  PageSection,
  Prose,
  TextLink,
} from "@/components/page-section";
import type { CheckResult } from "@/lib/check-runs";
import { performanceClaim } from "@/lib/performance-text";
import type { PerformanceView } from "@/lib/performance-view";
import {
  ABOUT_TEST262,
  CHECKS_TITLE,
  checkState,
  checksSummary,
  conformanceClaim,
  linkText,
  performanceRange,
  RESULT_UNREADABLE,
  RESULTS_READING,
  RESULTS_TITLE,
} from "@/lib/results-text";
import {
  latestTest262Summary,
  type Test262DashboardData,
} from "@/lib/test262-dashboard";
import { dayAndMonth } from "@/lib/utc-date";

/** The Results page: what is tested, how it last went, and where to read on. */
export function Results({
  test262,
  performance,
  checks,
}: {
  test262: Test262DashboardData;
  performance: PerformanceView;
  checks: CheckResult[];
}) {
  const summary = latestTest262Summary(test262);
  const run = summary && test262.latest;
  const { awfy } = performance.suites;
  return (
    <VStack as="main">
      <PageSection isTop>
        <PageHead
          title={
            <Heading level={1} type="display-2" textWrap="balance">
              {RESULTS_TITLE}
            </Heading>
          }
          text={RESULTS_READING}
        />
      </PageSection>

      <Result title={conformanceClaim(summary)}>
        <Prose>{ABOUT_TEST262}</Prose>
        <Prose>
          {run
            ? `The latest run was on ${dayAndMonth(run.createdAt)}.`
            : RESULT_UNREADABLE}
        </Prose>
        <HStack gap={5} wrap="wrap">
          <TextLink href="/compatibility">Results by area</TextLink>
          {run && <TextLink href={run.runUrl}>Latest test262 run</TextLink>}
        </HStack>
      </Result>

      <Result title={performanceClaim(performance)}>
        <Prose>{(awfy && performanceRange(awfy)) || RESULT_UNREADABLE}</Prose>
        <HStack gap={5} wrap="wrap">
          <TextLink href="/performance">
            Every CPU, workload and engine
          </TextLink>
          {awfy && (
            <TextLink href={awfy.latest.runUrl}>Latest benchmark run</TextLink>
          )}
        </HStack>
      </Result>

      <PageSection>
        <VStack gap={8}>
          <PageHead
            title={
              <Heading level={2} type="display-3" textWrap="balance">
                {CHECKS_TITLE}
              </Heading>
            }
            text={checksSummary(checks)}
          />
          <Grid columns={{ minWidth: 300, max: 2 }} columnGap={10} rowGap={8}>
            {checks.map((check) => (
              <CheckOutcome key={check.workflow} check={check} />
            ))}
          </Grid>
          <TextLink href="/docs/testing">How GocciaScript is tested</TextLink>
        </VStack>
      </PageSection>
    </VStack>
  );
}

/** A result as a heading, with what it is and where to read on beside it. */
function Result({ title, children }: { title: string; children: ReactNode }) {
  return (
    <PageSection>
      <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={6}>
        <Heading level={2} type="display-3" textWrap="balance">
          {title}
        </Heading>
        <VStack gap={5}>{children}</VStack>
      </Grid>
    </PageSection>
  );
}

function CheckOutcome({ check }: { check: CheckResult }) {
  const { when, what, latest, runsUrl } = check;
  return (
    <VStack gap={2} hAlign="start">
      <Heading level={3}>{when}</Heading>
      <HStack gap={2} vAlign="center">
        {latest && (
          <StatusDot
            variant={latest.passed ? "success" : "error"}
            label={latest.passed ? "Passed" : "Failed"}
          />
        )}
        <Text type="large" weight="normal">
          {checkState(check)}
        </Text>
      </HStack>
      <Prose>{what}</Prose>
      <TextLink href={latest?.url ?? runsUrl}>{linkText(check)}</TextLink>
    </VStack>
  );
}
