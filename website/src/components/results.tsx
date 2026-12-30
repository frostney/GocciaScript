import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { StatusDot } from "@astryxdesign/core/StatusDot";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import type { ReactNode } from "react";
import { PageHead, PageSection, Prose } from "@/components/page-section";
import type { CheckResult } from "@/lib/check-runs";
import { performanceClaim } from "@/lib/performance-text";
import type { PerformanceView } from "@/lib/performance-view";
import {
  ABOUT_TEST262,
  CHECKS_MORE,
  CHECKS_TITLE,
  checkState,
  checksSummary,
  checkText,
  conformanceClaim,
  conformanceRun,
  OUTCOME_TEXT,
  performanceRun,
  RESULTS_READING,
  RESULTS_TITLE,
} from "@/lib/results-text";
import {
  latestTest262Summary,
  type Test262DashboardData,
} from "@/lib/test262-dashboard";

const DOTS = {
  passed: "success",
  failed: "error",
  unfinished: "warning",
} as const;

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
    <VStack>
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
        <Prose>{conformanceRun(run)}</Prose>
      </Result>

      <Result title={performanceClaim(performance)}>
        <Prose>{performanceRun(awfy)}</Prose>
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
          <Prose>{CHECKS_MORE}</Prose>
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
  const { when, latest } = check;
  return (
    <VStack gap={2} hAlign="start">
      <Heading level={3}>{when}</Heading>
      <HStack gap={2} vAlign="center">
        {latest && (
          <StatusDot
            variant={DOTS[latest.outcome]}
            label={OUTCOME_TEXT[latest.outcome]}
          />
        )}
        <Text type="large" weight="normal">
          {checkState(check)}
        </Text>
      </HStack>
      <Prose>{checkText(check)}</Prose>
    </VStack>
  );
}
