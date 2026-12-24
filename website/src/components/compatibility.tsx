import { Grid } from "@astryxdesign/core/Grid";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { ChoiceButtons, ChoicePicker } from "@/components/choices";
import { FiguresAsTables } from "@/components/figures";
import {
  PageHead,
  PageSection,
  Prose,
  TextLink,
} from "@/components/page-section";
import { TrendChart } from "@/components/trend-chart";
import {
  compatibilityReading,
  modesReading,
  NOT_COVERED,
  NOT_COVERED_TITLE,
} from "@/lib/compatibility-text";
import {
  type Area,
  areaName,
  areasOf,
  compatibilityFigures,
  compatibilityTimeline,
  RANGES,
  type Range,
} from "@/lib/compatibility-view";
import { conformanceClaim, RESULT_UNREADABLE } from "@/lib/results-text";
import {
  countShare,
  TEST262_COUNT_NOTE,
  test262FigureText,
} from "@/lib/test262-counts";
import {
  latestTest262Summary,
  type Test262DashboardData,
} from "@/lib/test262-dashboard";
import { dayIn } from "@/lib/utc-date";

const ALL_TESTS = "All tests";

/** The page for an area and a range of days. Only those are sent, so the choice
 *  is in the address, where it can also be shared. */
export function compatibilityHref(range: Range, area?: string): string {
  const query = new URLSearchParams();
  if (area) query.set("area", area);
  if (range !== "all") query.set("range", range);
  return query.size > 0 ? `/compatibility?${query}` : "/compatibility";
}

/** The Compatibility page. `area` and `range` are what the address names. */
export function Compatibility({
  data,
  area: askedArea,
  range: askedRange,
}: {
  data: Test262DashboardData;
  area?: string;
  range?: string;
}) {
  const latest = latestTest262Summary(data) && data.latest;
  const range = RANGES.find(({ key }) => key === askedRange)?.key ?? "all";
  const areas = latest ? areasOf(latest) : [];
  const area = areas.find(({ key }) => key === askedArea)?.key;
  const points = compatibilityTimeline(data, area, range);
  const wholeRuns = compatibilityTimeline(data, undefined, range);
  const shown = area ? areaName(area) : ALL_TESTS;
  return (
    <VStack>
      <PageSection isTop>
        <VStack gap={8}>
          <PageHead
            title={
              <Heading level={1} type="display-2" textWrap="balance">
                {conformanceClaim(latest?.summary ?? null)}
              </Heading>
            }
            text={
              latest
                ? compatibilityReading(latest)
                : (data.message ?? RESULT_UNREADABLE)
            }
          />
          {areas.length > 0 && (
            <Grid
              id="test262-categories"
              columns={{ minWidth: 250, max: 3 }}
              columnGap={8}
              rowGap={8}
            >
              {areas.map((area) => (
                <AreaCount key={area.key} area={area} />
              ))}
            </Grid>
          )}
        </VStack>
      </PageSection>

      <PageSection>
        <VStack gap={8}>
          <Heading level={2} type="display-3" textWrap="balance">
            {NOT_COVERED_TITLE}
          </Heading>
          <Grid columns={{ minWidth: 300, max: 2 }} columnGap={10} rowGap={8}>
            {NOT_COVERED.map(({ title, text, link }) => (
              <VStack key={title} gap={2} hAlign="start">
                <Heading level={3}>{title}</Heading>
                <Prose>{text}</Prose>
                <TextLink href={link.href}>{link.label}</TextLink>
              </VStack>
            ))}
          </Grid>
        </VStack>
      </PageSection>

      {points.length > 0 && (
        <PageSection>
          <VStack gap={8}>
            <PageHead
              title={
                <Heading
                  id="test262-timeline"
                  level={2}
                  type="display-3"
                  textWrap="balance"
                >
                  Over time
                </Heading>
              }
              text={`${shown}, in the last run of each day since ${dayIn(points[0].at, latest?.createdAt ?? points[0].at)}.`}
            >
              <HStack gap={5} wrap="wrap" vAlign="end">
                <ChoicePicker
                  label="Area"
                  value={area ?? "all"}
                  options={[
                    {
                      value: "all",
                      label: ALL_TESTS,
                      href: compatibilityHref(range),
                    },
                    ...areas.map(({ key, name }) => ({
                      value: key,
                      label: name,
                      href: compatibilityHref(range, key),
                    })),
                  ]}
                />
                <ChoiceButtons
                  label="Days"
                  value={range}
                  options={RANGES.map(({ key, name }) => ({
                    value: key,
                    label: name,
                    href: compatibilityHref(key, area),
                  }))}
                />
              </HStack>
            </PageHead>
            <Grid
              columns={{ minWidth: 340, max: 2 }}
              columnGap={10}
              rowGap={10}
            >
              <VStack as="figure" gap={3}>
                <Heading level={3}>Share that passes</Heading>
                <TrendChart
                  key={shown + range}
                  kind="share"
                  label={`${shown}: the share of test262 that passes`}
                  points={points.map(({ at, line, count, share }) => ({
                    at,
                    line,
                    count,
                    share,
                  }))}
                  since={points[0].at.slice(0, 10)}
                />
              </VStack>
              <VStack as="figure" gap={3}>
                <Heading id="test262-duration" level={3}>
                  Minutes the whole suite takes
                </Heading>
                <TrendChart
                  key={shown + range}
                  kind="duration"
                  label="How long a run of all of test262 takes"
                  points={wholeRuns.map(({ at, line, minutes }) => ({
                    at,
                    line,
                    minutes,
                  }))}
                  since={wholeRuns[0].at.slice(0, 10)}
                />
              </VStack>
            </Grid>
          </VStack>
        </PageSection>
      )}

      <PageSection>
        <VStack gap={6}>
          <Grid columns={{ minWidth: 340, max: 2 }} columnGap={10} rowGap={6}>
            <Heading
              id="test262-modes"
              level={2}
              type="display-3"
              textWrap="balance"
            >
              How it is counted
            </Heading>
            <VStack gap={5}>
              <Prose>{TEST262_COUNT_NOTE}</Prose>
              {latest && <Prose>{modesReading(latest)}</Prose>}
              <HStack gap={5} wrap="wrap">
                <TextLink href="/docs/test262">How test262 is run</TextLink>
                {latest && (
                  <>
                    <TextLink href={latest.runUrl}>Latest run</TextLink>
                    <TextLink href={latest.jsonUrl}>
                      Its results as JSON
                    </TextLink>
                  </>
                )}
                {!latest && (
                  <TextLink href={data.source.workflowUrl}>
                    Every run on GitHub
                  </TextLink>
                )}
                <TextLink href="/compatibility.md">
                  This page as Markdown
                </TextLink>
              </HStack>
            </VStack>
          </Grid>
          {latest && (
            <FiguresAsTables
              id="least-covered-groups"
              figures={compatibilityFigures(
                data,
                latest,
                points,
                wholeRuns,
                shown,
              )}
            />
          )}
        </VStack>
      </PageSection>
    </VStack>
  );
}

/** An area's count, and its share while not all of it passes. */
function AreaCount({ area: { name, what, count } }: { area: Area }) {
  const all = count.passed === count.total;
  return (
    <VStack gap={1}>
      <Heading level={3} accessibilityLevel={2}>
        {name}
      </Heading>
      <Text type="large" weight="normal" hasTabularNumbers>
        {all
          ? test262FigureText(count)
          : `${test262FigureText(count)}, ${countShare(count)}`}
      </Text>
      <Text color="secondary">{what}</Text>
    </VStack>
  );
}
