import { Button } from "@astryxdesign/core/Button";
import { HStack } from "@astryxdesign/core/HStack";
import { SelectableCard } from "@astryxdesign/core/SelectableCard";
import { SelectableCardGroup } from "@astryxdesign/core/SelectableCardGroup";
import { Text } from "@astryxdesign/core/Text";
import { OptionText } from "@/components/page-section";

/** A choice among a few, side by side, and on more lines where they do not
 *  fit. */
export function ChoiceSwitch({
  label,
  options,
  value,
  onChange,
}: {
  label: string;
  options: readonly { id: string; label: string }[];
  value: string;
  onChange: (id: string) => void;
}) {
  return (
    <HStack role="group" aria-label={label} gap={1} wrap="wrap">
      {options.map((one) => (
        <Button
          key={one.id}
          size="sm"
          label={one.label}
          variant={one.id === value ? "choice-on" : "choice"}
          aria-pressed={one.id === value}
          onClick={() => onChange(one.id)}
        />
      ))}
    </HStack>
  );
}

/** A list to choose one of, each with the option that sets it and what it does.
 *  What the choice shows is beside the list. */
export function ChoiceRows({
  label,
  rows,
  value,
  onChange,
}: {
  label: string;
  rows: readonly { id: string; label: string; flag: string; text: string }[];
  value: string;
  onChange: (id: string) => void;
}) {
  return (
    <SelectableCardGroup
      label={label}
      isLabelHidden
      orientation="vertical"
      value={value}
      onChange={onChange}
    >
      {rows.map(({ id, label, flag, text }) => (
        <SelectableCard
          key={id}
          value={id}
          label={`${label}: ${text}`}
          variant="row"
          renderIndicator={() => null}
          padding={3}
        >
          <HStack hAlign="between" vAlign="center" gap={2} wrap="wrap">
            <Text weight="semibold">{label}</Text>
            <Text type="code" color="secondary">
              {flag}
            </Text>
          </HStack>
          <Text color="secondary" display="block">
            <OptionText>{text}</OptionText>
          </Text>
        </SelectableCard>
      ))}
    </SelectableCardGroup>
  );
}
