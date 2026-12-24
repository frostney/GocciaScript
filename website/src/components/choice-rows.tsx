import { HStack } from "@astryxdesign/core/HStack";
import { SelectableCard } from "@astryxdesign/core/SelectableCard";
import { SelectableCardGroup } from "@astryxdesign/core/SelectableCardGroup";
import { Text } from "@astryxdesign/core/Text";
import { OptionText } from "@/components/page-section";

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
