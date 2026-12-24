"use client";

import { Button } from "@astryxdesign/core/Button";
import { ButtonGroup } from "@astryxdesign/core/ButtonGroup";
import { Selector } from "@astryxdesign/core/Selector";
import Link, { type LinkProps } from "next/link";
import { useRouter } from "next/navigation";
import { useOptimistic, useTransition } from "react";

type Option = { value: string; label: string; href: string };

/** A link to the same page with another choice in its address: the visitor
 *  stays where they are on it, and Back leaves it. */
function ChoiceLink(props: LinkProps) {
  return <Link {...props} scroll={false} replace />;
}

/** A choice among two or three, side by side. */
export function ChoiceButtons({
  label,
  value: chosen,
  options,
}: {
  label: string;
  value: string;
  options: Option[];
}) {
  return (
    <ButtonGroup label={label} size="lg">
      {options.map(({ value, label, href }) => (
        <Button
          key={value}
          as={ChoiceLink}
          href={href}
          label={label}
          variant={value === chosen ? "choice-on" : "choice"}
          aria-current={value === chosen ? "page" : undefined}
        />
      ))}
    </ButtonGroup>
  );
}

/** A choice among more than fit side by side. It changes the address to the
 *  chosen one's, and shows the choice at once. */
export function ChoicePicker({
  label,
  value: chosen,
  options,
}: {
  label: string;
  value: string;
  options: Option[];
}) {
  const router = useRouter();
  const [, startTransition] = useTransition();
  const [shown, show] = useOptimistic(chosen);
  return (
    <Selector
      label={label}
      size="lg"
      width={260}
      value={shown}
      options={options.map(({ value, label }) => ({ value, label }))}
      onChange={(next) => {
        const option = options.find(({ value }) => value === next);
        if (!option) return;
        startTransition(() => {
          show(option.value);
          router.replace(option.href, { scroll: false });
        });
      }}
    />
  );
}
