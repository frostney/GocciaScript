"use client";

import { Selector } from "@astryxdesign/core/Selector";
import Link, { type LinkProps } from "next/link";
import { useRouter } from "next/navigation";
import { useOptimistic, useTransition } from "react";

/** A link to the same page with another choice in its address: the visitor
 *  stays where they are on it, and Back leaves it. */
export function ChoiceLink(props: LinkProps) {
  return <Link {...props} scroll={false} replace />;
}

/** Changes the address to the chosen CPU's, and shows the choice at once. */
export function CpuPicker({
  cpu,
  options,
}: {
  cpu: string;
  options: { value: string; label: string; href: string }[];
}) {
  const router = useRouter();
  const [, startTransition] = useTransition();
  const [shown, show] = useOptimistic(cpu);
  return (
    <Selector
      label="CPU"
      size="lg"
      width={260}
      value={shown}
      options={options.map(({ value, label }) => ({ value, label }))}
      onChange={(next) => {
        const chosen = options.find((option) => option.value === next);
        if (!chosen) return;
        startTransition(() => {
          show(chosen.value);
          router.replace(chosen.href, { scroll: false });
        });
      }}
    />
  );
}
