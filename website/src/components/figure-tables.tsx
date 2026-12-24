"use client";

import { Heading } from "@astryxdesign/core/Heading";
import { proportional, Table } from "@astryxdesign/core/Table";
import { VStack } from "@astryxdesign/core/VStack";
import type { Figures } from "@/lib/tables";

/** Room for a column's texts, in pixels: a figure stays on one line, a heading
 *  breaks between words, and a name in the first column goes on a second line
 *  so that a figure shows beside it on a phone. */
function widthOf(index: number, header: string, rows: string[][]): number {
  const figure = Math.max(...rows.map((row) => row[index].length));
  const word = Math.max(...header.split(" ").map(({ length }) => length));
  return Math.max(index === 0 ? Math.min(figure, 20) : figure, word) * 8 + 32;
}

export default function FigureTables({ figures }: { figures: Figures[] }) {
  return (
    <VStack gap={8} paddingBlockStart={4}>
      {figures.map(({ title, columns, rows }) => (
        <VStack key={title} gap={3}>
          <Heading level={3}>{title}</Heading>
          <Table
            density="compact"
            aria-label={title}
            idKey="row"
            columns={columns.map((header, index) => {
              const width = widthOf(index, header, rows);
              return {
                key: String(index),
                header,
                align: index === 0 ? "start" : "end",
                width: proportional(width, { minWidth: width }),
              };
            })}
            // Two runs can start in the same minute, so no text names a row.
            data={rows.map((texts, row) => ({ row, ...texts }))}
          />
        </VStack>
      ))}
    </VStack>
  );
}
