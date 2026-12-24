import { describe, expect, test } from "bun:test";
import type { KeyboardEvent, ReactElement } from "react";
import { renderToStaticMarkup } from "react-dom/server";
import { useEditorExit } from "@/components/editor-exit";
import { Playground } from "@/components/playground";
import { Sandbox } from "@/components/sandbox";

const PAGES: [string, ReactElement][] = [
  [
    "sandbox",
    <Sandbox key="sandbox" apiCommand="GocciaRunner --timeout=1000" />,
  ],
  [
    "playground",
    <Playground
      key="playground"
      versions={["0.21.0"]}
      defaultVersion="0.21.0"
      asiFlags={{}}
      runnerNames={{}}
      modeSupport={{}}
      browserEngines={{}}
    />,
  ],
];

describe.each(PAGES)("%s", (_name, page) => {
  const html = renderToStaticMarkup(page);

  test("has one h1 and skips no heading level", () => {
    const levels = [...html.matchAll(/<h([1-6])\b/g)].map((m) => Number(m[1]));
    expect(levels[0]).toBe(1);
    expect(levels.filter((level) => level === 1)).toHaveLength(1);
    for (const [i, level] of levels.slice(1).entries())
      expect(level).toBeLessThanOrEqual(levels[i] + 1);
  });

  test("names each editor and says after it how the keyboard leaves it", () => {
    const editors = [
      ...html.matchAll(
        /<textarea\b([^>]*)>[^<]*<\/textarea><\w+([^>]*)>Esc, then Tab leaves/g,
      ),
    ];
    expect(editors.length).toBeGreaterThan(0);
    expect(editors).toHaveLength(html.split("<textarea").length - 1);
    for (const [, editor, hint] of editors) {
      expect(editor).toMatch(/aria-label="[^"]+"/);
      expect(hint).toContain("data-editor-hint");
      expect(editor.match(/aria-describedby="([^"]+)"/)?.[1]).toBe(
        hint.match(/ id="([^"]+)"/)?.[1] ?? "no id",
      );
    }
  });
});

describe("Tab in an editor", () => {
  /** Whether the last of the keys is left to the browser. */
  function leaves(...keys: string[]): boolean {
    const handled: string[] = [];
    function Editor() {
      const { field } = useEditorExit((e) => handled.push(e.key));
      for (const key of keys) {
        handled.length = 0;
        if (key === "blur") field.onBlur();
        else
          field.onKeyDown({
            key: key.replace("Shift+", ""),
            shiftKey: key.startsWith("Shift+"),
          } as KeyboardEvent<HTMLTextAreaElement>);
      }
      return null;
    }
    renderToStaticMarkup(<Editor />);
    return handled.length === 0;
  }

  test("indents", () => {
    expect(leaves("a", "Tab")).toBe(false);
  });

  test("leaves with Shift, and as the next key after Escape", () => {
    expect(leaves("Shift+Tab")).toBe(true);
    expect(leaves("Escape", "Tab")).toBe(true);
    expect(leaves("Escape", "a", "Tab")).toBe(false);
    expect(leaves("Escape", "Tab", "Tab")).toBe(false);
    expect(leaves("Escape", "blur", "Tab")).toBe(false);
  });
});
