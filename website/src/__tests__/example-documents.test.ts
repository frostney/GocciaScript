import { expect, test } from "bun:test";
import { parseHTML } from "linkedom";
import {
  linkedFile,
  linkedPath,
  visitorDocument,
  WINDOW_DOCUMENT,
} from "@/lib/example-documents";

const FILES = {
  "out/index.html": "",
  "out/posts/bread.html": "",
  "out/style.css": "",
};

test("a link leads to a file the program has written", () => {
  const from = (page: string) => (href: string) =>
    linkedFile(href, page, FILES);
  const start = from("out/index.html");
  expect(start("posts/bread.html")).toBe("out/posts/bread.html");
  expect(start("posts/bread#top")).toBe("out/posts/bread.html");
  expect(start("./")).toBe("out/index.html");
  expect(from("out/posts/bread.html")("../style.css")).toBe("out/style.css");
});

test("a link leads to no other site and to no file that is not there", () => {
  for (const href of [
    "https://example.com/",
    "//example.com/out/index.html",
    "missing.html",
    "mailto:ada@example.com",
    "javascript:alert(1)",
    "http://",
    "%",
  ])
    expect(linkedFile(href, "out/index.html", FILES)).toBeNull();
});

test("a link of a server's page leads to a path of that server", () => {
  expect(linkedPath("/orders/1", "/")).toBe("/orders/1");
  expect(linkedPath("2?full=1", "/orders/1")).toBe("/orders/2?full=1");
  expect(linkedPath("", "/orders/1")).toBe("/orders/1");
  expect(linkedPath("https://example.com/", "/")).toBeNull();
  expect(linkedPath("//example.com/", "/")).toBeNull();
});

test("a path goes to the server as it was typed, with what it cannot have encoded", () => {
  expect(linkedPath("/q?q=a%26b%2Fc", "/")).toBe("/q?q=a%26b%2Fc");
  expect(linkedPath("/café menu", "/")).toBe("/caf%C3%A9%20menu");
});

test("a visitor's name cannot end the script that carries it", () => {
  const html = visitorDocument("<p autofocus>Hi</p>", "</script><b>");
  expect(html.split("</script>")).toHaveLength(2);
  expect(html).toEndWith("<p>Hi</p>");
});

test("a drawing that comes while a button is pressed waits for the click", async () => {
  const { document } = parseHTML(WINDOW_DOCUMENT);
  Object.assign(document, { hasFocus: () => false });
  const sent: unknown[] = [];
  const parent = { postMessage: (message: unknown) => sent.push(message) };
  const listeners = new Map<string, (event: object) => void>();
  new Function(
    "addEventListener",
    "document",
    "parent",
    document.querySelector("script")?.textContent ?? "",
  )(listeners.set.bind(listeners), document, parent);
  const draw = (text: string) => {
    const html = `<button data-event='{"press":1}'>${text}</button>`;
    listeners.get("message")?.({ source: parent, data: { html } });
  };
  const shown = () => document.body.textContent;

  draw("one");
  const button = document.querySelector("button");
  listeners.get("pointerdown")?.({ button: 0 });
  draw("two");
  expect(shown()).toBe("one");
  listeners.get("pointerup")?.({});
  expect(shown()).toBe("one");
  listeners.get("click")?.({ target: button });
  expect(sent).toEqual([{ event: { press: 1 } }]);
  await Bun.sleep(5);
  expect(shown()).toBe("two");

  // The space bar presses a button when it comes up.
  listeners.get("keydown")?.({ key: " " });
  draw("space");
  expect(shown()).toBe("two");
  listeners.get("keyup")?.({});
  await Bun.sleep(5);
  expect(shown()).toBe("space");

  // A touch that turns into scrolling has no click.
  listeners.get("pointerdown")?.({ button: 0 });
  draw("three");
  listeners.get("pointercancel")?.({});
  await Bun.sleep(5);
  expect(shown()).toBe("three");

  // The menu of a right click can take the release.
  listeners.get("pointerdown")?.({ button: 2 });
  draw("four");
  expect(shown()).toBe("four");
});
