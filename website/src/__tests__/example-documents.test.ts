import { expect, test } from "bun:test";
import { linkedFile, visitorDocument } from "@/lib/example-documents";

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

test("a visitor's name cannot end the script that carries it", () => {
  const html = visitorDocument("<p autofocus>Hi</p>", "</script><b>");
  expect(html.split("</script>")).toHaveLength(2);
  expect(html).toEndWith("<p>Hi</p>");
});
