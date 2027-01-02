import { expect, test } from "bun:test";
import {
  linkedFile,
  linkedPath,
  visitorDocument,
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
