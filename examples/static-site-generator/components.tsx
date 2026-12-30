// What the posts and the pages are made of.
import { createElement, Html } from "./jsx-runtime.ts";
import { language, title as siteTitle } from "./site.toml";

const longDate = new Intl.DateTimeFormat(language, { dateStyle: "long", timeZone: "UTC" });
export const Day = ({ children }) => <time>{longDate.format(new Date(children))}</time>;

export const Page = ({ title, children }) => (
  <html lang={language}>
    <head>
      <meta charset="utf-8" />
      <title>{title}</title>
      <style>{new Html("body { font: 18px/1.6 Georgia; max-width: 36rem; margin: auto; padding: 1rem } td { padding-right: 2rem }")}</style>
    </head>
    <body>
      <header><a href="index.html">{siteTitle}</a></header>
      <main>{children}</main>
    </body>
  </html>
);

// Bakers count every ingredient as a share of the flour.
export const Recipe = ({ grams: { flour, ...others } }) => (
  <table>
    {Object.entries({ flour, ...others }).map(([name, weight]) => (
      <tr><td>{name}</td><td>{Math.round(10 * weight) / 10} g</td><td>{Math.round((1000 * weight) / flour) / 10}%</td></tr>
    ))}
  </table>
);
