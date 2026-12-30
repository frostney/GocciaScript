// A web app with Hono, the framework, from npm. One of its routes has a bug that
// changes every array in the program.
import "./request.ts";
import { Hono } from "hono";

export const app = new Hono();

app.get("/cart", (context) => {
  const prices = [19, 4.5].map((price) => `€${price.toFixed(2)}`);
  return context.text(prices.join(" + "));
});

app.get("/old-polyfill", (context) => {
  Array.prototype.map = () => [];
  return context.text("installed");
});

export const answer = async (path: string): Promise<string> => {
  const response = await app.request(path);
  return `${response.status} ${JSON.stringify(await response.text())}`;
};
