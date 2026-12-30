// A link shortener with Hono, the web framework, straight from npm.
import { Hono } from "hono";
import { serve } from "./http.ts";

const PORT = 8787;
const links = new Map();

const app = new Hono();

app.post("/links", async (context) => {
  const { url } = await context.req.json();
  if (!URL.canParse(url)) return context.json({ error: "That is not a URL" }, 400);

  const id = (links.size + 1).toString(36).padStart(3, "0");
  links.set(id, url);
  return context.json({ short: `http://localhost:${PORT}/${id}` }, 201);
});

app.get("/:id", (context) => {
  const url = links.get(context.req.param("id"));
  return url ? context.redirect(url) : context.text("No such link\n", 404);
});

serve(PORT, app.fetch);
console.log(`http://localhost:${PORT}`);
