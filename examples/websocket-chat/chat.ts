import page from "./page.html" with { type: "text" };
import { serve } from "./http.ts";
import { upgrade } from "./websocket.ts";

const PORT = 8788;
const room = new Set();
const sayToAll = (text: string) => {
  for (const visitor of room) visitor.send(text);
};

const join = async (visitor, name: string) => {
  room.add(visitor);
  sayToAll(`${name} is here`);
  for await (const text of visitor) sayToAll(`${name}: ${text}`);
  room.delete(visitor);
  sayToAll(`${name} left`);
};

serve(PORT, (request, socket) => {
  if (request.headers.get("upgrade") !== "websocket") {
    return new Response(page, { headers: { "content-type": "text/html; charset=utf-8" } });
  }
  const name = new URL(request.url).searchParams.get("name") ?? "Somebody";
  join(upgrade(request, socket), name);
});
console.log(`http://localhost:${PORT}`);
