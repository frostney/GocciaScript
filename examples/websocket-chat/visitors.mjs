// Two visitors, for a try without a browser: node visitors.mjs
const enter = (name) => {
  const socket = new WebSocket(`ws://127.0.0.1:8788/?name=${name}`);
  const seen = [];
  socket.onerror = () => {
    console.error("The chat does not answer. Start it first: GocciaRunner chat.ts --allow-ffi");
    process.exit(1);
  };
  socket.onmessage = ({ data }) => seen.push(data);
  const sees = async (text) => {
    while (!seen.includes(text)) await new Promise((resolve) => setTimeout(resolve, 5));
  };
  return { socket, seen, sees };
};

const ada = enter("Ada");
await ada.sees("Ada is here");
const bo = enter("Bo");
await ada.sees("Bo is here");

ada.socket.send("Is this served by GocciaScript?");
await bo.sees("Ada: Is this served by GocciaScript?");
bo.socket.send("Every byte of it 👋");
await ada.sees("Bo: Every byte of it 👋");
bo.socket.close();
await ada.sees("Bo left");

console.log(`Ada saw:\n  ${ada.seen.join("\n  ")}`);
ada.socket.close();
