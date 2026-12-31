// The window as HTML, for gocciascript.dev, where a program cannot open one. The page runs the
// program again after each click, with everything that has happened so far in events.json.
import events from "./events.json" with { type: "json" };

const escape = (text: string) => text.replace(/[&<>"]/g, (letter) => `&#${letter.charCodeAt(0)};`);

const STYLE = `
  body { margin: 0; padding: 16px; min-height: calc(100vh - 32px); display: grid; align-items: center; font: 15px system-ui; color: #222 }
  main { width: 100%; margin: auto; border: 1px solid #bbb; border-radius: 10px; background: #f6f6f6; box-shadow: 0 6px 24px #0003 }
  header { padding: 7px; text-align: center; font-weight: 600; border-bottom: 1px solid #ddd }
  section { position: relative }
  section > * { position: absolute; box-sizing: border-box; font: inherit }
  button { padding: 0; border: 1px solid #ccc; border-radius: 6px; background: #fff }
  button:active { background: #ddd }
  input { border: 1px solid #bbb; border-radius: 4px; padding: 0 8px }
  label, span { display: grid; place-items: center }
  .large { font-size: 21px }`;

export const openWindow = (title: string, width: number, height: number) => {
  const controls = [];

  const draw = ({ kind, text, isLarge, place, id }, index: number) => {
    // A phone is narrower than the window, so the places across are in per cent of its width.
    const [left, share] = [place.x, place.width].map((size) => (size / width) * 100);
    const style = `style="left:${left}%;top:${place.y}px;width:${share}%;height:${place.height}px"`;
    const event = `id="${id}" data-event="${escape(JSON.stringify({ id }))}"`;
    if (kind === "field") return `<input ${style} ${event} value="${escape(text)}">`;
    if (kind === "button") return `<button ${style} ${event}>${escape(text)}</button>`;
    const next = controls[index + 1]; // A label in front of a field is its name.
    const [tag, about] = next?.kind === "field" ? ["label", `for="${next.id}"`] : ["span", ""];
    return `<${tag} ${about} ${style} class="${isLarge ? "large" : ""}">${escape(text)}</${tag}>`;
  };

  return {
    setText: (control, text: string) => {
      control.text = text;
    },
    add(control, place, onEvent) {
      const added = { ...control, place, onEvent, id: `control-${controls.length}` };
      controls.push(added);
      return added;
    },
    run() {
      for (const { id, value } of events) {
        const control = controls.find((one) => one.id === id);
        control.text = value ?? control.text;
        control.onEvent(value);
      }
      const inside = controls.map(draw).join("");
      const html = `<style>${STYLE}</style><main style="max-width:${width}px"><header>${escape(title)}</header><section style="height:${height}px">${inside}</section></main>`;
      console.log(`@page ${JSON.stringify({ html })}`);
    },
  };
};
