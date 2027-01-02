// Windows: User32, the controls that Windows has always had.
const user32 = FFI.open("user32.dll");
const gdi32 = FFI.open("gdi32.dll");
const functions = new Map();
const call = (name: string, types = [], values = [], returns = "i32", library = user32) => {
  if (!functions.has(name)) functions.set(name, library.bind(name, { args: types, returns }));
  return functions.get(name)(...values);
};

// Windows wants text as UTF-16, with a 0 at its end.
const wide = (text: string) => Uint16Array.from({ length: text.length + 1 }, (_, index) => text.charCodeAt(index) || 0);

const [CAPTION, CLOSE_BUTTON, MINIMISE_BUTTON] = [0xc00000, 0x80000, 0x20000];
const [CHILD, VISIBLE, TAB_STOP] = [0x40000000, 0x10000000, 0x10000];
const KINDS = {
  button: { name: "BUTTON", style: TAB_STOP, border: 0 },
  field: { name: "EDIT", style: TAB_STOP | 0x80, border: 0x200 }, // It scrolls when the text is too long.
  label: { name: "STATIC", style: 0x201, border: 0 }, // Centred, both ways.
};
const [WM_CLOSE, WM_SETFONT, WM_COMMAND] = [0x10, 0x30, 0x111];
const [CLICKED, CHANGED] = [0, 0x300];
const FIRST_ID = 100;

const WINDOW_PROCEDURE = -4;
const DEFAULT_PLACE = -0x80000000;
const Rect = FFI.struct({ left: "i32", top: "i32", right: "i32", bottom: "i32" });
const Message = FFI.struct({ window: "pointer", message: "u32", wide: "u64", long: "i64", time: "u32", x: "i32", y: "i32" });
const Procedure = FFI.callback({ args: ["pointer", "u32", "u64", "i64"], returns: "i64" });

const create = (kind: string, text: string, style: number, border: number, [x, y, width, height], parent, id: number) =>
  call("CreateWindowExW",
    ["u32", "pointer", "pointer", "u32", "i32", "i32", "i32", "i32", "pointer", "u64", "pointer", "pointer"],
    [border, wide(kind), wide(text), style, x, y, width, height, parent, id, null, null], "pointer");

// Buttons look as they did in 1995 until a program asks for newer ones. A program asks with a manifest,
// and Windows has one that fits in shell32.dll, as number 124.
const Manifest = FFI.struct({
  size: "u32", flags: "u32", source: "pointer", processor: "u16", language: "u16", folder: "pointer", number: "u64",
  application: "pointer", library: "pointer",
});
const useNewControls = () => {
  const [kernel32, shlwapi, comctl32] = ["kernel32.dll", "shlwapi.dll", "comctl32.dll"].map((name) => FFI.open(name));
  const folder = new Uint16Array(260);
  call("GetSystemDirectoryW", ["pointer", "u32"], [folder, folder.length], "u32", kernel32);
  const [source, copy] = [wide("shell32.dll"), folder].map((text) =>
    call("StrDupW", ["pointer"], [text], "pointer", shlwapi));
  const manifest = Manifest.create({ size: Manifest.size, flags: 4 | 8, source, folder: copy, number: 124 });
  const context = call("CreateActCtxW", ["pointer"], [manifest], "pointer", kernel32);
  call("ActivateActCtx", ["pointer", "pointer"], [context, new Uint32Array(2)], "bool", kernel32);
  call("InitCommonControls", [], [], "void", comctl32);
};

export const openWindow = (title: string, width: number, height: number) => {
  useNewControls();
  call("SetProcessDPIAware");
  const scale = call("GetDpiForSystem", [], [], "u32") / 96; // 1.5 on a screen set to 150 %.
  const scaled = (...sizes) => sizes.map((size) => Math.round(size * scale));
  const fontOf = (size: number) =>
    call("CreateFontW", [...Array(5).fill("i32"), ...Array(8).fill("u32"), "pointer"],
      [-Math.round(size * scale), 0, 0, 0, 400, 0, 0, 0, 1, 0, 0, 5, 0, wide("Segoe UI")], "pointer", gdi32);
  const [normal, large] = [fontOf(15), fontOf(21)];

  const style = CAPTION | CLOSE_BUTTON | MINIMISE_BUTTON;
  const [right, bottom] = scaled(width, height);
  const frame = Rect.create({ left: 0, top: 0, right, bottom });
  call("AdjustWindowRect", ["pointer", "u32", "bool"], [frame, style, false]); // Adds the title and the edges.
  const size = [frame.right - frame.left, frame.bottom - frame.top];
  const window = create("#32770", title, style, 0, [DEFAULT_PLACE, DEFAULT_PLACE, ...size], null, 0);
  if (window.isNull) throw new Error("Windows didn't open the window");

  const listeners = [];
  const textOf = (control) => {
    const text = new Uint16Array(call("GetWindowTextLengthW", ["pointer"], [control]) + 1);
    call("GetWindowTextW", ["pointer", "pointer", "i32"], [control, text, text.length]);
    return String.fromCharCode(...text.subarray(0, -1));
  };

  // Windows calls this for everything that happens to the window. What is not ours goes on to it.
  const procedure = Procedure.create((target, message, wideValue, longValue) => {
    const [id, event] = [Number(wideValue) % 0x10000, Math.floor(Number(wideValue) / 0x10000)];
    const listener = listeners[id - FIRST_ID];
    if (message === WM_CLOSE) call("PostQuitMessage", ["i32"], [0], "void");
    if (message === WM_COMMAND && listener?.kind === "button" && event === CLICKED) listener.onEvent();
    if (message === WM_COMMAND && listener?.kind === "field" && event === CHANGED) listener.onEvent(textOf(listener.control));
    return call("CallWindowProcW", ["pointer", "pointer", "u32", "u64", "i64"],
      [standard, target, message, wideValue, longValue], "i64");
  });
  const standard = call("SetWindowLongPtrW", ["pointer", "i32", "pointer"], [window, WINDOW_PROCEDURE, procedure], "pointer");

  return {
    setText: (control, text: string) => call("SetWindowTextW", ["pointer", "pointer"], [control, wide(text)]),
    add({ kind, text, isLarge }, place, onEvent) {
      const { name, style, border } = KINDS[kind];
      const height = kind === "field" ? 24 : place.height; // Its text is at the top, so it is no taller than that.
      const y = place.y + (place.height - height) / 2;
      const id = FIRST_ID + listeners.length;
      const control = create(name, text, CHILD | VISIBLE | style, border,
        scaled(place.x, y, place.width, height), window, id);
      call("SendMessageW", ["pointer", "u32", "pointer", "i64"], [control, WM_SETFONT, isLarge ? large : normal, 1], "i64");
      listeners.push({ kind, control, onEvent });
      return control;
    },
    run() {
      call("ShowWindow", ["pointer", "i32"], [window, 1]);
      const message = Message.create({});
      while (call("GetMessageW", ["pointer", "pointer", "u32", "u32"], [message, null, 0, 0]) > 0) {
        if (call("IsDialogMessageW", ["pointer", "pointer"], [window, message])) continue; // The Tab key, for one.
        call("TranslateMessage", ["pointer"], [message]);
        call("DispatchMessageW", ["pointer"], [message], "i64");
      }
    },
  };
};
