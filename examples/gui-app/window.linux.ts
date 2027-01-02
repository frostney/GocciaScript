// Linux: GTK 4.
const gtk = FFI.open("libgtk-4.so.1");
const functions = new Map();
const call = (name: string, types = [], values = [], returns = "void") => {
  if (!functions.has(name)) functions.set(name, gtk.bind(name, { args: types, returns }));
  return functions.get(name)(...values);
};

const Handler = FFI.callback({ args: ["pointer", "pointer"], returns: "bool" });
const when = (widget, signal: string, react: () => void) => {
  const handler = Handler.create(() => {
    react();
    return false; // GTK goes on with what it does by itself.
  });
  call("g_signal_connect_data", ["pointer", "utf8string", "pointer", "pointer", "pointer", "u32"],
    [widget, signal, handler, null, null, 0], "u64");
};

const KINDS = {
  button: { create: "gtk_button_new", setText: "gtk_button_set_label", signal: "clicked" },
  field: { create: "gtk_entry_new", setText: "gtk_editable_set_text", signal: "changed" },
  label: { create: "gtk_label_new", setText: "gtk_label_set_text" },
};

export const openWindow = (title: string, width: number, height: number) => {
  call("gtk_init");
  const window = call("gtk_window_new", [], [], "pointer");
  call("gtk_window_set_title", ["pointer", "utf8string"], [window, title]);
  call("gtk_window_set_default_size", ["pointer", "i32", "i32"], [window, width, height]);
  call("gtk_window_set_resizable", ["pointer", "bool"], [window, false]);
  const content = call("gtk_fixed_new", [], [], "pointer");
  call("gtk_widget_set_size_request", ["pointer", "i32", "i32"], [content, width, height]);
  call("gtk_window_set_child", ["pointer", "pointer"], [window, content]);

  const setText = ({ widget, kind }, text: string) =>
    call(KINDS[kind].setText, ["pointer", "utf8string"], [widget, text]);
  return {
    setText,
    add({ kind, text, isLarge }, { x, y, width, height }, onEvent) {
      const { create, signal } = KINDS[kind];
      const widget = call(create, kind === "label" ? ["pointer"] : [], kind === "label" ? [null] : [], "pointer");
      call("gtk_widget_set_size_request", ["pointer", "i32", "i32"], [widget, Math.round(width), Math.round(height)]);
      call("gtk_fixed_put", ["pointer", "pointer", "f64", "f64"], [content, widget, x, y]);
      if (isLarge) call("gtk_widget_add_css_class", ["pointer", "utf8string"], [widget, "title-3"]);
      setText({ widget, kind }, text);
      if (signal) {
        when(widget, signal, () =>
          onEvent(kind === "field" ? call("gtk_editable_get_text", ["pointer"], [widget], "utf8string") : undefined));
      }
      return { widget, kind };
    },
    run() {
      const loop = call("g_main_loop_new", ["pointer", "bool"], [null, false], "pointer");
      when(window, "close-request", () => call("g_main_loop_quit", ["pointer"], [loop]));
      call("gtk_window_present", ["pointer"], [window]);
      call("g_main_loop_run", ["pointer"], [loop]);
    },
  };
};
