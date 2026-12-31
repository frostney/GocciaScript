// macOS: AppKit, through the Objective-C runtime.
const objc = FFI.open("/usr/lib/libobjc.A.dylib");
FFI.open("/System/Library/Frameworks/AppKit.framework/AppKit");

const getClass = objc.bind("objc_getClass", { args: ["utf8string"], returns: "pointer" });
const selector = objc.bind("sel_registerName", { args: ["utf8string"], returns: "pointer" });
const Rect = FFI.struct({ x: "f64", y: "f64", width: "f64", height: "f64" });

// [target name:value …] in Objective-C. Every method is called through the one function objc_msgSend.
const methods = new Map();
const send = (target, name: string, types = [], values = [], returns = "pointer") => {
  if (!methods.has(name)) {
    methods.set(name, objc.bind("objc_msgSend", { args: ["pointer", "pointer", ...types], returns }));
  }
  return methods.get(name)(target, selector(name), ...values);
};
const make = (name: string) => send(send(getClass(name), "alloc"), "init");
const nsString = (text: string) => send(getClass("NSMutableString"), "stringWithUTF8String:", ["utf8string"], [text]);

// One Objective-C object hears of every press and letter; the control's tag says whose it is.
const listeners = [];
const Action = FFI.callback({ args: ["pointer", "pointer", "pointer"], returns: "void" });
const listenerOf = (control) => listeners[Number(send(control, "tag", [], [], "i64"))];
const onPress = Action.create((self, name, button) => listenerOf(button)());
const onInput = Action.create((self, name, notification) => {
  const field = send(notification, "object");
  listenerOf(field)(send(send(field, "stringValue"), "UTF8String", [], [], "utf8string"));
});
const onClose = Action.create(() => send(app, "terminate:", ["pointer"], [null], "void"));

const newClass = objc.bind("objc_allocateClassPair", { args: ["pointer", "utf8string", "u64"], returns: "pointer" });
const addMethod = objc.bind("class_addMethod", { args: ["pointer", "pointer", "pointer", "utf8string"], returns: "bool" });
const Listener = newClass(getClass("NSObject"), "Listener", 0);
addMethod(Listener, selector("press:"), onPress, "v@:@");
addMethod(Listener, selector("controlTextDidChange:"), onInput, "v@:@");
addMethod(Listener, selector("windowWillClose:"), onClose, "v@:@");
objc.bind("objc_registerClassPair", { args: ["pointer"], returns: "void" })(Listener);

const app = send(getClass("NSApplication"), "sharedApplication");
const listener = make("Listener");

const TITLED_WITH_CLOSE_AND_MINIMISE = 7;
const BUFFERED = 2;
const CENTRE = Goccia.build.arch === "x86_64" ? 2 : 1; // AppKit has another number for it on Intel.

export const openWindow = (title: string, width: number, height: number) => {
  const window = send(send(getClass("NSWindow"), "alloc"), "initWithContentRect:styleMask:backing:defer:",
    [Rect, "u64", "u64", "bool"], [Rect.create({ x: 0, y: 0, width, height }), TITLED_WITH_CLOSE_AND_MINIMISE, BUFFERED, false]);
  send(window, "setTitle:", ["pointer"], [nsString(title)], "void");
  send(window, "setDelegate:", ["pointer"], [listener], "void");
  const content = send(window, "contentView");

  const setText = ({ view, setter }, text: string) => send(view, setter, ["pointer"], [nsString(text)], "void");
  return {
    setText,
    add({ kind, text, isLarge }, place, onEvent) {
      const view = make(kind === "button" ? "NSButton" : "NSTextField");
      const tall = isLarge ? 26 : { button: 30, field: 24, label: 18 }[kind];
      const y = height - place.y - (place.height + tall) / 2; // AppKit counts from below.
      send(view, "setFrame:", [Rect], [Rect.create({ ...place, y, height: tall })], "void");
      send(view, "setTag:", ["i64"], [listeners.push(onEvent) - 1], "void");
      if (kind === "button") {
        send(view, "setBezelStyle:", ["u64"], [1], "void");
        send(view, "setTarget:", ["pointer"], [listener], "void");
        send(view, "setAction:", ["pointer"], [selector("press:")], "void");
      } else {
        send(view, "setDelegate:", ["pointer"], [listener], "void");
      }
      if (kind === "label") {
        for (const name of ["setEditable:", "setBezeled:", "setDrawsBackground:"]) send(view, name, ["bool"], [false], "void");
        send(view, "setAlignment:", ["i64"], [CENTRE], "void");
        send(view, "setFont:", ["pointer"], [send(getClass("NSFont"), "systemFontOfSize:", ["f64"], [isLarge ? 18 : 13])], "void");
      }
      send(content, "addSubview:", ["pointer"], [view], "void");
      const handle = { view, setter: kind === "button" ? "setTitle:" : "setStringValue:" };
      setText(handle, text);
      return handle;
    },
    run() {
      send(app, "setActivationPolicy:", ["i64"], [0], "bool");
      send(window, "center", [], [], "void");
      send(window, "makeKeyAndOrderFront:", ["pointer"], [null], "void");
      send(app, "activateIgnoringOtherApps:", ["bool"], [true], "void");
      send(app, "run", [], [], "void");
    },
  };
};
