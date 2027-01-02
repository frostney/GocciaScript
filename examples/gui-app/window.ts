// A window with the controls of the system that the program runs on. Each file calls the
// system's own C functions, so there is nothing to compile.
export const { openWindow } = await match (Goccia.build.os) {
  "darwin": import("./window.macos.ts");
  "windows": import("./window.windows.ts");
  default: import("./window.linux.ts");
};
