/** Compiled modules by URL, for the browser runner's worker: each URL is
 *  compiled once and shared by every run, and a load that failed is
 *  forgotten, so the next run tries again instead of failing for good. */
export function createModuleCache(
  compile: (url: string) => Promise<WebAssembly.Module>,
): (url: string) => Promise<WebAssembly.Module> {
  const modules = new Map<string, Promise<WebAssembly.Module>>();
  return (url) => {
    let pending = modules.get(url);
    if (!pending) {
      pending = compile(url);
      modules.set(url, pending);
      pending.catch(() => {
        if (modules.get(url) === pending) modules.delete(url);
      });
    }
    return pending;
  };
}
