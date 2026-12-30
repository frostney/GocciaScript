import { defineSandbox } from "eve/sandbox";
import { GocciaSandbox } from "gocciascript/eve";

export const environment = GocciaSandbox.environment({
  timeoutMs: 1000,
  // scripts/test.ts starts the site
  allowNet: [process.env.SITE_HOST ?? "127.0.0.1:9"],
  functions: {
    shout: async (text: string) => {
      await new Promise((resolve) => setTimeout(resolve, 10));
      return text.toUpperCase();
    },
  },
  modules: { "app:orders": { list: () => ["order 7"] } },
});
export default defineSandbox(() => environment.open());
