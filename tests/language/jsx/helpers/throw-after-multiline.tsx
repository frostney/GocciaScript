const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => ({ tag, props, children });
const pad = <a>
  hello
  world
</a>;
export const throwFromTsx = (): never => { throw new Error("from-tsx-helper"); };
