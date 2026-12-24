const createElement = (tag, props, ...children) => ({ tag, props, children });
const pad = <a>
  hello
  world
</a>;
export const throwFromJsx = () => { throw new Error("from-jsx-helper"); };
