const createElement = (tag, props, ...children) => ({ tag, children });
const Fragment = "fragment";

export default <T>(value: T) => <b>{value}</b>;
