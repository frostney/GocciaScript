const createElement = (tag: string, props: object, ...children: string[]) => ({ tag, children });

export default <T extends string>(value: T) => <b>{value}</b>;
