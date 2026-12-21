interface I {
  label(): string;
}

export const decoratedNames: Array<string | undefined> = [];

const record = <T extends new (...args: unknown[]) => object>(
  value: T,
  context: { name?: string },
): T => {
  decoratedNames.push(context.name);
  return value;
};

@record
export default class implements I {
  label(): string {
    return "decorated";
  }
}
