export const decoratedNames = [];

const record = (value, context) => {
  decoratedNames.push(context.name);
};

export default @record class as {
  static label() {
    return as.name;
  }
}
export const localDecoratedAsName = as.name;
