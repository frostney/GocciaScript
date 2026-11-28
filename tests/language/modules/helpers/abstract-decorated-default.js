const record = (value, context) => {
  decoratedNames.push(context.name);
};

export const decoratedNames = [];

export default @record abstract class Decorated {
  abstract name: string;
}
