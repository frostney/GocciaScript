export const decoratedNames = [];

const replace = (value, context) => {
  decoratedNames.push(context.name);
  return class extends value {
    static replaced = true;
  };
};

@replace export default class BeforeDefault {}
export const localBeforeDefault = () => BeforeDefault;
