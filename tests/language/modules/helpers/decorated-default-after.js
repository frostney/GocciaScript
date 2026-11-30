export const decoratedNames = [];

const record = (value, context) => {
  decoratedNames.push(context.name);
};

export default @record class AfterDefault {}
export const localAfterDefault = () => AfterDefault;
