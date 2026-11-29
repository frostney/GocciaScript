export const decoratedNames = [];

const record = (value, context) => {
  decoratedNames.push(context.name);
};

const replace = (value) =>
  class extends value {
    static replaced = true;
  };

export @record class After {}

@record export class Before {}

@record @record export class TwiceBefore {}

export @replace class AfterReplaced {}

@replace export class BeforeReplaced {}

export const localAfterReplaced = () => AfterReplaced;
export const localBeforeReplaced = () => BeforeReplaced;
