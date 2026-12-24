// What the tests of a pending assertion beside a script's Promise built-ins share (#3338, #3348).

// what a pending assertion settled with: its message when it rejected, "passed" otherwise
export const outcome = async (assertion) => {
  try {
    await assertion;
    return "passed";
  } catch (e) {
    return e.message;
  }
};

// a species whose Promises answer "forged" to every then, and never settle
export class Forged {
  constructor(executor) {
    executor(() => {}, () => {});
  }
  then(onFulfilled) {
    onFulfilled("forged");
  }
}
