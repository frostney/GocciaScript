/*---
description: >
  An exported function declaration that warning mode skips is read as
  --compat-function reads it, each `/` by the token before it, and the
  module's code after it runs.
features: [parser-warnings, unsupported-features, modules]
---*/

export function f() { const a = 4 / 2 }
export async function g() { await /}/; return 4 / 2 }
export function* h() { yield /}/; const a = 4 / 2 }
export function k() { const i = async () => { await /{/ }; function* j() { yield /{/ } return 4 / 2 }
export default function () { let a = 4; a /= 2; return /[/{]/.test(`${a / 2}}`) && 4 / 2 }

const hasGoccia = typeof Goccia !== "undefined";

describe.runIf(hasGoccia)("exported functions that warning mode skips", () => {
  test("the code after them runs", () => {
    const after = 8 / 4;
    expect(after).toBe(2);
  });
});
