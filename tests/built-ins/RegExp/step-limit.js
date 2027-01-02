/*---
description: The regular expression step budget grows with the subject length
features: [RegExp, Goccia]
---*/

// The step budget is 100 steps per code unit, at least 10,000,000. From
// 21,474,837 code units the product no longer fits in 32 bits: a range-checked
// build stopped with a fatal range check error, and an unchecked build used a
// wrapped budget of 10,000,000 steps. Goccia.RegExp.VM.Test pins the budget
// arithmetic on every target.
//
// This test needs a 21.5-million-code-unit subject and its decoded form, about
// 210 MB at peak, which a 32-bit process running parallel test workers cannot
// spare, so it runs on 64-bit targets only.
const is64Bit = typeof Goccia !== "undefined" &&
  ["x86_64", "aarch64", "powerpc64"].includes(Goccia.build.arch);

test.runIf(is64Bit)("a match needing more than ten million steps succeeds on a subject of 21,474,837 code units or more", () => {
  const block = "a".repeat(1000);
  const subject = block.repeat(13000) + "b" + block.repeat(8475);
  // About 54 steps per 50 code units, so reaching the "b" at index 13,000,000
  // takes about 14 million steps.
  const pattern = new RegExp("(?:" + "a".repeat(50) + ")*b", "y");

  expect(subject.length).toBe(21475001);
  expect(pattern.test(subject)).toBe(true);
  expect(pattern.lastIndex).toBe(13000001);
  // The VM keeps the decoded form of the last subject; a match on a short
  // subject releases it.
  expect(/a/.test("a")).toBe(true);
});

test("what a greedy loop passes on its way back counts toward the limit", () => {
  // The limit is 10,240,000 steps here. Each alternative scans the text to its end and back: one step per 16 code
  // units, so 12,800 steps, and a few more. The last of 800 passes the limit on its way back.
  const pattern = (count, alternative) => new RegExp("^(?:" + Array(count).fill(alternative).join("|") + ")");
  const text = "a".repeat(102400);
  const message = "Maximum regular expression step count exceeded";
  expect(pattern(799, ".*b").test(text)).toBe(false);
  expect(() => pattern(800, ".*b").test(text)).toThrow(Error);
  expect(() => pattern(800, ".*b").test(text)).toThrow(message);
  // here it goes back from a place where what follows failed
  expect(pattern(799, ".*b[cd]").test(text + "b")).toBe(false);
  expect(() => pattern(800, ".*b[cd]").test(text + "b")).toThrow(Error);
  expect(() => pattern(800, ".*b[cd]").test(text + "b")).toThrow(message);
});

test("a greedy loop that knows where to go back to does not meet the limit sooner", () => {
  // Taking a character and going back to it count three steps together, as one that goes back to every character does.
  // At four, the last two of these 18 alternatives passed the limit of 10,240,000.
  const pattern = new RegExp("^(?:" + Array(18).fill("[\\w\\u0100-\\uffff]*[\\u0100-\\uffff]x").join("|") + ")");
  expect(pattern.test("\u0100".repeat(102400))).toBe(false);
});

test("a text compared in vain on a greedy loop's way back counts no more than going back to that character did", () => {
  const text = "a".repeat(102400);
  const pattern = (alternative) => new RegExp("^(?:" + Array(18).fill(alternative).join("|") + ")");
  // An assertion before the text fails first, so the text was not read. Counted by its length, these passed the limit
  // of 10,240,000.
  expect(pattern(".*\\b" + "a".repeat(31) + "b").test(text)).toBe(false);
  expect(pattern(".*(?!a)" + "a".repeat(31) + "b").test(text)).toBe(false);
  // Every run ends at the same place, and what follows was already tried at each of its characters.
  expect(new RegExp("^(?:(?:a.*\\b" + "a".repeat(31) + "b)?a)*$").test("a".repeat(2000))).toBe(true);
  // A surrogate pair is one character: this takes 9,800,000 of 10,000,000 steps.
  expect(new RegExp("^(?:(?:\\S*\\u0101x)?[^])*$", "u").test("\u{1F600}".repeat(2560))).toBe(true);
});

test("a text that what follows a greedy loop starts with counts toward the limit where it is compared", () => {
  // The text almost stands at every character, so each way back compares it there. Without a step for that, this took
  // seconds.
  const pattern = new RegExp("^(?:(?:a.*" + "a".repeat(30) + "b)?a)*$");
  const text = "a".repeat(10000);
  expect(() => pattern.test(text)).toThrow(Error);
  expect(() => pattern.test(text)).toThrow("Maximum regular expression step count exceeded");
});
