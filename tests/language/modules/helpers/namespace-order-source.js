// Export names that start with an ASCII letter, with a character above U+FFFF (a surrogate pair in UTF-16) and with
// one in U+E000 to U+FFFF, declared in neither order of the two.
const privateUse = "private use";
const emoji = "emoji";
const replacement = "replacement";

export const ｆ = "fullwidth";
export const 𝒳 = "script x";
export const a = "ascii";
export const z = "last ascii";
export { privateUse as "\uE000", emoji as "😀", replacement as "\uFFFD!" };
