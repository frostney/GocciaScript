// A static typed JSON import of a malformed file that nothing else imports:
// its parse failure names this specifier
// (tests/language/modules/data-module-parse-errors.js).
import value from "./malformed-typed-json-module.json" with { type: "json" };

export default value;
