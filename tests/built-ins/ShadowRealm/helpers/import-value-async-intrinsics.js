// Fixture module for the ShadowRealm tests: it has a top-level await, and it
// answers what Promise.any rejects with in the realm it is evaluated in.
export const awaited = await Promise.resolve("awaited");

let reason;
try {
  await Promise.any([Promise.reject("only")]);
} catch (error) {
  reason = error;
}

export const rejectsWithOwnAggregateError = Object.getPrototypeOf(reason) === AggregateError.prototype;
