import * as dependency from "./after-failed-link-dependency.js";
import defer * as deferred from "./after-failed-link-deferred.js";
import * as self from "./after-failed-link-target.js";

export * as dependencyNamespace from "./after-failed-link-dependency.js";
export const own = "own";
export const readDependency = () => dependency.value;
export const readDeferred = () => deferred.value;
export const selfNamespace = self;
