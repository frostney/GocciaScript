/*---
description: Assignment that adds a property fails on a non-extensible object under an instruction budget
features: [Object.freeze, Object.seal, Object.preventExtensions, Object.defineProperty]
---*/

// The instruction budget in this directory's goccia.json makes the engine run
// every instruction in its counting interpreter, which keeps add-transition
// caches of its own. The cases are the ones the default tiers run.
import "../assignment-non-extensible-receiver.js";
