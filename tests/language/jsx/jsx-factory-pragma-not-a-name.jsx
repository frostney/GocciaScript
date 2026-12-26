/* @jsxFactory h),(globalThis.pragmaEscapeRan=1),(h */
/* @jsxFragment F),(globalThis.pragmaEscapeRan=2),(F */
/*---
description: A @jsxFactory or @jsxFragment pragma whose value is not a name or names joined by dots is ignored, so its text never runs
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("Fragment");
const h = () => "custom factory";

test("an element is made by createElement and the pragma's text does not run", () => {
  let el;
  el = (<div>a</div>);
  expect(el.tag).toBe("div");
  expect(globalThis.pragmaEscapeRan).toBeUndefined();
});

test("a fragment is made with Fragment and the pragma's text does not run", () => {
  let el;
  el = (<>b</>);
  expect(el.tag).toBe(Fragment);
  expect(globalThis.pragmaEscapeRan).toBeUndefined();
});
