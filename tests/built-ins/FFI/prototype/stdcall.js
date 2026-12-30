// On 32-bit Windows these two functions remove their own arguments from the
// stack, as every Windows API function does. Elsewhere they are plain ones.
describe("FFILibrary.prototype.bind (functions that remove their own arguments)", () => {
  const lib = FFI.open("./fixtures/ffi/libfixture" + FFI.suffix);
  afterAll(() => lib.close());

  const digits = lib.bind("ffi_stdcall_digits", {
    args: ["i32", "i32", "i32"],
    returns: "i32",
  });
  const scale = lib.bind("ffi_stdcall_scale", {
    args: ["f64", "i32"],
    returns: "f64",
  });

  test("returns the function's result", () => {
    expect(digits(1, 2, 3)).toBe(123);
    expect(scale(2.5, 4)).toBe(10);
  });

  test("keeps the stack in place over many calls", () => {
    const results = Array.from({ length: 1000 }, (_, index) => digits(index, 2, 3));
    expect(results[0]).toBe(23);
    expect(results[999]).toBe(99923);
  });

  test("mixes with functions whose caller removes the arguments", () => {
    const add = lib.bind("add_i32", { args: ["i32", "i32"], returns: "i32" });
    expect(add(digits(1, 2, 3), add(digits(4, 5, 6), 1))).toBe(580);
  });
});
