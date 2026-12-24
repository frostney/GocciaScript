/*---
description: The Math functions that round their result give the same bits on every platform
features: [Math]
---*/

// The engine computes them itself (FdLibm, Goccia.NumberExponentiation), never with the platform's C library. For
// most of these arguments glibc's result differs in the last bit. Another engine may round differently.
describe.runIf(typeof Goccia !== "undefined")("Math gives the same bits on every platform", () => {
  test.each([
    ["sin", [[-1.319, -0.9684664403504657], [1.007, 0.8452324541068216], [-7.464, -0.9249160422514553]]],
    ["cos", [[-8.487, -0.5915809933082505], [7.615, 0.23671332574818008], [1e22, 0.523214785395139]]],
    ["tan", [[2.2, -1.3738230567687948], [-5.756, 0.5821422545368495], [2.217, -1.3258531460065117]]],
    ["asin", [[0.5498, 0.5821247830106759], [-0.9051, -1.1316148466267335], [-0.8035, -0.9331514483659253]]],
    ["acos", [[-0.4511, 2.038793812187107], [0.2492, 1.31894222008088], [-0.162, 1.7335134161828516]]],
    ["atan", [[-3.608, -1.300421362474423], [-3.475, -1.290597334841046], [3.272, 1.2741884020659184]]],
    ["exp", [[-1.58, 0.20597509820488347], [3.643, 38.20628382038237], [-0.3331, 0.7166985207200149]]],
    ["log", [[3.025, 1.1069110914828046], [13.55, 2.6063865473257097], [37.09, 3.6133473915014998]]],
    ["log2", [[1.225, 0.292781749227846], [12.79, 3.676944359106912], [47.62, 5.573495715495609]]],
    ["log10", [[7.825, 0.8934843462184862], [1.429, 0.15503222879097026], [27.81, 1.4442009888641596]]],
    ["cbrt", [[4.925, 1.701382957697558], [44.91, 3.5545204596867648], [29.42, 3.0870776684700556]]],
    ["log1p", [[2.223, 1.1703126028333009], [0.3839, 0.3249056002497475]]],
    ["expm1", [[3.939, 50.36720839995942], [0.4404, 0.553328425631882], [0.3543, 0.42518267715622765]]],
    ["cosh", [[-4.444, 42.56323469711761], [-3.972, 26.554720832544586], [3.594, 18.203395323633753]]],
    ["sinh", [[-1.867, -3.157136975598033], [0.3733, 0.38203068311205796], [-3.266, -13.08407271949651]]],
    ["tanh", [[0.1288, 0.12809245478360448], [0.1348, 0.13398940582891605]]],
    ["acosh", [[11.76, 3.156038505732102], [6.512, 2.560845610259653], [3.824, 2.016891919999292]]],
    ["asinh", [[-3.74, -2.0296447824661916], [-3.041, -1.8313326733381645], [-4.287, -2.1620678579755674]]],
    ["atanh", [[0.2111, 0.21432237321298045], [-0.1621, -0.1635426153047936], [0.1942, 0.1966981056778226]]],
  ])("Math.%s", (name, results) => {
    for (const [x, expected] of results) expect(Math[name](x)).toBe(expected);
  });

  test("Math.atan2, Math.hypot and **", () => {
    expect(Math.atan2(3.64, 8.63)).toBe(0.3991439174389144);
    expect(Math.atan2(6.237, -5.076)).toBe(2.253927213737197);
    expect(Math.hypot(8.151, -6.072)).toBe(10.164053571287393);
    expect(Math.hypot(3.772, 8.498)).toBe(9.297525907465921);
    expect(6.927 ** 4.288).toBe(4020.2935448154512);
    expect(0.1776 ** -1.709).toBe(19.173525654566248);
  });

  // every function over 1,000 arguments: a quarter each of any finite double, -1 to 1, -100 to 100 and -1000 to 1000.
  // The checksum is FNV-1a over the results' two 32-bit words
  const words = new Uint32Array(2), view = new DataView(words.buffer);
  let seed = 1;
  const word = () => { seed = (Math.imul(seed, 1664525) + 1013904223) | 0; return (seed ^ (seed >>> 15)) >>> 0; };
  const anyDouble = () => {
    view.setUint32(0, word());
    view.setUint32(4, word());
    const value = view.getFloat64(0);
    return Number.isFinite(value) ? value : 1e300;
  };
  const upTo = (limit) => (word() / 4294967296 - 0.5) * 2 * limit;
  const values = Array.from({ length: 1000 }, (_, i) => [anyDouble(), upTo(1), upTo(100), upTo(1000)][i % 4]);
  const checksum = (compute) => values.reduce((sum, x, i) => {
    const result = compute(x, values[(i + 7) % values.length]);
    view.setFloat64(0, Number.isNaN(result) ? NaN : result);
    return Math.imul(Math.imul(sum ^ view.getUint32(0), 16777619) ^ view.getUint32(4), 16777619);
  }, -2128831035) >>> 0;

  test.each([
    ["sin", 3114362364],
    ["cos", 1033205531],
    ["tan", 4087721737],
    ["asin", 2952327664],
    ["acos", 309031047],
    ["atan", 1307232223],
    ["exp", 2784938146],
    ["log", 2527266390],
    ["log2", 830117897],
    ["log10", 4274602042],
    ["cbrt", 1778554783],
    ["log1p", 441979262],
    ["expm1", 1057097720],
    ["cosh", 592760499],
    ["sinh", 2204208015],
    ["tanh", 2368427186],
    ["acosh", 3468998188],
    ["asinh", 3075225927],
    ["atanh", 3324549347],
    ["atan2", 3760508592],
    ["hypot", 3193265347],
    ["pow", 3389337983],
  ])("the checksum of 1,000 results of Math.%s", (name, expected) => {
    expect(checksum((x, y) => Math[name](x, y))).toBe(expected);
  });

  test("the checksum of 1,000 results of ** and %", () => {
    expect(checksum((x, y) => Math.abs(x) ** y)).toBe(3571004538);
    expect(checksum((x, y) => x % y)).toBe(4193565655);
  });
});
