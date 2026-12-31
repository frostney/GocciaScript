// SHA-1 (RFC 3174), which a WebSocket's first answer needs. It protects nothing: do not use it for passwords.
const rotate = (word: number, bits: number) => (word << bits) | (word >>> (32 - bits));

// Each 20 of the 80 rounds mix three words in a way of their own, with a constant of their own.
const ROUNDS = [
  { mix: (b, c, d) => (b & c) | (~b & d), constant: 0x5a827999 },
  { mix: (b, c, d) => b ^ c ^ d, constant: 0x6ed9eba1 },
  { mix: (b, c, d) => (b & c) | (b & d) | (c & d), constant: 0x8f1bbcdc },
  { mix: (b, c, d) => b ^ c ^ d, constant: 0xca62c1d6 },
];

export const sha1 = (text: string): Uint8Array => {
  // The text, a bit, zeros, and the text's length in bits: whole blocks of 64 bytes.
  const bytes = new TextEncoder().encode(text);
  const input = new DataView(new ArrayBuffer(Math.ceil((bytes.length + 9) / 64) * 64));
  new Uint8Array(input.buffer).set(bytes);
  input.setUint8(bytes.length, 0x80);
  input.setUint32(input.byteLength - 4, bytes.length * 8);

  const hash = Uint32Array.of(0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476, 0xc3d2e1f0);
  const words = new Int32Array(80);
  for (const block of Array(input.byteLength / 64).keys()) {
    let [a, b, c, d, e] = hash;
    for (const index of words.keys()) {
      words[index] = index < 16
        ? input.getInt32(block * 64 + index * 4)
        : rotate(words[index - 3] ^ words[index - 8] ^ words[index - 14] ^ words[index - 16], 1);
      const { mix, constant } = ROUNDS[Math.floor(index / 20)];
      const next = rotate(a, 5) + mix(b, c, d) + e + words[index] + constant;
      [a, b, c, d, e] = [next | 0, a, rotate(b, 30), c, d];
    }
    for (const [index, word] of [a, b, c, d, e].entries()) hash[index] += word;
  }

  const digest = new DataView(new ArrayBuffer(20));
  for (const [index, word] of hash.entries()) digest.setUint32(index * 4, word);
  return new Uint8Array(digest.buffer);
};
