/**
 * Bounded, strictly linear-time dimension readers for external web images
 * (SVG, PNG, JPEG, GIF, WebP).
 *
 * Fumadocs' bundled image-size 2.0.2 reader has unbounded loops on crafted
 * inputs (such as a 16-byte ICNS with a 0-length entry, a HEIF `ispe` box or
 * JXL `jxlp` box of size 0, and quadratic `.slice()` loops in JPEG and TIFF)
 * that stall or OOM the website build after the HTTP request finishes (#2905).
 * Every parser here makes at most one forward pass over a bounded buffer with
 * strictly increasing offsets, and its regular expressions take time linear
 * in their input.
 */

export type ImageDimensions = {
  width: number;
  height: number;
};

const utf8Decoder = new TextDecoder("utf-8");

const PNG_SIGNATURE = [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a] as const;

const SVG_UNIT_PX: Record<string, number> = {
  px: 1,
  in: 96,
  cm: 96 / 2.54,
  mm: 96 / 25.4,
  m: (96 / 2.54) * 100,
  pt: 96 / 72,
  pc: 16,
  em: 16,
  ex: 8,
};

// The number, its exponent included (`1e2` is 100), then an optional unit.
const SVG_LENGTH_RE =
  /^((?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?)(in|cm|mm|m|pc|pt|px|em|ex)?$/;

function positiveDimensions(
  width: number,
  height: number,
): ImageDimensions | undefined {
  if (
    !Number.isFinite(width) ||
    !Number.isFinite(height) ||
    width <= 0 ||
    height <= 0
  ) {
    return undefined;
  }
  return { width, height };
}

function readUInt16LE(data: Uint8Array, offset: number): number {
  return data[offset] | (data[offset + 1] << 8);
}

function readUInt16BE(data: Uint8Array, offset: number): number {
  return (data[offset] << 8) | data[offset + 1];
}

function readUInt24LE(data: Uint8Array, offset: number): number {
  return data[offset] | (data[offset + 1] << 8) | (data[offset + 2] << 16);
}

function readUInt32LE(data: Uint8Array, offset: number): number {
  return (
    (data[offset] |
      (data[offset + 1] << 8) |
      (data[offset + 2] << 16) |
      (data[offset + 3] << 24)) >>>
    0
  );
}

function readUInt32BE(data: Uint8Array, offset: number): number {
  return (
    ((data[offset] << 24) |
      (data[offset + 1] << 16) |
      (data[offset + 2] << 8) |
      data[offset + 3]) >>>
    0
  );
}

function asciiAt(data: Uint8Array, offset: number, expected: string): boolean {
  if (offset + expected.length > data.length) return false;
  for (let i = 0; i < expected.length; i++) {
    if (data[offset + i] !== expected.charCodeAt(i)) return false;
  }
  return true;
}

function readPng(data: Uint8Array): ImageDimensions | undefined {
  if (data.length < 24) return undefined;
  for (let i = 0; i < PNG_SIGNATURE.length; i++) {
    if (data[i] !== PNG_SIGNATURE[i]) return undefined;
  }
  if (asciiAt(data, 12, "IHDR")) {
    return positiveDimensions(readUInt32BE(data, 16), readUInt32BE(data, 20));
  }
  // Apple's non-standard CgBI chunk precedes IHDR in iOS-optimized PNGs.
  if (
    asciiAt(data, 12, "CgBI") &&
    data.length >= 40 &&
    asciiAt(data, 28, "IHDR")
  ) {
    return positiveDimensions(readUInt32BE(data, 32), readUInt32BE(data, 36));
  }
  return undefined;
}

function readGif(data: Uint8Array): ImageDimensions | undefined {
  if (data.length < 10) return undefined;
  if (!asciiAt(data, 0, "GIF87a") && !asciiAt(data, 0, "GIF89a")) {
    return undefined;
  }
  return positiveDimensions(readUInt16LE(data, 6), readUInt16LE(data, 8));
}

function readWebp(data: Uint8Array): ImageDimensions | undefined {
  if (data.length < 20) return undefined;
  if (!asciiAt(data, 0, "RIFF") || !asciiAt(data, 8, "WEBP")) {
    return undefined;
  }
  let offset = 12;
  while (offset + 8 <= data.length) {
    const chunkSize = readUInt32LE(data, offset + 4);
    const payload = offset + 8;
    if (asciiAt(data, offset, "VP8X")) {
      if (chunkSize < 10 || payload + 10 > data.length) return undefined;
      // The flags' reserved bits are not checked: RFC 9649 says readers
      // must ignore them.
      return positiveDimensions(
        1 + readUInt24LE(data, payload + 4),
        1 + readUInt24LE(data, payload + 7),
      );
    }
    if (asciiAt(data, offset, "VP8 ")) {
      if (chunkSize < 10 || payload + 10 > data.length) return undefined;
      if (
        (data[payload] & 1) !== 0 ||
        data[payload + 3] !== 0x9d ||
        data[payload + 4] !== 0x01 ||
        data[payload + 5] !== 0x2a
      ) {
        return undefined;
      }
      return positiveDimensions(
        readUInt16LE(data, payload + 6) & 0x3fff,
        readUInt16LE(data, payload + 8) & 0x3fff,
      );
    }
    if (asciiAt(data, offset, "VP8L")) {
      if (chunkSize < 5 || payload + 5 > data.length) return undefined;
      if (data[payload] !== 0x2f) return undefined;
      const bits = readUInt32LE(data, payload + 1);
      return positiveDimensions(
        (bits & 0x3fff) + 1,
        ((bits >>> 14) & 0x3fff) + 1,
      );
    }
    // RIFF chunks are padded to an even byte boundary; offset always advances by >= 8.
    offset = payload + chunkSize + (chunkSize & 1);
  }
  return undefined;
}

function readJpeg(data: Uint8Array): ImageDimensions | undefined {
  if (data.length < 4 || data[0] !== 0xff || data[1] !== 0xd8) {
    return undefined;
  }
  let offset = 2;
  while (offset < data.length) {
    while (offset < data.length && data[offset] !== 0xff) offset++;
    while (offset < data.length && data[offset] === 0xff) offset++;
    if (offset >= data.length) return undefined;
    const marker = data[offset++];
    if (marker === 0x00) continue;
    // EOI (0xD9) or SOS (0xDA): image data follows, no SOF frame header after.
    if (marker === 0xd9 || marker === 0xda) return undefined;
    // Standalone markers without a length field (TEM, RST0..RST7, SOI).
    if (marker === 0x01 || (marker >= 0xd0 && marker <= 0xd8)) continue;
    if (offset + 2 > data.length) return undefined;
    const segmentLength = readUInt16BE(data, offset);
    // Segment length includes its own 2-byte length field; < 2 is malformed and would stall.
    if (segmentLength < 2) return undefined;
    if (
      marker >= 0xc0 &&
      marker <= 0xcf &&
      marker !== 0xc4 &&
      marker !== 0xc8 &&
      marker !== 0xcc
    ) {
      if (segmentLength < 7 || offset + 7 > data.length) return undefined;
      return positiveDimensions(
        readUInt16BE(data, offset + 5),
        readUInt16BE(data, offset + 3),
      );
    }
    offset += segmentLength;
  }
  return undefined;
}

function isAsciiSpace(code: number): boolean {
  return code === 0x20 || code === 0x09 || code === 0x0a || code === 0x0d;
}

function isXmlNameChar(code: number): boolean {
  return (
    (code >= 0x61 && code <= 0x7a) ||
    (code >= 0x41 && code <= 0x5a) ||
    (code >= 0x30 && code <= 0x39) ||
    code === 0x2d ||
    code === 0x5f ||
    code === 0x2e ||
    code === 0x3a
  );
}

/**
 * Skip a `<!...>` declaration (such as `<!DOCTYPE svg [...]>`) in one forward
 * pass. A comment or processing instruction inside the internal subset is
 * skipped whole, so a quote or bracket in its text is not read as one.
 */
function skipXmlDeclaration(text: string, start: number): number {
  let pos = start + 2;
  let bracketDepth = 0;
  let quote = 0;
  while (pos < text.length) {
    const code = text.charCodeAt(pos);
    pos++;
    if (quote !== 0) {
      if (code === quote) quote = 0;
      continue;
    }
    if (bracketDepth > 0 && code === 0x3c) {
      let end = -1;
      if (text.startsWith("!--", pos)) {
        end = text.indexOf("-->", pos + 3);
        if (end === -1) return -1;
        pos = end + 3;
      } else if (text.startsWith("?", pos)) {
        end = text.indexOf("?>", pos + 1);
        if (end === -1) return -1;
        pos = end + 2;
      }
    } else if (code === 0x22 || code === 0x27) {
      quote = code;
    } else if (code === 0x5b) {
      bracketDepth++;
    } else if (code === 0x5d) {
      if (bracketDepth > 0) bracketDepth--;
    } else if (code === 0x3e && bracketDepth === 0) {
      return pos;
    }
  }
  return -1;
}

function parseSvgLength(raw: string | undefined): number | undefined {
  if (!raw) return undefined;
  const match = SVG_LENGTH_RE.exec(raw.trim());
  if (!match) return undefined;
  const unit = match[2];
  const value = Math.round(Number(match[1]) * (unit ? SVG_UNIT_PX[unit] : 1));
  return Number.isFinite(value) && value > 0 ? value : undefined;
}

function parseSvgAttributes(
  text: string,
  start: number,
): { width?: string; height?: string; viewBox?: string } | undefined {
  let pos = start;
  const attrs: { width?: string; height?: string; viewBox?: string } = {};
  while (pos < text.length) {
    while (pos < text.length && isAsciiSpace(text.charCodeAt(pos))) pos++;
    if (pos >= text.length) return undefined;
    const code = text.charCodeAt(pos);
    if (code === 0x3e) return attrs; // '>'
    if (code === 0x2f) {
      // '/>'
      return text.charCodeAt(pos + 1) === 0x3e ? attrs : undefined;
    }
    const nameStart = pos;
    while (pos < text.length) {
      const c = text.charCodeAt(pos);
      if (isAsciiSpace(c) || c === 0x3d || c === 0x3e || c === 0x2f) break;
      pos++;
    }
    if (pos === nameStart) return undefined;
    const name = text.slice(nameStart, pos);
    while (pos < text.length && isAsciiSpace(text.charCodeAt(pos))) pos++;
    let value: string | undefined;
    if (pos < text.length && text.charCodeAt(pos) === 0x3d) {
      pos++;
      while (pos < text.length && isAsciiSpace(text.charCodeAt(pos))) pos++;
      if (pos >= text.length) return undefined;
      const q = text.charCodeAt(pos);
      if (q === 0x22 || q === 0x27) {
        const quoteChar = q === 0x22 ? '"' : "'";
        const end = text.indexOf(quoteChar, pos + 1);
        if (end === -1) return undefined;
        value = text.slice(pos + 1, end);
        pos = end + 1;
      } else {
        const valStart = pos;
        while (pos < text.length) {
          const c = text.charCodeAt(pos);
          if (isAsciiSpace(c) || c === 0x3e || c === 0x2f) break;
          pos++;
        }
        value = text.slice(valStart, pos);
      }
    }
    if (value !== undefined) {
      if (name === "width" && attrs.width === undefined) attrs.width = value;
      else if (name === "height" && attrs.height === undefined) {
        attrs.height = value;
      } else if (
        name.toLowerCase() === "viewbox" &&
        attrs.viewBox === undefined
      ) {
        attrs.viewBox = value;
      }
    }
  }
  return undefined;
}

function readSvg(data: Uint8Array): ImageDimensions | undefined {
  let start = 0;
  if (
    data.length >= 3 &&
    data[0] === 0xef &&
    data[1] === 0xbb &&
    data[2] === 0xbf
  ) {
    start = 3;
  }
  while (start < data.length && isAsciiSpace(data[start])) start++;
  if (start >= data.length || data[start] !== 0x3c) return undefined;

  const text = utf8Decoder.decode(data.subarray(start));
  let pos = 0;
  while (pos < text.length) {
    while (pos < text.length && isAsciiSpace(text.charCodeAt(pos))) pos++;
    if (pos >= text.length || text.charCodeAt(pos) !== 0x3c) return undefined;
    if (text.startsWith("<!--", pos)) {
      const end = text.indexOf("-->", pos + 4);
      if (end === -1) return undefined;
      pos = end + 3;
      continue;
    }
    if (text.startsWith("<?", pos)) {
      const end = text.indexOf("?>", pos + 2);
      if (end === -1) return undefined;
      pos = end + 2;
      continue;
    }
    if (text.startsWith("<!", pos)) {
      const next = skipXmlDeclaration(text, pos);
      if (next === -1) return undefined;
      pos = next;
      continue;
    }
    const nameStart = pos + 1;
    let nameEnd = nameStart;
    while (nameEnd < text.length && isXmlNameChar(text.charCodeAt(nameEnd))) {
      nameEnd++;
    }
    const tagName = text.slice(nameStart, nameEnd);
    const isSvgTag =
      tagName === "svg" || (tagName.endsWith(":svg") && tagName.length > 4);
    if (!isSvgTag) return undefined;
    if (nameEnd >= text.length) return undefined;
    const afterName = text.charCodeAt(nameEnd);
    if (!isAsciiSpace(afterName) && afterName !== 0x3e && afterName !== 0x2f) {
      return undefined;
    }

    const attrs = parseSvgAttributes(text, nameEnd);
    if (!attrs) return undefined;

    const width = parseSvgLength(attrs.width);
    const height = parseSvgLength(attrs.height);
    if (width !== undefined && height !== undefined) {
      return positiveDimensions(width, height);
    }
    if (attrs.viewBox) {
      const parts = attrs.viewBox.trim().split(/[\s,]+/);
      if (parts.length === 4) {
        const vbWidth = parseSvgLength(parts[2]);
        const vbHeight = parseSvgLength(parts[3]);
        if (vbWidth !== undefined && vbHeight !== undefined) {
          const ratio = vbWidth / vbHeight;
          if (width !== undefined) {
            return positiveDimensions(width, Math.floor(width / ratio));
          }
          if (height !== undefined) {
            return positiveDimensions(Math.floor(height * ratio), height);
          }
          return positiveDimensions(vbWidth, vbHeight);
        }
      }
    }
    return undefined;
  }
  return undefined;
}

/**
 * Read pixel dimensions from a bounded web-image buffer (PNG, GIF, WebP, JPEG,
 * or SVG), or return `undefined` when the bytes are unsupported or malformed.
 */
export function readImageDimensions(
  data: Uint8Array,
): ImageDimensions | undefined {
  if (data.length === 0) return undefined;
  return (
    readPng(data) ??
    readGif(data) ??
    readWebp(data) ??
    readJpeg(data) ??
    readSvg(data)
  );
}
