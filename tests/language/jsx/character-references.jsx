/*---
description: JSX HTML character reference decoding in attribute strings and JSX text
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("Fragment");

describe("JSX HTML character references", () => {
  test("decodes named, decimal, and hexadecimal references in double-quoted attributes", () => {
    const el = (
      <a
        amp="a &amp; b"
        xml="&quot;&lt;&gt;&apos;"
        numeric="&#65;&#x42;&#x1F600;"
        leadingZeros="&#000065;&#x000042;"
        latin="&nbsp;|&copy;|&AElig;|&zwnj;|&thetasym;"
        caseSensitive="&Agrave;&agrave;&Alpha;&alpha;&Dagger;&dagger;"
        maxCodePoint="&#1114111;&#x10FFFF;"
      />
    );
    expect(el.props.amp).toBe("a & b");
    expect(el.props.xml).toBe("\"<>'");
    expect(el.props.numeric).toBe("AB\u{1F600}");
    expect(el.props.leadingZeros).toBe("AB");
    expect(el.props.latin).toBe("\u00A0|\u00A9|\u00C6|\u200C|\u03D1");
    expect(el.props.caseSensitive).toBe("\u00C0\u00E0\u0391\u03B1\u2021\u2020");
    expect(el.props.maxCodePoint).toBe("\u{10FFFF}\u{10FFFF}");
  });

  test("decodes character references in single-quoted attributes", () => {
    const el = <a title='it&apos;s &quot;ok&quot; &#65;&#x42; &copy;' />;
    expect(el.props.title).toBe("it's \"ok\" AB \u00A9");
  });

  test("decodes character references in JSX text and fragments", () => {
    const el = <a>a &amp; b &lt;i&gt; &#65;&#x42;&#x1F600; &nope; &copy;</a>;
    expect(el.children).toEqual(["a & b <i> AB\u{1F600} &nope; \u00A9"]);

    const frag = <>&copy; 2026 &mdash; &#x2603;</>;
    expect(frag.tag).toBe(Fragment);
    expect(frag.children).toEqual(["\u00A9 2026 \u2014 \u2603"]);
  });

  test("decodes references inside nested elements in attribute expressions and templates", () => {
    const el = (
      <div
        header={<span title="a &amp; b">&copy;</span>}
        {...{ footer: <em label='&apos;hi&apos;'>&#65;</em> }}
      >
        {`prefix ${<b>&lt;tag&gt;</b>}`}
      </div>
    );
    expect(el.props.header.props.title).toBe("a & b");
    expect(el.props.header.children).toEqual(["\u00A9"]);
    expect(el.props.footer.props.label).toBe("'hi'");
    expect(el.props.footer.children).toEqual(["A"]);
  });

  test("decodes JSX text references after whitespace trimming", () => {
    const singleLine = <a>  &#32;x&#32;  </a>;
    expect(singleLine.children).toEqual(["   x   "]);

    const multiLineSpace = (
      <a>
        &#32;x&#32;
      </a>
    );
    expect(multiLineSpace.children).toEqual([" x "]);

    const multiLineNbsp = (
      <a>
        &nbsp;x&nbsp;
      </a>
    );
    expect(multiLineNbsp.children).toEqual(["\u00A0x\u00A0"]);

    const onlySpaceRef = (
      <a>
        &#32;
      </a>
    );
    expect(onlySpaceRef.children).toEqual([" "]);

    const plainWhitespace = (
      <a>
      </a>
    );
    expect(plainWhitespace.children).toEqual([]);
  });

  test("leaves unknown names, HTML5-only names, missing semicolons, and malformed or out-of-range numeric references as written", () => {
    const el = (
      <a
        unknown="&nope; &AMP; &lbrace;"
        noSemi="&amp x &amp"
        malformed="&#; &#x; &#xZZ; &#X41;"
        outOfRange="&#1114112; &#x110000; &#999999999999999999999999;"
        adjacent="&&amp; &amp;; &#12&amp; &foo&amp; &thetasymx;"
        url="https://example.com/?a=1&b=2&copy=3"
      >
        &nope; &lbrace; &amp &#; &#x; &#xZZ; &#X41; &#1114112; &#x110000; &&amp;
      </a>
    );
    expect(el.props.unknown).toBe("&nope; &AMP; &lbrace;");
    expect(el.props.noSemi).toBe("&amp x &amp");
    expect(el.props.malformed).toBe("&#; &#x; &#xZZ; &#X41;");
    expect(el.props.outOfRange).toBe("&#1114112; &#x110000; &#999999999999999999999999;");
    expect(el.props.adjacent).toBe("&& &; &#12& &foo& &thetasymx;");
    expect(el.props.url).toBe("https://example.com/?a=1&b=2&copy=3");
    expect(el.children).toEqual([
      "&nope; &lbrace; &amp &#; &#x; &#xZZ; &#X41; &#1114112; &#x110000; &&",
    ]);
  });

  test("decodes each reference once, so a decoded ampersand does not start another reference", () => {
    const el = (
      <a double="&amp;copy; &amp;#65; &amp;amp; &#38;lt;" single='&amp;copy; &#x26;quot;'>
        &amp;copy; &amp;#65; &amp;amp; &#38;lt;
      </a>
    );
    expect(el.props.double).toBe("&copy; &#65; &amp; &lt;");
    expect(el.props.single).toBe("&copy; &quot;");
    expect(el.children).toEqual(["&copy; &#65; &amp; &lt;"]);
  });

  test("escapes every decoded special character cleanly in emitted JavaScript strings", () => {
    const el = (
      <a
        quoteAndSlash="&#34;&#92;&#39;\&amp;"
        lineTerms="&#10;&#13;&#9;&#x2028;&#x2029;"
        nulBeforeDigit="&#0;5&#x0;9"
        surrogates="&#xD800;|&#xDC00;|&#xD800;&#xDC00;"
      >
        &#34;&#92;&#10;&#13;&#9;&#x2028;&#x2029;&#0;7&#xD800;
      </a>
    );
    expect(el.props.quoteAndSlash).toBe('"\\\'\\&');
    expect(el.props.lineTerms).toBe("\n\r\t\u2028\u2029");
    expect(el.props.nulBeforeDigit).toBe("\u00005\u00009");
    expect(el.props.surrogates.length).toBe(6);
    expect(el.props.surrogates.charCodeAt(0)).toBe(0xD800);
    expect(el.props.surrogates.charCodeAt(1)).toBe(0x7C);
    expect(el.props.surrogates.charCodeAt(2)).toBe(0xDC00);
    expect(el.props.surrogates.charCodeAt(3)).toBe(0x7C);
    expect(el.props.surrogates.codePointAt(4)).toBe(0x10000);
    expect(el.children[0]).toBe('"\\\n\r\t\u2028\u2029\u00007\uD800');
  });

  test("does not touch JavaScript strings or template literals in expression containers or outside JSX", () => {
    const outsideString = "&amp; &#65; &copy;";
    const outsideTemplate = `&amp; &#65; &copy;`;
    const el = (
      <a title={"&amp;"} tmpl={`&#65; &copy;`}>
        {"&amp;"}
        {`&#65; &copy;`}
      </a>
    );
    expect(outsideString).toBe("&amp; &#65; &copy;");
    expect(outsideTemplate).toBe("&amp; &#65; &copy;");
    expect(el.props.title).toBe("&amp;");
    expect(el.props.tmpl).toBe("&#65; &copy;");
    expect(el.children).toEqual(["&amp;", "&#65; &copy;"]);
  });

  test("preserves backslash-terminated attributes alongside character references", () => {
    const el = <div title="a &amp; b\" next="&copy;" />;
    expect(el.props.title).toBe("a & b\\");
    expect(el.props.next).toBe("\u00A9");
  });
});
