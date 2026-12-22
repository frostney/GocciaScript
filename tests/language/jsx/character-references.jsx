/*---
description: JSX HTML character reference decoding in attribute strings and JSX text
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Fragment = Symbol("Fragment");

describe("JSX HTML character references", () => {
  test("decodes named references in double-quoted attributes", () => {
    const el = (
      <a
        amp="a &amp; b"
        xml="&quot;&lt;&gt;&apos;"
        latin="&nbsp;|&copy;|&AElig;|&zwnj;|&thetasym;"
        caseSensitive="&Agrave;&agrave;&Alpha;&alpha;&Dagger;&dagger;"
        prefixes="&not;&notin;&sup;&sup1;&supe;&theta;"
      />
    );
    expect(el.props.amp).toBe("a & b");
    expect(el.props.xml).toBe("\"<>'");
    expect(el.props.latin).toBe(" |©|Æ|‌|ϑ");
    expect(el.props.prefixes).toBe("\u00AC\u2209\u2283\u00B9\u2287\u03B8");
    expect(el.props.caseSensitive).toBe("ÀàΑα‡†");
  });

  test("decodes decimal references in double-quoted attributes", () => {
    const el = <a plain="&#65;&#66;" leadingZeros="&#000065;" astral="&#128512;" max="&#1114111;" />;
    expect(el.props.plain).toBe("AB");
    expect(el.props.leadingZeros).toBe("A");
    expect(el.props.astral).toBe("\u{1F600}");
    expect(el.props.max).toBe("\u{10FFFF}");
  });

  test("decodes lowercase-x hexadecimal references in double-quoted attributes", () => {
    const el = <a plain="&#x42;&#x4a;" leadingZeros="&#x000042;" astral="&#x1F600;" max="&#x10FFFF;" />;
    expect(el.props.plain).toBe("BJ");
    expect(el.props.leadingZeros).toBe("B");
    expect(el.props.astral).toBe("\u{1F600}");
    expect(el.props.max).toBe("\u{10FFFF}");
  });

  test("decodes character references in single-quoted attributes", () => {
    const el = <a title='it&apos;s &quot;ok&quot; &#65;&#x42; &copy;' />;
    expect(el.props.title).toBe("it's \"ok\" AB ©");
  });

  test("decodes character references in JSX text and fragments", () => {
    const el = <a>a &amp; b &lt;i&gt; &#65;&#x42;&#x1F600; &nope; &copy;</a>;
    expect(el.children).toEqual(["a & b <i> AB\u{1F600} &nope; ©"]);

    const frag = <>&copy; 2026 &mdash; &#x2603;</>;
    expect(frag.tag).toBe(Fragment);
    expect(frag.children).toEqual(["© 2026 — ☃"]);
  });

  test("decodes references in elements inside attribute expressions and spread", () => {
    const el = (
      <div
        header={<span title="a &amp; b">&copy;</span>}
        {...{ footer: <em label='&apos;hi&apos;'>&#65;</em> }}
      />
    );
    expect(el.props.header.props.title).toBe("a & b");
    expect(el.props.header.children).toEqual(["©"]);
    expect(el.props.footer.props.label).toBe("'hi'");
    expect(el.props.footer.children).toEqual(["A"]);
  });

  test("decodes references in an element inside a template substitution", () => {
    const el = <div>{`prefix ${(<b>&lt;tag&gt;</b>).children[0]}`}</div>;
    expect(el.children).toEqual(["prefix <tag>"]);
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
    expect(multiLineNbsp.children).toEqual([" x "]);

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

  test("leaves unknown names and HTML5-only names as written", () => {
    const el = <a t="&nope; &AMP; &lbrace; &thetasymx;">&nope; &lbrace;</a>;
    expect(el.props.t).toBe("&nope; &AMP; &lbrace; &thetasymx;");
    expect(el.children).toEqual(["&nope; &lbrace;"]);
  });

  test("leaves a reference without its semicolon as written", () => {
    const el = <a t="&amp x &#65 &#x42 &amp">&amp x &#65</a>;
    expect(el.props.t).toBe("&amp x &#65 &#x42 &amp");
    expect(el.children).toEqual(["&amp x &#65"]);
  });

  test("leaves malformed numeric references and an uppercase X as written", () => {
    const el = <a t="&#; &#x; &#xZZ; &#1_0; &#6a; &#X41;">&#; &#x; &#xZZ; &#6a; &#X41;</a>;
    expect(el.props.t).toBe("&#; &#x; &#xZZ; &#1_0; &#6a; &#X41;");
    expect(el.children).toEqual(["&#; &#x; &#xZZ; &#6a; &#X41;"]);
    const cut = <a t="x&" u="x&#" v="x&#x">x&#x</a>;
    expect([cut.props.t, cut.props.u, cut.props.v]).toEqual(["x&", "x&#", "x&#x"]);
    expect(cut.children).toEqual(["x&#x"]);
  });

  test("leaves numeric references past U+10FFFF as written", () => {
    const el = (
      <a t="&#1114112; &#x110000; &#999999999999999999999999; &#4294967361; &#x100000041;">
        &#1114112; &#x110000; &#4294967361; &#x100000041;
      </a>
    );
    expect(el.props.t).toBe("&#1114112; &#x110000; &#999999999999999999999999; &#4294967361; &#x100000041;");
    expect(el.children).toEqual(["&#1114112; &#x110000; &#4294967361; &#x100000041;"]);
  });

  test("decodes a reference right after an ampersand that starts none", () => {
    const el = <a t="&&amp; &amp;; &#12&amp; &foo&amp;">&&amp;</a>;
    expect(el.props.t).toBe("&& &; &#12& &foo&");
    expect(el.children).toEqual(["&&"]);
  });

  test("leaves a URL's query string as written", () => {
    const el = <a href="https://example.com/?a=1&b=2&copy=3" />;
    expect(el.props.href).toBe("https://example.com/?a=1&b=2&copy=3");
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

  test("decodes a reference before a backslash that ends an attribute string", () => {
    const el = <div title="a &amp; b\" next="&copy;" />;
    expect(el.props.title).toBe("a & b\\");
    expect(el.props.next).toBe("©");
  });
});
