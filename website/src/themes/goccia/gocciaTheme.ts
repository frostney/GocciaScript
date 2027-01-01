import { defineTheme } from "@astryxdesign/core/theme";
import { defineSyntaxTheme } from "@astryxdesign/core/theme/syntax";

/** Every colour of the site, as [light, dark]: cream paper, and espresso late
 *  at night. A name without its `--` is what the site's own CSS calls it. */
const palette = {
  paper: ["#f4ecd8", "#1a1510"],
  "paper-2": ["#ede3c8", "#221b14"],
  "paper-3": ["#e5d8b4", "#2c241b"],
  ink: ["#2a2419", "#ede3c8"],
  "ink-2": ["#4d4330", "#c7b896"],
  "ink-3": ["#72644a", "#8f8160"],
  rule: ["#c9b98e", "#3a2f22"],
  "rule-soft": ["#ddc9a0", "#2c241b"],
  forest: ["#2d4a2b", "#7ea77a"],
  "forest-2": ["#1f3620", "#a5c9a1"],
  "forest-light": ["#4a6b47", "#9bc196"],
  // Reads at just over 4.5:1 on `paper`, and under `paper` text on a filled
  // button. The logo's brighter amber does not.
  amber: ["#a55616", "#e6a25c"],
  "amber-2": ["#8f4a13", "#f0b57a"],
  // The logo's drop.
  "logo-drop": ["#b8651b", "#e6a25c"],
  espresso: ["#3a2515", "#d4a074"],
  violet: ["#8a4a9c", "#c79ad6"],
  // The two series a chart compares, and everything it shows beside them. The
  // two are told apart with every kind of colour vision, on either paper.
  "series-1": ["#2a5fb0", "#5a8fd8"],
  "series-2": ["#8a5a14", "#b8763a"],
  "series-other": ["#958360", "#74664f"],
} satisfies Record<string, [light: string, dark: string]>;

const mix = (color: string, percent: number) =>
  `color-mix(in oklab, ${color} ${percent}%, transparent)`;

/** Astryx's code blocks in the colours of the site's own `.tk-*` classes. */
const syntax = defineSyntaxTheme({
  name: "goccia",
  tokens: {
    background: "var(--paper-2)",
    variable: "var(--ink)",
    property: "var(--ink)",
    keyword: "var(--forest)",
    tag: "var(--forest)",
    string: "var(--amber-2)",
    attribute: "var(--amber-2)",
    number: "var(--violet)",
    constant: "var(--violet)",
    function: "var(--espresso)",
    type: "var(--espresso)",
    operator: "var(--ink-2)",
    punctuation: "var(--code-dim)",
    comment: "var(--code-dim)",
  },
});

const page = {
  backgroundColor: "transparent",
  paddingInline: "var(--page-gutter)",
};

/** Two parts of a page's section side by side, on a screen wide enough. */
const split = {
  ...page,
  display: "grid",
  gridTemplateColumns: "minmax(0, 1fr)",
  gap: "36px",
  alignItems: "start",
};
const line = {
  borderBlockStart: "1px solid var(--rule)",
  paddingBlock: "clamp(64px, 7vw, 88px)",
};

/** A panel of code is dark in both themes. */
const codePanel = {
  colorScheme: "dark",
  color: "var(--ink)",
  backgroundColor: "var(--paper-2)",
  borderColor: "var(--rule-soft)",
  // Behind the code in a sentence.
  "--color-background-muted": "var(--paper-3)",
};

/** `=>` and `==` as they are typed. */
const noLigatures = { fontVariantLigatures: "none" };

const display = {
  fontFamily: "var(--font-family-heading)",
  letterSpacing: "-0.012em",
};

export const gocciaTheme = defineTheme({
  name: "goccia",
  syntax,
  localTokens: {
    ...(Object.fromEntries(
      Object.entries(palette).map(([name, value]) => [`--${name}`, value]),
    ) as Record<`--${string}`, [string, string]>),
    // A console is a shade darker than the dark panel around it.
    "--console-bg": "#13100b",
    // The grey of comments and labels on a code panel, where `ink-3` is too dark.
    "--code-dim": "#a08f6d",
    "--code-error": "#f0a08a",
  },
  tokens: {
    // Amber is what can be clicked.
    "--color-accent": "var(--amber)",
    "--color-on-accent": "var(--paper)",
    "--color-accent-muted": mix("var(--amber)", 16),
    "--color-text-accent": "var(--amber)",
    "--color-icon-accent": "var(--amber)",
    // Green is what passed.
    "--color-success": "var(--forest)",
    "--color-on-success": "var(--paper)",
    "--color-success-muted": mix("var(--forest)", 16),
    "--color-text-success": "var(--forest)",

    "--color-background-body": "var(--paper)",
    "--color-background-surface": "var(--paper)",
    "--color-background-popover": "var(--paper)",
    "--color-background-card": "var(--paper-2)",
    "--color-background-muted": "var(--paper-2)",
    "--color-neutral": mix("var(--ink)", 10),
    "--color-overlay-hover": mix("var(--ink)", 7),
    "--color-overlay-pressed": mix("var(--ink)", 12),
    "--color-text-primary": "var(--ink)",
    "--color-text-secondary": "var(--ink-2)",
    "--color-text-disabled": "var(--ink-3)",
    "--color-icon-primary": "var(--ink)",
    "--color-icon-secondary": "var(--ink-2)",
    "--color-icon-disabled": "var(--ink-3)",
    "--color-border": "var(--rule-soft)",
    "--color-border-emphasized": "var(--rule)",
    "--color-border-control": "var(--ink-3)",
    "--color-track": "var(--rule)",
    "--color-skeleton": "var(--rule)",
    "--color-shadow": mix("var(--ink)", 18),

    "--font-family-body":
      'var(--font-ibm-plex-sans, "IBM Plex Sans"), system-ui, sans-serif',
    "--font-family-heading":
      'var(--font-instrument-serif, "Instrument Serif"), Georgia, serif',
    "--font-family-code":
      'var(--font-jetbrains-mono, "JetBrains Mono"), ui-monospace, SFMono-Regular, Menlo, monospace',
    // The headings of a page: display-1 on Home, display-2 on every other page,
    // display-3 for a section.
    "--text-display-1-size": "clamp(46px, 8.2vw, 96px)",
    "--text-display-1-leading": "0.98",
    "--text-display-1-weight": "400",
    "--text-display-2-size": "clamp(42px, 6.4vw, 74px)",
    "--text-display-2-leading": "0.98",
    "--text-display-2-weight": "400",
    "--text-display-3-size": "clamp(32px, 4.4vw, 50px)",
    "--text-display-3-leading": "1.06",
    "--text-display-3-weight": "400",
    "--text-heading-3-size": "1.1875rem",
    "--text-heading-4-size": "1.15rem",
    "--text-heading-4-leading": "1.2",
    "--radius-element": "6px",
    "--radius-container": "12px",
  },
  components: {
    card: {
      base: { borderColor: "var(--rule-soft)", borderRadius: "14px" },
      "variant:code": codePanel,
      "variant:code-first": codePanel,
      // One of a list to choose from. The one chosen is a shade darker and has
      // a line in the text colour at its start.
      "variant:row": {
        backgroundColor: "transparent",
        borderColor: "var(--rule)",
        borderWidth: "1px 0",
        // The hairline between two rows is theirs together.
        marginBlockEnd: "-1px",
        borderRadius: "0",
        "--selectable-card-ring-color": "transparent",
      },
    },
    // Every dialog; the site has one, the search of the docs. Near the top its
    // field stays put while the answers under it change, and is above the
    // keyboard of a phone.
    dialog: { base: { marginBlock: "clamp(1rem, 12dvh, 8rem) auto" } },
    "selectable-card-group": { base: { gap: "0" } },
    "selectable-card": {
      "selected:true": {
        backgroundColor: "var(--paper-2)",
        boxShadow: "inset 3px 0 0 var(--ink)",
      },
    },
    text: {
      "type:figure": {
        ...display,
        fontSize: "clamp(38px, 5.4vw, 62px)",
        lineHeight: "1",
        fontVariantNumeric: "lining-nums",
      },
      "type:code": { ...noLigatures, whiteSpace: "pre-wrap" },
      "color:passed": { color: "var(--forest)" },
      "color:failed": { color: "var(--code-error)" },
      "color:dimmed": { color: "var(--code-dim)" },
    },
    // The parts a page is made of, one below the other, each with a hairline
    // above it but the first. `PageSection` uses them.
    section: {
      "variant:page": { ...page, ...line },
      "variant:page-top": { ...page, paddingBlock: "44px 64px" },
      "variant:page-foot": {
        ...page,
        borderBlockStart: "1px solid var(--rule)",
        paddingBlock: "22px",
      },
      "variant:page-hero": { ...split, paddingBlock: "44px 64px" },
      "variant:page-split": { ...split, ...line },
      // The code is on the left, and under the text where there is one column.
      "variant:page-code-first": { ...split, ...line },
    },
    // Two or three links of which one is the page on show, in a ButtonGroup.
    button: {
      "variant:choice": {
        backgroundColor: "transparent",
        color: "var(--ink-2)",
        border: "1px solid var(--rule)",
      },
      "variant:choice-on": {
        backgroundColor: "var(--ink)",
        color: "var(--paper)",
        border: "1px solid var(--ink)",
      },
    },
    // The menu is in ink, with a line under the page on show.
    "top-nav-item": {
      base: { color: "var(--ink)", backgroundColor: "transparent" },
      "selected:selected": {
        textDecoration: "underline",
        textDecorationColor: "var(--amber)",
        textUnderlineOffset: "4px",
      },
    },
    // A link in the colour of the text around it is known by its line. It
    // wraps with its sentence, where the component's own box would move to the
    // next line whole.
    link: {
      base: { display: "inline", textDecorationColor: "var(--amber)" },
    },
    // Page and section headings are in the serif, the smaller ones in the text
    // face.
    heading: {
      "type:display-1": display,
      // The title of a page is set in short lines.
      "type:display-2": { ...display, maxWidth: "15ch" },
      "type:display-3": display,
      // A group within a section.
      "type:group": {
        ...display,
        fontSize: "clamp(26px, 2.8vw, 32px)",
        lineHeight: "1.15",
        fontWeight: "400",
      },
    },
    // Code is on a dark panel in both themes.
    "code-block": {
      base: { colorScheme: "dark", color: "var(--ink)", ...noLigatures },
    },
    // Only code is edited in one: on its panel, and where the panel shows it.
    "text-area": {
      base: {
        borderColor: "transparent",
        borderRadius: "0",
        backgroundColor: "transparent",
      },
    },
    "text-area-control": {
      base: {
        padding: "11px 15px",
        fontFamily: "var(--font-family-code)",
        ...noLigatures,
      },
    },
    "collapsible-trigger": {
      base: { minHeight: "3.25rem", padding: "0.85rem 1rem" },
      // In running text, in line with it.
      "chevronPosition:start": { paddingInline: "0" },
    },
    "collapsible-content": {
      base: { padding: "0 1rem 1rem" },
    },
  },
  adaptations: {
    widthBreakpoints: { md: 860 },
    rules: [
      {
        when: { width: { from: "md" } },
        value: {
          components: {
            section: {
              "variant:page-hero": {
                gridTemplateColumns: "minmax(0, 1.02fr) minmax(0, 1fr)",
                gap: "56px",
                paddingBlock: "72px 88px",
                alignItems: "center",
              },
              "variant:page-split": {
                gridTemplateColumns: "minmax(0, 0.85fr) minmax(0, 1fr)",
                gap: "64px",
              },
              "variant:page-code-first": {
                gridTemplateColumns: "minmax(0, 1.35fr) minmax(0, 0.85fr)",
                gap: "48px",
              },
            },
            card: { "variant:code-first": { order: "-1" } },
          },
        },
      },
    ],
  },
});
