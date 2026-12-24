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
    "--radius-element": "6px",
    "--radius-container": "12px",
  },
  components: {
    card: {
      base: { borderColor: "var(--rule-soft)", borderRadius: "14px" },
    },
    // Code is on a dark panel in both themes.
    "code-block": {
      base: { colorScheme: "dark", color: "var(--ink)" },
    },
    "collapsible-trigger": {
      base: { minHeight: "3.25rem", padding: "0.85rem 1rem" },
    },
    "collapsible-content": {
      base: { padding: "0 1rem 1rem" },
    },
  },
});
