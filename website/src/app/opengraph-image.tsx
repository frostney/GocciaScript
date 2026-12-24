import fs from "node:fs/promises";
import path from "node:path";
import { ImageResponse } from "next/og";
import { LOGO_LIGHT_COLORS, LogoMark } from "@/components/logo-mark";
import { HOME_INTRO, HOME_TITLE_PARTS } from "@/lib/positioning";
import { CANONICAL_SITE_URL, SITE_TITLE } from "@/lib/site-url";

export const alt = SITE_TITLE;
export const size = { width: 1200, height: 630 };
export const contentType = "image/png";
const CANONICAL_HOST = new URL(CANONICAL_SITE_URL).hostname;

const FONT_FILES = {
  ibmPlexSans600: "ibm-plex-sans-600.ttf",
  instrumentSerifRegular: "instrument-serif-regular.ttf",
  instrumentSerifItalic: "instrument-serif-italic.ttf",
};

// Read the bundled TTFs at build time so the OG image never depends on a
// network fetch to a font host. Satori cannot read woff2, hence TTF.
async function readFont(file: string): Promise<Buffer> {
  return await fs.readFile(
    path.join(process.cwd(), "src", "fonts", "og", file),
  );
}

export default async function OpenGraphImage() {
  const [instrument, instrumentItalic, plex] = await Promise.all([
    readFont(FONT_FILES.instrumentSerifRegular),
    readFont(FONT_FILES.instrumentSerifItalic),
    readFont(FONT_FILES.ibmPlexSans600),
  ]);

  return new ImageResponse(
    <div
      style={{
        width: "100%",
        height: "100%",
        display: "flex",
        flexDirection: "column",
        justifyContent: "space-between",
        padding: "64px 96px",
        background: "#f4ecd8",
        backgroundImage:
          "radial-gradient(circle at 20% 10%, #ede3c8 0%, #f4ecd8 60%)",
        color: "#2a2419",
        fontFamily: "Instrument Serif",
      }}
    >
      <div style={{ display: "flex", alignItems: "center", gap: 22 }}>
        <LogoMark size={80} {...LOGO_LIGHT_COLORS} />
        <div
          style={{
            display: "flex",
            fontSize: 56,
            letterSpacing: "-0.015em",
            lineHeight: 1,
          }}
        >
          Goccia
          <span
            style={{
              display: "flex",
              fontFamily: "Instrument Serif Italic",
              fontStyle: "italic",
              color: "#b8651b",
            }}
          >
            Script
          </span>
        </div>
      </div>

      <div style={{ display: "flex", flexDirection: "column", gap: 28 }}>
        <div
          style={{
            display: "flex",
            flexWrap: "wrap",
            columnGap: 24,
            fontSize: 104,
            lineHeight: 0.98,
            letterSpacing: "-0.012em",
          }}
        >
          <span style={{ display: "flex" }}>{HOME_TITLE_PARTS.before}</span>
          <span style={{ display: "flex" }}>
            Java
            <span
              style={{
                display: "flex",
                fontFamily: "Instrument Serif Italic",
                fontStyle: "italic",
              }}
            >
              Script
            </span>
          </span>
          <span style={{ display: "flex" }}>{HOME_TITLE_PARTS.after}</span>
        </div>
        <div
          style={{
            display: "flex",
            fontFamily: "IBM Plex Sans",
            fontSize: 36,
            fontWeight: 600,
            lineHeight: 1.2,
            color: "#3a3021",
            maxWidth: 1000,
          }}
        >
          {HOME_INTRO}
        </div>
      </div>

      <div
        style={{
          display: "flex",
          justifyContent: "flex-end",
          alignItems: "center",
          fontFamily: "IBM Plex Sans",
          fontSize: 28,
          fontWeight: 600,
          color: "#72644a",
          borderTop: "2px solid #b9a779",
          paddingTop: 24,
        }}
      >
        <span style={{ display: "flex" }}>{CANONICAL_HOST}</span>
      </div>
    </div>,
    {
      ...size,
      fonts: [
        {
          name: "Instrument Serif",
          data: instrument,
          style: "normal",
          weight: 400,
        },
        {
          name: "Instrument Serif Italic",
          data: instrumentItalic,
          style: "italic",
          weight: 400,
        },
        { name: "IBM Plex Sans", data: plex, style: "normal", weight: 600 },
      ],
    },
  );
}
