import { ImageResponse } from "next/og";
import { LOGO_LIGHT_COLORS, LogoMark } from "@/components/logo-mark";

export const size = { width: 180, height: 180 };
export const contentType = "image/png";

// iOS shows a transparent icon on black, so the mark sits on the paper colour.
export default function AppleIcon() {
  return new ImageResponse(
    <div
      style={{
        width: "100%",
        height: "100%",
        display: "flex",
        alignItems: "center",
        justifyContent: "center",
        background: "#f4ecd8",
      }}
    >
      <LogoMark size={124} {...LOGO_LIGHT_COLORS} />
    </div>,
    size,
  );
}
