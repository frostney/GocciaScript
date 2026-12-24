/** The mark's outlines, in a 64 by 64 box: a cup, and the drop above it. */
export const LOGO_CUP =
  "M4 38H46C63 33 66 54 43 54Q38 62 26 62C12 62 5 52 4 38Z M47 42Q47 46 45 50C58 49 58 39 47 42Z";
export const LOGO_DROP =
  "M27 1C24 10 14 15 14 22A13 11 0 0 0 40 22C40 15 30 10 27 1Z M18 22Q19 27 25 29C20 30 16 27 18 22Z";

/** The light theme's colours, for an image that has no style sheet. */
export const LOGO_LIGHT_COLORS = { cup: "#2d4a2b", drop: "#b8651b" };

/**
 * The GocciaScript mark, in the page theme's colours. An image generator
 * passes `LOGO_LIGHT_COLORS`. Text beside the mark, or the element around it,
 * names it.
 */
export function LogoMark({
  size,
  cup = "var(--forest)",
  drop = "var(--logo-drop)",
}: {
  size: number;
  cup?: string;
  drop?: string;
}) {
  return (
    <svg
      xmlns="http://www.w3.org/2000/svg"
      viewBox="0 0 64 64"
      width={size}
      height={size}
      aria-hidden="true"
    >
      <path fill={cup} fillRule="evenodd" d={LOGO_CUP} />
      <path fill={drop} fillRule="evenodd" d={LOGO_DROP} />
    </svg>
  );
}
