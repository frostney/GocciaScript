#!/usr/bin/env bun
/**
 * Renders the logo's raster copies from its SVG sources with ImageMagick
 * (`brew install imagemagick`). Run it from anywhere after changing a source.
 *
 *   logo.svg              -> website/public/logo.png     (256 px)
 *   website/src/app/icon.svg -> website/src/app/favicon.ico (16, 32, 48 px)
 *
 * icon.svg is the mark drawn for small sizes. The other places draw the mark
 * themselves (website/src/components/logo-mark.tsx).
 */

import { $ } from "bun";
import { join } from "node:path";

if (!Bun.which("magick")) {
  console.error(
    "ImageMagick is missing; install it with `brew install imagemagick`.",
  );
  process.exit(1);
}

$.cwd(join(import.meta.dir, ".."));

// 1536 dpi draws each source at 1024 px or more, so every size is scaled down.
await $`magick -background none -density 1536 logo.svg -resize 256x256 -depth 8 -strip website/public/logo.png`;
await $`magick -background none -density 1536 website/src/app/icon.svg -strip -define icon:auto-resize=48,32,16 website/src/app/favicon.ico`;

console.log("wrote website/public/logo.png and website/src/app/favicon.ico");
