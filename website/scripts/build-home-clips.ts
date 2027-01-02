#!/usr/bin/env bun

/**
 * Draws the clips of the home page's cards from `clips/clips.html`, with Bun's
 * browser (Chrome), and encodes them with ffmpeg (`brew install ffmpeg`):
 *
 *   public/home/<name>.mp4   the clip, without sound
 *   public/home/<name>.webp  the picture on show until it plays
 *
 * Run it after changing that page: `bun scripts/build-home-clips.ts [name …]`.
 * The clip `doom` needs the pictures of a recorded level, `<tic>.png`, in the
 * folder that DOOM_FRAMES names.
 */

import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { pathToFileURL } from "node:url";
import { $ } from "bun";

const FPS = 30;
const SIZE = { width: 560, height: 350 };

/** How long each clip is, and the second that is its picture. */
const CLIPS: Record<string, { seconds: number; poster: number; crf?: number }> =
  {
    // Moving pictures take far more room than drawn ones.
    doom: { seconds: 8.6, poster: 5, crf: 33 },
    lockstep: { seconds: 9, poster: 4.2 },
    clibrary: { seconds: 11, poster: 5 },
    takt: { seconds: 7.8, poster: 2.4 },
    durable: { seconds: 9.6, poster: 8.7 },
    requests: { seconds: 7.5, poster: 7 },
    dialect: { seconds: 9, poster: 2.6 },
    simulation: { seconds: 9, poster: 8.5 },
    mutation: { seconds: 8, poster: 4.2 },
    codemode: { seconds: 8.8, poster: 4 },
    pages: { seconds: 7.5, poster: 7 },
    sentinel: { seconds: 9.8, poster: 6.4 },
  };

const website = path.join(import.meta.dir, "..");
const out = path.join(website, "public/home");
const asked = process.argv.slice(2);
await mkdir(out, { recursive: true });

await using view = new Bun.WebView({ backend: "chrome", ...SIZE });
await view.navigate(pathToFileURL(path.join(website, "clips/clips.html")).href);
// Twice the pixels, for screens that show them.
await view.cdp("Emulation.setDeviceMetricsOverride", {
  ...SIZE,
  deviceScaleFactor: 2,
  mobile: false,
});

const doomFrames = process.env.DOOM_FRAMES;
if (doomFrames)
  await view.evaluate(
    `void (window.DOOM_FRAMES = ${JSON.stringify(pathToFileURL(doomFrames).href)})`,
  );

for (const name of asked.length > 0 ? asked : Object.keys(CLIPS)) {
  if (name === "doom" && !doomFrames) {
    console.log("doom is left out: DOOM_FRAMES names no folder of pictures");
    continue;
  }
  const { seconds, poster, crf = 24 } = CLIPS[name];
  const frames = await mkdtemp(path.join(tmpdir(), "goccia-clip-"));
  const picture = async (second: number, file: string) => {
    await view.evaluate(`render(${JSON.stringify(name)}, ${second})`);
    const format = file.endsWith(".webp") ? "webp" : "png";
    await Bun.write(file, await view.screenshot({ format, quality: 85 }));
  };
  try {
    for (let frame = 0; frame < seconds * FPS; frame++)
      await picture(
        frame / FPS,
        path.join(frames, `${String(frame).padStart(4, "0")}.png`),
      );
    await $`ffmpeg -v error -y -framerate ${FPS} -i ${frames}/%04d.png -c:v libx264 -preset veryslow -crf ${crf} -pix_fmt yuv420p -movflags +faststart -map_metadata -1 ${out}/${name}.mp4`;
    await picture(poster, path.join(out, `${name}.webp`));
    console.log(`public/home/${name}.mp4`);
  } finally {
    await rm(frames, { recursive: true });
  }
}
