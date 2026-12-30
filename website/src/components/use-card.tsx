"use client";

import { AspectRatio } from "@astryxdesign/core/AspectRatio";
import { Card } from "@astryxdesign/core/Card";
import { Heading } from "@astryxdesign/core/Heading";
import { HStack } from "@astryxdesign/core/HStack";
import { IconButton } from "@astryxdesign/core/IconButton";
import { Link } from "@astryxdesign/core/Link";
import { Overlay } from "@astryxdesign/core/Overlay";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { type PointerEvent, useCallback, useState } from "react";
import { PauseIcon, RunIcon } from "@/components/icons";
import type { UseCase } from "@/lib/home";

const REDUCED_MOTION = "(prefers-reduced-motion: reduce)";

/** Whether a pointer over the card plays its clip. A tap is no hover: it
 *  reports the pointer as entering, and never as leaving while the finger is
 *  off the screen. */
export const playsOnHover = (pointerType: string, wantsLessMotion: boolean) =>
  pointerType === "mouse" && !wantsLessMotion;

/** A clip over its picture. It has nothing to show until its file is there, so
 *  it fades in once it plays. */
function Clip({
  src,
  label,
  onFail,
}: {
  src: string;
  label: string;
  onFail: () => void;
}) {
  const [hasStarted, setStarted] = useState(false);
  // Chrome leaves a muted video with `autoplay` standing when React adds it to
  // the page. A clip that leaves the page before it starts has not failed.
  const start = useCallback(
    (video: HTMLVideoElement | null) => {
      video?.play().catch(() => {
        if (video.isConnected) onFail();
      });
    },
    [onFail],
  );
  return (
    <video
      ref={start}
      className={hasStarted ? "use-clip use-clip-started" : "use-clip"}
      src={src}
      aria-label={label}
      muted
      loop
      playsInline
      onPlaying={() => setStarted(true)}
      onError={onFail}
    />
  );
}

/** Something to build with the engine. Its clip plays while a mouse is over
 *  the card, unless the visitor asked for less motion. The button plays it
 *  until it is pressed again, mouse or not. The video is loaded when it first
 *  plays. */
export function UseCard({ id, title, text, clip, links = [] }: UseCase) {
  const [isHovered, setHovered] = useState(false);
  const [isPressed, setPressed] = useState(false);
  const isPlaying = isPressed || isHovered;
  const stop = useCallback(() => {
    setPressed(false);
    setHovered(false);
  }, []);
  const enter = ({ pointerType }: PointerEvent) =>
    setHovered(
      playsOnHover(pointerType, window.matchMedia(REDUCED_MOTION).matches),
    );
  return (
    <VStack
      gap={4}
      as="article"
      onPointerEnter={enter}
      onPointerLeave={() => setHovered(false)}
    >
      <Card padding={0} width="100%">
        <Overlay
          scrim={false}
          position="bottom"
          content={
            // Dark on every clip, light or dark, in both themes.
            <Card variant="code" padding={0}>
              <IconButton
                variant="ghost"
                label={`${isPressed ? "Stop" : "Play"} the clip: ${title}`}
                icon={
                  isPressed ? <PauseIcon size={14} /> : <RunIcon size={14} />
                }
                onClick={isPressed ? stop : () => setPressed(true)}
              />
            </Card>
          }
        >
          <AspectRatio ratio={16 / 10} fit="cover">
            {/* biome-ignore lint/performance/noImgElement: a small file of its own size */}
            <img src={`/home/${id}.webp`} alt={clip} loading="lazy" />
            {isPlaying && (
              <Clip src={`/home/${id}.mp4`} label={clip} onFail={stop} />
            )}
          </AspectRatio>
        </Overlay>
      </Card>
      <VStack gap={2}>
        <Heading level={3}>{title}</Heading>
        <Text color="secondary" display="block" textWrap="pretty">
          {text}
        </Text>
        {links.length > 0 && (
          <HStack gap={5} wrap="wrap">
            {links.map(({ href, label }) => (
              <Link key={href} href={href} color="primary" hasUnderline>
                {label}
              </Link>
            ))}
          </HStack>
        )}
      </VStack>
    </VStack>
  );
}
