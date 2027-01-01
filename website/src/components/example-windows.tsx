"use client";

import { Button } from "@astryxdesign/core/Button";
import { Divider } from "@astryxdesign/core/Divider";
import { Grid } from "@astryxdesign/core/Grid";
import { HStack } from "@astryxdesign/core/HStack";
import { Text } from "@astryxdesign/core/Text";
import { TextInput } from "@astryxdesign/core/TextInput";
import { VStack } from "@astryxdesign/core/VStack";
import { type Ref, useEffect, useRef, useState } from "react";
import { PanelOutput } from "@/components/code-panel";
import type {
  Connections,
  HttpAnswer,
  OpenSocket,
  Served,
} from "@/lib/example-connections";
import {
  answerDocument,
  type FrameMessage,
  linkedFile,
  linkedPath,
  siteDocument,
  visitorDocument,
  WINDOW_DOCUMENT,
} from "@/lib/example-documents";
import type { PageRun } from "@/lib/example-folders";
import type { Files } from "@/lib/example-run";

const reasonOf = (error: unknown) =>
  error instanceof Error ? error.message : String(error);

/** A page of a program, without an origin of its own: it can run its scripts
 *  and reach nothing of this site. Each page gets a frame of its own, and only
 *  once there is one: Chrome often never draws a sandboxed frame whose document
 *  changes soon after it was made. */
function Frame({
  title,
  html,
  height = 320,
  onMessage,
  onLoad,
  ref,
}: {
  title: string;
  html: string;
  height?: number;
  onMessage: (message: FrameMessage) => void;
  onLoad?: () => void;
  ref?: Ref<HTMLIFrameElement>;
}) {
  const own = useRef<HTMLIFrameElement>(null);
  useEffect(() => {
    const listen = ({ source, data }: MessageEvent) => {
      const isOurs = source && source === own.current?.contentWindow;
      // The program's own page can send anything.
      if (isOurs && typeof data === "object" && data !== null) onMessage(data);
    };
    window.addEventListener("message", listen);
    return () => window.removeEventListener("message", listen);
  });
  if (!html) return <VStack height={height} />;
  return (
    <iframe
      key={html}
      ref={(frame) => {
        own.current = frame;
        if (typeof ref === "function") ref(frame);
        else if (ref) ref.current = frame;
      }}
      title={title}
      sandbox="allow-scripts allow-forms"
      srcDoc={html}
      width="100%"
      height={height}
      onLoad={onLoad}
    />
  );
}

/** A site that a program has written, to click through. */
export function SiteWindow({ first, files }: { first: string; files: Files }) {
  const [page, setPage] = useState(first);
  const [away, setAway] = useState("");
  if (files[page] === undefined) return null;
  return (
    <>
      <Divider />
      <HStack padding={3} gap={3} wrap="wrap" vAlign="center">
        {page !== first && (
          <Button
            size="sm"
            variant="secondary"
            label="Back to the start"
            onClick={() => {
              setPage(first);
              setAway("");
            }}
          />
        )}
        <Text type="code">{page}</Text>
        <Text color="dimmed" aria-live="polite">
          {away &&
            `${away} is not a page of this site, so you can't open it here.`}
        </Text>
      </HStack>
      <Divider />
      <Frame
        title={`${page}, as the program wrote it`}
        html={siteDocument(page, files)}
        height={400}
        onMessage={(message) => {
          if (!("href" in message)) return;
          const next = linkedFile(message.href, page, files);
          setAway(next ? "" : message.href);
          if (next) setPage(next);
        }}
      />
    </>
  );
}

const METHODS = ["GET", "POST"];

type Exchange =
  | { state: "waiting" }
  | { state: "answered"; answer: HttpAnswer }
  | { state: "failed"; reason: string };

/** An address bar for a server, with what it answers. */
function AddressBar({
  connections,
  requests,
}: {
  connections: Connections;
  requests: NonNullable<PageRun["requests"]>;
}) {
  const [method, setMethod] = useState(requests[0].method);
  const [path, setPath] = useState(requests[0].path);
  const [body, setBody] = useState(requests[0].body ?? "");
  /** The request whose answer is shown; the fields may have changed since. */
  const [asked, setAsked] = useState({ method, path });
  const [exchange, setExchange] = useState<Exchange | null>(null);
  const [away, setAway] = useState("");

  const send = async (one: { method: string; path: string; body?: string }) => {
    const path = one.path.startsWith("/") ? one.path : `/${one.path}`;
    setAway("");
    setMethod(one.method);
    setPath(path);
    if (one.body !== undefined) setBody(one.body);
    setAsked({ method: one.method, path });
    setExchange({ state: "waiting" });
    try {
      const sent = one.method === "GET" ? "" : (one.body ?? "");
      const answer = await connections.request(
        one.method,
        // What it sends for characters that a path cannot have.
        linkedPath(path, "/") ?? path,
        sent,
      );
      setExchange({ state: "answered", answer });
    } catch (error) {
      setExchange({ state: "failed", reason: reasonOf(error) });
    }
  };
  const sendFields = () => send({ method, path, body });
  const isWaiting = exchange?.state === "waiting";
  const request = `${asked.method} ${asked.path}`;

  return (
    <>
      <Divider />
      <VStack padding={3} gap={3}>
        <HStack gap={2} wrap="wrap" vAlign="center">
          <Text color="dimmed">Try</Text>
          {requests.map((one) => (
            <Button
              key={`${one.method} ${one.path}`}
              size="sm"
              variant="secondary"
              label={`${one.method} ${one.path}`}
              isDisabled={isWaiting}
              onClick={() => send(one)}
            />
          ))}
        </HStack>
        <HStack gap={2} wrap="wrap" vAlign="end">
          <HStack role="group" aria-label="Method" gap={1}>
            {METHODS.map((one) => (
              <Button
                key={one}
                label={one}
                variant={one === method ? "choice-on" : "choice"}
                aria-pressed={one === method}
                onClick={() => setMethod(one)}
              />
            ))}
          </HStack>
          <VStack width="16rem">
            <TextInput
              label="Path"
              isLabelHidden
              value={path}
              onChange={setPath}
              onEnter={sendFields}
              autoCapitalize="off"
              hasAutoCorrect={false}
              hasSpellCheck={false}
              width="100%"
            />
          </VStack>
          <Button
            variant="primary"
            label="Send"
            isLoading={isWaiting}
            onClick={sendFields}
          />
        </HStack>
        {method === "POST" && (
          <TextInput
            label="Body"
            value={body}
            onChange={setBody}
            onEnter={sendFields}
            autoCapitalize="off"
            hasAutoCorrect={false}
            hasSpellCheck={false}
            width="100%"
          />
        )}
      </VStack>
      {exchange && (
        <>
          <Divider />
          <PanelOutput
            isLive
            lines={[
              { text: request, tone: "dimmed" },
              ...(exchange.state === "answered"
                ? [
                    ...exchange.answer.head
                      .split("\n")
                      .map((text) => ({ text, tone: "dimmed" as const })),
                    ...exchange.answer.body
                      .trimEnd()
                      .split("\n")
                      .map((text) => ({ text })),
                  ]
                : []),
              ...(exchange.state === "failed"
                ? [
                    {
                      text: `Your request failed: ${exchange.reason}.`,
                      tone: "failed" as const,
                    },
                  ]
                : []),
            ]}
          />
          {exchange.state === "answered" &&
            exchange.answer.type.includes("text/html") && (
              <Frame
                title={`The answer to ${request}`}
                html={answerDocument(exchange.answer.body)}
                onMessage={(message) => {
                  if (!("href" in message)) return;
                  const { href, body } = message;
                  const next = linkedPath(href, asked.path);
                  if (!next) return setAway(href);
                  send({
                    method: body === undefined ? "GET" : "POST",
                    path: next,
                    body,
                  });
                }}
              />
            )}
          {away && (
            <PanelOutput
              isLive
              lines={[
                {
                  text: `${away} is on another server, so you can't open it here.`,
                  tone: "dimmed",
                },
              ]}
            />
          )}
        </>
      )}
    </>
  );
}

/** Where a visitor starts. */
const START = { path: "/" };

/** The server's page, as one visitor has it open. */
function VisitorWindow({
  connections,
  visitor,
}: {
  connections: Connections;
  visitor: string;
}) {
  const frame = useRef<HTMLIFrameElement>(null);
  const sockets = useRef(new Map<number, OpenSocket>());
  /** What the visitor has asked for last; null when the window is closed. */
  const [asked, setAsked] = useState<{ path: string; body?: string } | null>(
    START,
  );
  const isHere = asked !== null;
  const [html, setHtml] = useState("");
  const [failure, setFailure] = useState("");

  useEffect(() => {
    if (!asked) return;
    let isCurrent = true;
    const { path, body } = asked;
    connections.request(body === undefined ? "GET" : "POST", path, body).then(
      ({ body }) => isCurrent && setHtml(visitorDocument(body, visitor)),
      (error) => isCurrent && setFailure(reasonOf(error)),
    );
    return () => {
      isCurrent = false;
    };
  }, [connections, visitor, asked]);

  const go = (next: typeof asked) => {
    for (const socket of sockets.current.values()) socket.close();
    sockets.current.clear();
    setHtml("");
    setFailure("");
    setAsked(next);
  };

  const answer = (socket: number, message: object) =>
    frame.current?.contentWindow?.postMessage({ socket, ...message }, "*");
  const onMessage = (message: FrameMessage) => {
    if ("href" in message && asked) {
      const path = linkedPath(message.href, asked.path);
      if (path) go({ path, body: message.body });
    }
    if (!("socket" in message)) return;
    const { socket } = message;
    if ("path" in message)
      sockets.current.set(
        socket,
        connections.socket(message.path, {
          onOpen: () => answer(socket, { type: "open" }),
          onMessage: (text) => answer(socket, { type: "message", text }),
          onClose: () => answer(socket, { type: "close" }),
        }),
      );
    else if ("text" in message) sockets.current.get(socket)?.send(message.text);
    else sockets.current.get(socket)?.close();
  };

  return (
    <VStack>
      <HStack padding={3} gap={3} vAlign="center" hAlign="between">
        <Text>{visitor}</Text>
        <Button
          size="sm"
          variant="secondary"
          label={isHere ? "Close" : "Open again"}
          aria-label={`${isHere ? "Close" : "Open again"}: ${visitor}`}
          onClick={() => {
            go(isHere ? null : START);
          }}
        />
      </HStack>
      {failure ? (
        <PanelOutput
          isLive
          lines={[
            { text: `The page did not open: ${failure}.`, tone: "failed" },
          ]}
        />
      ) : (
        <Frame
          ref={frame}
          title={`The page as ${visitor} sees it`}
          html={html}
          onMessage={onMessage}
        />
      )}
    </VStack>
  );
}

/** What a program with a window of its own has drawn last. */
function ProgramWindow({
  title,
  drawing,
  replay,
}: {
  title: string;
  drawing: string;
  replay: Served["replay"];
}) {
  const frame = useRef<HTMLIFrameElement>(null);
  const draw = () =>
    frame.current?.contentWindow?.postMessage({ html: drawing }, "*");
  useEffect(draw, [drawing]);
  return (
    <>
      <Divider />
      <Frame
        ref={frame}
        title={`${title}: its window`}
        html={WINDOW_DOCUMENT}
        height={400}
        onLoad={draw}
        onMessage={(message) => {
          if ("event" in message) replay.send(message.event);
        }}
      />
    </>
  );
}

/** What a visitor uses of a program that waits for others: its address, its
 *  page in the windows of several people, or its own window. */
export function ProgramWindows({
  title,
  page,
  served,
  drawing,
}: {
  title: string;
  page: PageRun;
  served: Served;
  drawing: string | null;
}) {
  const { replay, connections } = served;
  return (
    <>
      {drawing !== null && (
        <ProgramWindow title={title} drawing={drawing} replay={replay} />
      )}
      {page.requests && (
        <AddressBar connections={connections} requests={page.requests} />
      )}
      {page.visitors && (
        <>
          <Divider />
          <Grid columns={{ minWidth: 240, max: 2 }} gap={3}>
            {page.visitors.map((visitor) => (
              <VisitorWindow
                key={visitor}
                visitor={visitor}
                connections={connections}
              />
            ))}
          </Grid>
        </>
      )}
    </>
  );
}
