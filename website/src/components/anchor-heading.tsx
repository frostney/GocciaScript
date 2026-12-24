import type { ReactNode } from "react";

function slugify(text: string): string {
  return text
    .toLowerCase()
    .normalize("NFKD")
    .replace(/[̀-ͯ]/g, "")
    .replace(/[^a-z0-9]+/g, "-")
    .replace(/^-+|-+$/g, "");
}

function extractText(node: ReactNode): string {
  if (typeof node === "string") return node;
  if (typeof node === "number") return String(node);
  if (Array.isArray(node)) return node.map(extractText).join("");
  if (
    node &&
    typeof node === "object" &&
    "props" in node &&
    node.props &&
    typeof node.props === "object" &&
    "children" in node.props
  ) {
    return extractText((node.props as { children: ReactNode }).children);
  }
  return "";
}

type Props = { id?: string; children: ReactNode; className?: string };

function AnchorLink({ slug }: { slug: string }) {
  return (
    <a
      href={`#${slug}`}
      className="heading-anchor"
      aria-label="Link to this section"
    >
      #
    </a>
  );
}

function AnchorHeading({
  as: Tag,
  id,
  children,
  className,
}: Props & { as: "h1" | "h2" | "h3" }) {
  const slug = id ?? slugify(extractText(children));
  return (
    <Tag
      id={slug}
      className={`anchor-heading${className ? ` ${className}` : ""}`}
    >
      {children}
      <AnchorLink slug={slug} />
    </Tag>
  );
}

export function AnchorH1(props: Props) {
  return <AnchorHeading as="h1" {...props} />;
}

export function AnchorH2(props: Props) {
  return <AnchorHeading as="h2" {...props} />;
}

export function AnchorH3(props: Props) {
  return <AnchorHeading as="h3" {...props} />;
}

export { extractText, slugify };
