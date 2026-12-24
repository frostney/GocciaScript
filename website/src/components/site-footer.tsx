import { HStack } from "@astryxdesign/core/HStack";
import { Link } from "@astryxdesign/core/Link";
import { Section } from "@astryxdesign/core/Section";
import { Text } from "@astryxdesign/core/Text";
import { VStack } from "@astryxdesign/core/VStack";
import { GITHUB_REPO_URL } from "@/lib/github";

const LINKS = [
  { label: "Questions and answers", href: "/docs/questions" },
  { label: "Changelog", href: `${GITHUB_REPO_URL}/blob/main/CHANGELOG.md` },
  { label: "Licence", href: `${GITHUB_REPO_URL}/blob/main/LICENSE` },
] as const;

export function SiteFooter() {
  return (
    <VStack as="footer">
      <Section variant="page-foot">
        <HStack gap={6} wrap="wrap">
          <Text type="supporting">© 2026 GocciaScript contributors</Text>
          {LINKS.map(({ href, label }) => (
            <Link
              key={href}
              href={href}
              type="supporting"
              color="secondary"
              hasUnderline
            >
              {label}
            </Link>
          ))}
        </HStack>
      </Section>
    </VStack>
  );
}
