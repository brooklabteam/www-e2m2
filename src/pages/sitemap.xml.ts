// Same URL and shape as jekyll-sitemap's /sitemap.xml (@astrojs/sitemap would emit /sitemap-index.xml).
// jekyll-sitemap lists every Markdown page, then every static .html/.pdf file (not under a "_" folder or
// a dot-file). Its <lastmod> on static files was the build machine's checkout time, so it changed on every
// deploy and said nothing about the file; it is left out here.
import { readdirSync } from "node:fs";
import { site, pageUrl } from "../site.mjs";

function staticFiles(dir: string, prefix = ""): string[] {
  const out: string[] = [];
  for (const e of readdirSync(dir, { withFileTypes: true }).sort((a, b) => (a.name < b.name ? -1 : 1))) {
    if (e.name.startsWith("_") || e.name.startsWith(".") || e.name.startsWith("~")) continue;
    if (e.isDirectory()) out.push(...staticFiles(`${dir}/${e.name}`, `${prefix}/${e.name}`));
    else if (/\.(html?|pdf)$/i.test(e.name)) out.push(`${prefix}/${e.name}`);
  }
  return out;
}

// File names come from the disk: percent-encode them (jekyll-sitemap wrote spaces as %20) and escape them
// before they go into the XML.
const xml = (s: string) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;").replace(/'/g, "&apos;");

export function GET() {
  const pages = Object.keys(import.meta.glob("./**/*.md")) // every Markdown page; the 404 page is not one
    .map((f) => pageUrl("/" + f.replace("./", "").replace(/\.md$/, "")))
    .sort();
  const files = staticFiles("public");
  const urls = [...pages, ...files];
  const body = `<?xml version="1.0" encoding="UTF-8"?>
<urlset xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xsi:schemaLocation="http://www.sitemaps.org/schemas/sitemap/0.9 http://www.sitemaps.org/schemas/sitemap/0.9/sitemap.xsd" xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
${urls.map((u) => `<url>\n<loc>${xml(site.url + encodeURI(u))}</loc>\n</url>`).join("\n")}
</urlset>
`;
  return new Response(body, { headers: { "Content-Type": "application/xml; charset=utf-8" } });
}
