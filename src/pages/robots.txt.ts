import { site } from "../site.mjs";

export function GET() {
  return new Response(`Sitemap: ${site.url}/sitemap.xml\n`, { headers: { "Content-Type": "text/plain; charset=utf-8" } });
}
