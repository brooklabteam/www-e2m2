// Port of _plugins/outbound_ref_param.rb: tag outbound links with ?ref=<site hostname> at build
// time, so referrer analytics on the destination show traffic came from this site.
//
// Only rendered pages are processed (like Jekyll's :pages/:documents post_render hook). Files in
// public/ (static assets, saved HTML) and non-HTML output are left alone.
import { readFile, writeFile } from "node:fs/promises";
import { fileURLToPath } from "node:url";

const HREF_ATTR = /(<a\s[^>]*\bhref=")([^"]*)(")/gi;

// Decode the five entities the Ruby plugin handled, in ONE pass (so "&amp;quot;" becomes "&quot;",
// not a quote). The Ruby version chained the replacements, which double-unescaped that input.
const ENTITIES = { "&amp;": "&", "&quot;": '"', "&#39;": "'", "&lt;": "<", "&gt;": ">" };
function unescapeHtml(s) {
  return s.replace(/&(?:amp|quot|#39|lt|gt);/g, (m) => ENTITIES[m]);
}

// Only http(s) URLs with a host are candidates (Ruby: URI::HTTP / URI::HTTPS).
function parseHttp(href) {
  const m = /^(https?):\/\/([^\/?#]*)([^?#]*)(?:\?([^#]*))?(#.*)?$/i.exec(href);
  if (!m) return null;
  const [, scheme, authority, path, query, fragment] = m;
  const host = authority.replace(/^.*@/, "").replace(/:\d+$/, "").toLowerCase();
  return { scheme, authority, path, query, fragment: fragment ?? "", host };
}

export function tag(content, hostname) {
  return content.replace(HREF_ATTR, (whole, pre, rawHref, post) => {
    const href = unescapeHtml(rawHref);
    // Ruby's URI.parse raised on these and the link was left alone; so do we (this also keeps a
    // decoded quote from ending the href attribute when we write the URL back).
    if (/[\s"<>]/.test(href)) return whole;
    const u = parseHttp(href);
    if (!u) return whole;
    if (u.host === hostname.toLowerCase()) return whole;
    const params = new URLSearchParams(u.query ?? "");
    if (params.has("ref")) return whole;
    params.append("ref", hostname);
    const out = `${u.scheme}://${u.authority}${u.path}?${params.toString()}${u.fragment}`;
    return pre + out.replaceAll("&", "&amp;") + post;
  });
}

export default function outboundRef() {
  let hostname;
  return {
    name: "outbound-ref",
    hooks: {
      "astro:config:done": ({ config }) => {
        hostname = new URL(config.site).host;
      },
      "astro:build:done": async ({ pages, dir }) => {
        const root = fileURLToPath(dir);
        for (const { pathname } of pages) {
          const p = pathname.replace(/\/$/, "");
          const file = p === "" ? "index.html" : p.endsWith(".html") ? p : `${p}.html`;
          let html;
          try {
            html = await readFile(root + file, "utf8");
          } catch {
            continue; // not an HTML page (e.g. an endpoint)
          }
          const tagged = tag(html, hostname);
          if (tagged !== html) await writeFile(root + file, tagged);
        }
      },
    },
  };
}
