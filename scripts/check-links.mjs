#!/usr/bin/env node
// Internal link check for the built site (_site), replacing HTMLProofer's --disable-external run.
// Checks, on every built page: <a href>, <img src>, <script src>, <link href> that point at this
// site exist (as a file, a clean URL like /team -> team.html, or a _redirects source), that anchors
// (#id) exist on the target page, and that every <img> has an alt attribute. External URLs and the
// /pio Plausible proxy are skipped.
import { readFileSync, readdirSync, statSync, existsSync } from "node:fs";
import { join, posix } from "node:path";

const root = "_site";
const hostname = new URL(process.env.SITE_URL || "https://e2m2.org").host;

function walk(dir) {
  return readdirSync(dir).flatMap((n) => {
    const p = join(dir, n);
    return statSync(p).isDirectory() ? walk(p) : [p];
  });
}
const files = walk(root).map((p) => "/" + p.slice(root.length + 1));
const fileSet = new Set(files);
const redirects = new Set(
  (existsSync(join(root, "_redirects")) ? readFileSync(join(root, "_redirects"), "utf8") : "")
    .split("\n").map((l) => l.trim()).filter((l) => l && !l.startsWith("#")).map((l) => l.split(/\s+/)[0]),
);

function resolves(path) {
  if (fileSet.has(path) || redirects.has(path)) return path;
  const p = path.replace(/\/$/, "");
  for (const c of [p, `${p}.html`, `${p}/index.html`]) if (c && fileSet.has(c)) return c;
  if (path === "/" && fileSet.has("/index.html")) return "/index.html";
  return null;
}

const idCache = new Map();
function ids(file) {
  if (!idCache.has(file)) {
    const html = readFileSync(join(root, file), "utf8");
    idCache.set(file, new Set([...html.matchAll(/\b(?:id|name)="([^"]*)"/g)].map((m) => m[1])));
  }
  return idCache.get(file);
}

// Remove <!-- ... --> comments by scanning (not by a regex replace, which can leave a "<!--" behind).
function stripComments(html) {
  let out = "";
  let i = 0;
  for (;;) {
    const start = html.indexOf("<!--", i);
    if (start < 0) return out + html.slice(i);
    out += html.slice(i, start);
    const end = html.indexOf("-->", start + 4);
    if (end < 0) return out; // unterminated comment: the rest is comment
    i = end + 3;
  }
}

const errors = [];
for (const page of files.filter((f) => f.endsWith(".html") && !f.startsWith("/assets/"))) {
  const html = stripComments(readFileSync(join(root, page), "utf8"));
  for (const m of html.matchAll(/<img\b[^>]*>/gi)) {
    if (!/\balt=/i.test(m[0])) errors.push(`${page}: <img> without alt: ${m[0].slice(0, 90)}`);
  }
  const refs = [...html.matchAll(/<(?:a|link)\b[^>]*?\bhref="([^"]*)"/gi), ...html.matchAll(/<(?:img|script)\b[^>]*?\bsrc="([^"]*)"/gi)].map((m) => m[1]);
  for (let ref of refs) {
    ref = ref.replaceAll("&amp;", "&");
    if (/^(mailto:|tel:|data:|javascript:)/i.test(ref)) continue;
    let url;
    try { url = new URL(ref, `https://${hostname}${page === "/index.html" ? "/" : page}`); } catch { errors.push(`${page}: bad URL ${ref}`); continue; }
    if (url.host !== hostname) continue; // external: not checked here
    if (url.pathname.startsWith("/pio/")) continue; // Plausible proxy, served by the Worker
    const target = resolves(decodeURIComponent(url.pathname));
    if (!target) { errors.push(`${page}: broken link ${ref}`); continue; }
    if (url.hash.length > 1 && target.endsWith(".html") && !ids(target).has(decodeURIComponent(url.hash.slice(1)))) {
      errors.push(`${page}: missing anchor ${ref}`);
    }
  }
}
if (errors.length) {
  console.error(`ERROR: ${errors.length} problem(s):\n` + errors.map((e) => "  " + e).join("\n"));
  process.exit(1);
}
console.log(`OK: checked ${files.filter((f) => f.endsWith(".html") && !f.startsWith("/assets/")).length} pages, no broken internal links or images without alt`);
