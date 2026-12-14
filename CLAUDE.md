# CLAUDE.md — E2M2 Website

## Overview

This is the [E2M2](https://e2m2.org) website: an [Astro](https://astro.build) static site deployed as a Cloudflare Worker (static assets). It shares its base structure with the [Brook Lab website](https://brooklab.org) ([brooklabteam/www](https://github.com/brooklabteam/www)).

**Not Jekyll or Netlify any more (since 2026-12-12).** The site moved from Netlify to the Cloudflare Worker `www-e2m2` the same day, and was ported to Astro after [brooklabteam/www-ekipafanihy](https://github.com/brooklabteam/www-ekipafanihy) (the pilot); see `brooklabteam/www-infra` `topics/ssg-migration.md`. The [brooklabteam/www CLAUDE.md](https://github.com/brooklabteam/www/blob/main/CLAUDE.md) is the closest sibling, but this site has no news posts.

## Local Development

```bash
npm install        # first time or after package.json changes
npm run dev        # Astro dev server at http://localhost:4321
npm run build      # build to _site (what Cloudflare deploys)
node scripts/check-links.mjs   # internal link check on _site (CI runs it)
```

Node is pinned in `.node-version`.

## Structure

- `src/pages/*.md`: the pages. The file name is the URL (`preparation.md` is `/preparation`, `archives/2025.md` is `/archives/2025`). Front matter: `layout: ../layouts/Page.astro` (add one `../` per folder level; `Home.astro` for the home page) and `title`.
- `src/layouts/` (`Base`, `Home`, `Page`) and `src/components/` (`Head`, `Header`, `Footer`): the page chrome. The navigation links, including the "Previous years" dropdown, are hardcoded in `Header.astro`; the active link is chosen from the page title. **Adding a new year:** add `src/pages/archives/<year>.md` and a `public/assets/<year>/` folder, add the year to `years` in `Header.astro`, and point both the "Syllabus" item in `Header.astro` and the redirect in `public/syllabus.html` at the newest year.
- `src/pages/404.astro`, `sitemap.xml.ts`, `robots.txt.ts`: the 404 page and the generated files, at the same URLs as before. The sitemap lists the pages plus every `.html` and `.pdf` under `public/` (file names are percent-encoded and XML-escaped).
- `src/site.mjs`: site title, description and URL.
- `src/integrations/outbound-ref.mjs`: adds `?ref=e2m2.org` to links to other sites in built pages (not to files in `public/`).
- `public/`: copied as is. `public/assets/` is the images, `style.css` and the year folders of course material (`assets/2018/` … `assets/2025/`); `public/syllabus.html` redirects `/syllabus` to the newest year; `public/_redirects` is the redirect list; `public/.assetsignore` keeps files out of the deploy (see below).
- `planning_e2m2/`: internal planning documents. They live outside `public/` and `src/`, so they are **not** published.
- `astro.config.mjs`: `outDir: "_site"` and `build.format: "file"`, so `preparation.html` is served at `/preparation`, with no trailing slash, and `wrangler.jsonc` stays the same.

**Markdown notes (kramdown to Astro):** a blank line ends an HTML block, so don't indent HTML after a blank line (it renders as a code block). A bare `*` between two inline tags (for example `<sup>*</sup>`) is read as emphasis, so write `&#42;`.

**Downloadable `.Rmd` and `.qmd` files** under `public/assets/` are served exactly as stored. Jekyll used to strip their YAML header on the way out; they now keep it.

**No `_posts/` directory:** the site has no news posts.

## Files over 25 MiB

Cloudflare Workers static assets reject any file over 25 MiB, and one oversized file fails the whole deploy ("Asset too large"). Big files are handled like this:

- The file stays in the repo, at its current path, so the existing links keep working.
- It is listed in `public/.assetsignore` (Astro copies it into `_site`). Wrangler skips listed files when it uploads `_site`.
- `public/_redirects` has a `302` from the old path to the file on GitHub (`https://raw.githubusercontent.com/brooklabteam/www-e2m2/main/public/<path>`). On the Worker, that is what serves the URL.

**When adding a file over 25 MiB** (check with `find public -size +25M`), add its path to `public/.assetsignore` and a matching redirect line to `public/_redirects`. GitHub rejects pushes of files over 100 MB, so anything bigger needs a different home. The repo must stay public for the GitHub links to work. GitHub's raw URLs are fine for a class, but they aren't a CDN. Office lock files (`~$*`) and `.Rapp.history` are in `.gitignore` and must not be committed; `public/.assetsignore` also lists them as a safety net so a stray copy is never deployed (Jekyll never published them either).

## Cloudflare Worker

The site runs as the Cloudflare Worker `www-e2m2` (moved from Netlify in December 2026; the Netlify site and account are deleted). Workers Builds builds `main` with `npm run build` (set in the dashboard) and runs `npx wrangler deploy`. Preview builds for other branches and PRs have their own build command in the same Builds settings, and each branch Preview copies it when it is first created, so set `npm run build` there before the first push of a branch. Hosting and DNS details live in `brooklabteam/www-infra`.

- `wrangler.jsonc`: serves `_site`, runs `src/worker.js` first only for `/pio/*`, and enables `workers.dev` preview URLs. The production domain is a Custom Domain set in the dashboard, not here.
- `src/worker.js`: the Plausible proxy. `ANALYTICS_HOSTS` is the one per-site line; canonical copy is `www-infra/shared/src/worker.js`. Only `e2m2.org` forwards to Plausible; previews and `workers.dev` get an inert response.
- `package.json` has Astro and `wrangler`; `.node-version` pins Node. CI runs `npm run build`, the link check, `npm audit --audit-level=high` and `wrangler deploy --dry-run`.
- `public/_redirects` rules need an explicit status code (e.g. `301`): Cloudflare defaults to 302 when none is written. CI enforces this.
- File names no longer need to be ASCII (that rule was for Jekyll on Workers Builds), but keep redirects for any renamed published file, written percent-encoded.
- `scripts/access_guard.py` and `.github/workflows/guard.yml`: a daily guard that checks, with no credentials, that `e2m2.org` answers 200 on `/` and 404 on unknown paths, and that the Worker's `www-e2m2.carabrook.workers.dev` URL sends you to the Cloudflare Access login, refuses you, or doesn't exist. Every `workers.dev` address is meant to be behind Access (`www-infra` `decisions.md`, 2026-12-13); Preview URLs aren't checked. A red run means the site may be offline or the side door open: check Access in the Cloudflare dashboard first. It only alerts; it changes nothing. Canonical copy is in `www-infra/shared/`; only the two `SITE_` lines in the script differ per site.
