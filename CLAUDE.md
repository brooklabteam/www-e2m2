# CLAUDE.md — E2M2 Website

## Overview

This is the [E2M2](https://e2m2.org) website — a Jekyll static site deployed via Netlify, built on the same base structure as the [Brook Lab website](https://brooklab.org).

Refer to the [brooklabteam/www CLAUDE.md](https://github.com/brooklabteam/www/blob/main/CLAUDE.md) for shared documentation on:
- Local development setup
- Repository structure conventions
- Adding news posts
- Navigation editing
- Site configuration
- Deployment via Netlify and GitHub Actions CI

## Cloudflare Worker (prepared; Netlify still serves production)

The repo is ready to run as the Cloudflare Worker `www-e2m2`, but **Netlify still serves e2m2.org until the cutover (its Plausible proxy is gone, so analytics is off until then)** (see `brooklabteam/www-infra` `TODO.md`, "Next big project", phase 2). Nothing here changes Netlify's behaviour.

- `wrangler.jsonc`: Worker `www-e2m2`, serves `_site`, runs `src/worker.js` first only for `/pio/*`, enables `workers.dev` preview URLs. The production domain is a Custom Domain set in the dashboard on cutover day.
- `src/worker.js`: the Plausible proxy. `ANALYTICS_HOSTS` is the one per-site line; canonical copy is `www-infra/shared/src/worker.js`. Only `e2m2.org` forwards to Plausible; previews and `workers.dev` get an inert response. The old Netlify `200` rewrites were removed from `_redirects`, so analytics only works once the Worker serves the site.
- `package.json` exists only for `wrangler`; `.node-version` pins Node. CI runs `wrangler deploy --dry-run` to validate the config.
- `_redirects` rules need an explicit status code (e.g. `301`): Cloudflare defaults to 302, Netlify to 301. Netlify-only syntax (`301!`, an inline `# comment`) is not used; there are no external `200` rewrites. CI enforces the status code.

**File names must be plain ASCII.** An accented name makes Jekyll fail (`Encoding::UndefinedConversionError`) on Workers Builds, which has no UTF-8 locale. CI checks this. If you must rename a published file, add a `301` from the old (percent-encoded) path to `_redirects`.

## E2M2-Specific Differences

**Site config:** `_config.yml` sets `title: E2M2`, `url: https://e2m2.org`. The `_redirects` file (Netlify redirects) is included via `include:` in `_config.yml`.

**No `_posts/` directory:** This site does not use the Jekyll blog/news post system.

**Year-based asset folders:** Past event materials are organized under `assets/` by year (e.g., `assets/2024/`, `assets/2025/`).

**Top-level pages:**

| File | URL | Notes |
|---|---|---|
| `index.md` | `/` | `layout: home` |
| `syllabus.html` | `/syllabus` | Current year syllabus |
| `preparation.md` | `/preparation` | Pre-course preparation |
| `acknowledgements.md` | `/acknowledgements` | |
| `archives/` | `/archives` | Past year content |
| `planning_e2m2/` | — | Internal planning docs (not served as pages) |

## Files over 25 MiB

Cloudflare Workers static assets reject any file over 25 MiB, and one oversized file fails the whole deploy ("Asset too large"). The site is on Netlify today, which has no such limit, but it is being prepared for a move to Workers, so big files are handled like this:

- The file stays in the repo, at its current path, so the existing links keep working.
- It is listed in `.assetsignore` (published into `_site` via `include:` in `_config.yml`). Wrangler skips listed files when it uploads `_site`. Netlify ignores this file.
- `_redirects` has a `302` from the old path to the file on GitHub (`https://raw.githubusercontent.com/brooklabteam/www-e2m2/main/<path>`). On a Worker, that is what serves the URL. On Netlify the real file still exists and wins over the redirect, so nothing changes there.

**When adding a file over 25 MiB** (check with `find assets -size +25M`), add its path to `.assetsignore` and a matching redirect line to `_redirects`. GitHub rejects pushes of files over 100 MB, so anything bigger needs a different home. The repo must stay public for the GitHub links to work. GitHub's raw URLs are fine for a class, but they aren't a CDN.
