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
