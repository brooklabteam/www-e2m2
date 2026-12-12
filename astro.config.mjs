// Astro config for e2m2.org (static output). Mirrors what the Jekyll build produced:
//  - output goes to _site, so wrangler.jsonc (assets.directory) and the CI dry run don't change;
//  - format "file" emits preparation.html (served at /preparation by Workers' html_handling), like Jekyll did;
//  - outbound links get ?ref=<hostname> after the build (src/integrations/outbound-ref.mjs).
import { defineConfig } from "astro/config";
import outboundRef from "./src/integrations/outbound-ref.mjs";

export default defineConfig({
  site: "https://e2m2.org",
  output: "static",
  outDir: "_site",
  trailingSlash: "ignore",
  build: { format: "file" },
  integrations: [outboundRef()],
});
