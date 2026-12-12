// Site-wide values (Jekyll's _config.yml: title, description, url).
export const site = {
  title: "E2M2",
  description: "E2M2",
  url: "https://e2m2.org",
};

// Jekyll's page.url for a built page: "/" for the home page, "/preparation" for preparation.html, "/404.html" for the 404 page.
export function pageUrl(pathname) {
  if (pathname === "/404.html" || pathname === "/404") return "/404.html";
  const p = pathname.replace(/\.html$/, "").replace(/\/$/, "");
  return p === "" || p === "/index" ? "/" : p;
}
