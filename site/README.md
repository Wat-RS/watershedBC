# watershedbc.ca landing page

A static page served at https://watershedbc.ca by Cloudflare Pages. It exists so search engines can
find watershedBC: shinyapps.io blocks all crawlers (`robots.txt: Disallow: /`), so the app itself can
never be indexed. The page describes the tool and links to the app at
https://watershed-rs.shinyapps.io/watershedBC/.

`site/` is listed in `.rscignore`, so it is not uploaded to shinyapps.io with the app.

| File | Purpose |
|---|---|
| `index.html` | The page: plain HTML, with title, description and Open Graph tags for search and link previews |
| `images/` | `hero.webp` (from `www/images/guide/map_results.webp`), `watershedbc-wordmark.svg`, `favicon.ico`, `og.jpg` (1200×630 link preview) |
| `robots.txt`, `sitemap.xml` | Let crawlers in and point them to the sitemap |
| `_redirects` | `watershedbc.ca/app` → the Shiny app |
| `_headers` | Caching for images, basic security headers |

## One-time setup in Cloudflare

1. **Create the Pages project.** Workers & Pages → Create → Pages → Connect to Git →
   `Wat-RS/watershedBC`, production branch `main`, framework preset *None*, build command empty,
   **build output directory `site`**. (Or upload the `site/` folder directly with *Upload assets*.)
   Every push to `main` then redeploys the page.
2. **Attach the domain.** In the Pages project → Custom domains → add `watershedbc.ca`. Cloudflare
   replaces the apex DNS record. This also fixes the current 522 error on `watershedbc.ca`.
3. **Redirect www.** Rules → Redirect Rules: edit the existing rule for `www.watershedbc.ca` so it
   sends `https://watershedbc.ca${path}` with status **301** (it currently sends a 302 to shinyapps.io).
   Keep the path but leave out the query string.
4. **Google Search Console.** Add a *Domain* property for `watershedbc.ca`, verify it with the
   DNS TXT record Google gives you (add it in Cloudflare DNS), then submit
   `https://watershedbc.ca/sitemap.xml` and use *URL inspection → Request indexing* on the home page.
   Optional: do the same in Bing Webmaster Tools (it can import from Search Console).

## Afterwards

- Point links to the app (the lab website, GitHub README, papers, talks) at `https://watershedbc.ca`.
  Links from other sites are what move a new page up in search results.
- If the screenshots change, re-crop them from `www/images/guide/` and update `lastmod` in `sitemap.xml`.
