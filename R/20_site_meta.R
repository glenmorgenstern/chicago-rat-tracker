# 20_site_meta.R -- public-website extras, rebuilt every run (before rendering):
#   * <head> tags for the dashboard and About page: search description, link
#     previews (Open Graph / social cards), canonical address, favicon, and the
#     optional Google Search Console and GoatCounter tags (see R/site_config.R)
#   * a link-preview image (1200 x 630 px) and a favicon
#   * sitemap.xml and robots.txt listing every page, including the 50 ward reports
# Output: dashboard/static/ (copied to the site root after rendering) and
#         dashboard/_header_index.html, dashboard/_header_about.html (used by the .qmd files)

suppressPackageStartupMessages({ library(tidyverse); library(sf); library(htmltools); library(here) })
source(here("R", "site_config.R"))
sf_use_s2(FALSE)
static <- here("dashboard", "static"); dir.create(static, showWarnings = FALSE)
meta <- readRDS(here("data", "dashboard_meta.rds"))

# ---- favicon: an original simple mark (rounded square, stylized rat head) ------------
writeLines('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 64">
<rect width="64" height="64" rx="14" fill="#1F6F94"/>
<circle cx="20" cy="21" r="9" fill="#FFFFFF"/><circle cx="44" cy="21" r="9" fill="#FFFFFF"/>
<ellipse cx="32" cy="37" rx="17" ry="15" fill="#FFFFFF"/>
<circle cx="25" cy="34" r="2.6" fill="#1B2A3A"/><circle cx="39" cy="34" r="2.6" fill="#1B2A3A"/>
<ellipse cx="32" cy="45" rx="3.4" ry="2.6" fill="#E4002B"/></svg>', file.path(static, "favicon.svg"))

# ---- link-preview image: title + ward map ----------------------------------------------
wards <- readRDS(here("data", "ward_shapes.rds")) %>%
  left_join(readRDS(here("data", "ward_summary.rds")) %>% select(ward, rate_last12), by = "ward")
map_p <- ggplot(wards) +
  geom_sf(aes(fill = rate_last12), color = "white", linewidth = 0.25) +
  scale_fill_gradientn(colors = c("#F2FAFD", "#41B6E6", "#1F6F94", "#1B2A3A"), guide = "none") +
  theme_void()
text_p <- ggplot() + xlim(0, 1) + ylim(0, 1) +
  annotate("text", x = 0, y = 0.72, label = site$title, hjust = 0, size = 16,
           fontface = "bold", color = "#1B2A3A") +
  annotate("text", x = 0, y = 0.50, hjust = 0, size = 7, color = "#1B2A3A", lineheight = 1.05,
           label = "Rodent requests, trends, and 12-month\nforecasts for every ward and census tract") +
  annotate("text", x = 0, y = 0.27, hjust = 0, size = 5.2, color = "#51606F",
           label = sprintf("Updated monthly. Data through %s.", format(meta$last_month, "%B %Y"))) +
  annotate("segment", x = 0, xend = 0.92, y = 0.10, yend = 0.10, color = "#41B6E6", linewidth = 2.5) +
  theme_void()
img <- patchwork::wrap_plots(text_p, map_p, widths = c(1.6, 1)) +
  patchwork::plot_annotation(theme = theme(plot.background = element_rect(fill = "white", color = NA),
                                           plot.margin = margin(30, 40, 30, 50)))
ggsave(file.path(static, "preview.png"), img, width = 12, height = 6.3, dpi = 100, bg = "white")

writeLines(head_tags(site$title, site$description, ""), here("dashboard", "_header_index.html"))
writeLines(head_tags(paste("About |", site$title),
                     "How the Chicago Rat Tracker's maps, trends, forecasts, and ward reports are made, and their limits.",
                     "about.html"), here("dashboard", "_header_about.html"))

# ---- sitemap.xml and robots.txt ----------------------------------------------------------------
pages <- c("", "about.html", sprintf("ward-reports/ward-%d.html", 1:50),
           file.path("ward-reports", sort(list.files(here("dashboard", "ward-reports"),
                                                     pattern = "^ward-\\d+-locations\\.html$"))))
writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
             '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
             sprintf('  <url><loc>%s%s</loc><lastmod>%s</lastmod><changefreq>monthly</changefreq></url>',
                     site$url, pages, format(Sys.Date())),
             '</urlset>'), file.path(static, "sitemap.xml"))
writeLines(c("User-agent: *", "Allow: /", sprintf("Sitemap: %ssitemap.xml", site$url)),
           file.path(static, "robots.txt"))
cat("Site extras written: favicon, preview image, page tags, sitemap with", length(pages), "pages\n")
