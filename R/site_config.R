# site_config.R -- settings for the public website. Edit these, then rerun.
# Ward reports, link previews, and the sitemap all read from here.

site <- list(
  # Public address of the site, with a trailing slash. After setting up a custom
  # domain in GitHub (Settings > Pages), change this to e.g. "https://chicagorattracker.org/".
  # The github.io address keeps working: GitHub redirects it to the custom domain.
  url = "https://glenmorgenstern.github.io/chicago-rat-tracker/",

  # Contact email shown on the About page and ward reports ("" to hide)
  contact_email = "glenmorgenstern@gmail.com",

  # Google Search Console verification code: only the content="..." value of the
  # <meta name="google-site-verification"> tag that Search Console gives you ("" to skip)
  google_site_verification = "XNETavxQ8O7L9ApJjTx0WMRTvdqQiXSusr1S049wVsM",

  # Optional visitor counts with GoatCounter (free, privacy-friendly): your
  # GoatCounter site code, e.g. "chicagorattracker" ("" to skip)
  goatcounter_code = "",

  title = "Chicago Rat Tracker",
  description = paste("Monthly maps, trends, and 12-month forecasts of 311 rodent requests",
                      "for every Chicago ward, community area, and census tract, with printable",
                      "one-page ward reports. An independent project."),
  disclaimer = paste("The Chicago Rat Tracker is an independent project by Glen Morgenstern and",
                     "Lienne Childs. It is not affiliated with or endorsed by the City of Chicago.")
)

# ---------------------------------------------------------------------------------
# Nothing below needs editing.
# <head> tags shared by every page (search description, link previews, favicon, optional tags)
# root = relative path from the page to the site root ("" for top-level pages, "../" for reports)
head_tags <- function(page_title, desc, path, root = "") {
  esc <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
  U <- site$url
  paste(c(
    sprintf('<meta name="description" content="%s">', esc(desc)),
    sprintf('<link rel="canonical" href="%s%s">', U, path),
    sprintf('<link rel="icon" type="image/svg+xml" href="%sfavicon.svg">', root),
    '<meta property="og:type" content="website">',
    sprintf('<meta property="og:site_name" content="%s">', esc(site$title)),
    sprintf('<meta property="og:title" content="%s">', esc(page_title)),
    sprintf('<meta property="og:description" content="%s">', esc(desc)),
    sprintf('<meta property="og:url" content="%s%s">', U, path),
    sprintf('<meta property="og:image" content="%spreview.png">', U),
    '<meta property="og:image:width" content="1200">',
    '<meta property="og:image:height" content="630">',
    '<meta name="twitter:card" content="summary_large_image">',
    if (nzchar(site$google_site_verification))
      sprintf('<meta name="google-site-verification" content="%s">', esc(site$google_site_verification)),
    if (nzchar(site$goatcounter_code))
      sprintf('<script data-goatcounter="https://%s.goatcounter.com/count" async src="https://gc.zgo.at/count.js"></script>',
              esc(site$goatcounter_code))
  ), collapse = "\n")
}
