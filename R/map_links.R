# map_links.R -- link helpers for locations (sourced by R/18 and R/22)
# Map links for a location: Google Maps (pin, by address when known) and Street View
gmaps_url <- function(address, lat, lon) {
  q <- ifelse(is.na(address) | address == "",
              sprintf("%.6f,%.6f", lat, lon),
              utils::URLencode(paste0(address, ", Chicago, IL"), reserved = TRUE))
  paste0("https://www.google.com/maps/search/?api=1&query=", q)
}
streetview_url <- function(lat, lon)
  sprintf("https://www.google.com/maps/@?api=1&map_action=pano&viewpoint=%.6f,%.6f", lat, lon)
