# map_links.R -- link helpers for locations (sourced by R/18 and R/22)
# Map links for a location: Google Maps (pin, by address when known) and Street View
gmaps_url <- function(address, lat, lon) {
  q <- ifelse(is.na(address) | address == "",
              sprintf("%.6f,%.6f", lat, lon),
              utils::URLencode(paste0(address, ", Chicago, IL"), reserved = TRUE))
  paste0("https://www.google.com/maps/search/?api=1&query=", q)
}
# Street View: the classic "cbll" link snaps to the nearest available panorama, which
# avoids the black screen the newer pano link shows when there is no imagery at the
# exact point (e.g. a backyard or the middle of a block)
streetview_url <- function(lat, lon)
  sprintf("https://maps.google.com/maps?q=&layer=c&cbll=%.6f,%.6f&cbp=11,0,0,0,0", lat, lon)
