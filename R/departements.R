# This script provides tools to download and manipulate geospatial data
# for French departments, particularly to identify departments intersecting
# a region of interest (ROI).

#' @noRd
.dpt_url <- "https://www.data.gouv.fr/fr/datasets/r/90b9341a-e1f7-4d75-a73c-bbc010c7feeb"

#' Identify codes of departments intersecting a region of interest
#'
#' This function takes a region of interest (ROI) as an `sf` or `sfc` object
#' and returns the codes of departments intersecting this region.
#'
#' @param roi A spatial object of type `sf` or `sfc` representing the region of interest,
#' with a CRS. All its geometries are used (their union).
#' @return A character vector containing the codes of departments intersecting the region of interest.
#' @examples
#' \donttest{
#' library(sf)
#' roi <- sf::st_as_sfc(sf::st_bbox(
#'   c(xmin = 600000, ymin = 6600000, xmax = 650000, ymax = 6650000),
#'   crs = 2154)
#' )
#' departments <- get_departements_for_roi(roi)
#' }
#' @export
get_departements_for_roi <- function(roi) {
  # The remote server can be slow or temporarily unavailable: retry and fail
  # with an explicit message instead of parsing an HTML error page as GeoJSON.
  response <- httr::RETRY("GET", .dpt_url, httr::timeout(60), times = 3,
                          quiet = TRUE)
  if (httr::http_error(response)) {
    stop(sprintf("Failed to download French departments from %s (HTTP %s).",
                 .dpt_url, httr::status_code(response)), call. = FALSE)
  }
  dpts <- sf::st_read(
    rawToChar(httr::content(response, "raw")),
    quiet = TRUE
  )
  .dpt_intersect(dpts, roi)
}

#' Codes of the departments (sf with a `code` column) that intersect the union
#' of the geometries of `roi` (sf or sfc), in Lambert-93
#' @noRd
.dpt_intersect <- function(dpts, roi) {
  if (!inherits(roi, c("sf", "sfc"))) {
    stop("'roi' must be an sf or sfc object.", call. = FALSE)
  }
  if (is.na(sf::st_crs(roi))) {
    stop("'roi' has no CRS: set it with sf::st_set_crs().", call. = FALSE)
  }
  roi_geom <- sf::st_union(sf::st_transform(sf::st_geometry(roi), 2154))
  dpts <- sf::st_transform(dpts, 2154)
  hits <- lengths(sf::st_intersects(dpts, roi_geom)) > 0
  dpts$code[hits]
}
