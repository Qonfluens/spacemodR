#' @noRd
.phytatmo_url <- "https://spacemod-phytatmo.s3.fr-par.scw.cloud"

#' @noRd
.phytatmo_version <- "v_06_2026"

# URL of a hosted file, relative to the bucket
#' @noRd
.phytatmo_file <- function(what = c("sites", "substances", "site", "all", "fgb"),
                           version = .phytatmo_version, site_id = NULL,
                           base_url = .phytatmo_url) {
  what <- match.arg(what)
  path <- switch(what,
                 sites = sprintf("phytatmo_sites_%s.csv", version),
                 substances = sprintf("phytatmo_substances_%s.csv", version),
                 site = sprintf("sites_%s/site_%04d.csv.gz", version, as.integer(site_id)),
                 all = sprintf("phytatmo_%s.csv.gz", version),
                 fgb = sprintf("phytatmo_%s.fgb", version))
  paste0(base_url, "/", path)
}

#' Measures of pesticides in the air (PhytAtmo)
#'
#' @description
#' These functions give access to PhytAtmo, the national database of the
#' measures of pesticides in the air made by the French air quality
#' monitoring networks (AASQA) since 2002, published by Atmo France
#' (\url{https://www.atmo-france.org/article/phytatmo}).
#'
#' \itemize{
#'   \item \code{get_phytatmo()} returns the measures (one row per sample and
#'   substance) of the sites in a region of interest, for chosen substances
#'   and years.
#'   \item \code{get_phytatmo_sites()} returns the measurement sites, with the
#'   years and the number of samples of each.
#'   \item \code{get_phytatmo_substances()} returns the substances, with the
#'   number of measures, of quantified measures and of sites of each.
#' }
#'
#' Atmo France publishes PhytAtmo as three Excel files on data.gouv.fr
#' (\url{https://www.data.gouv.fr/datasets/5dfa4d268b4c416bb6270186}), and has
#' no API. Reading these files in R needs several GB of memory. The package
#' therefore reads a converted copy, hosted on a public S3 bucket (Scaleway),
#' with one small compressed file per site (a few KB to 200 KB). The
#' conversion scripts are in the \code{raw_data} directory of the package
#' sources (\code{build_phytatmo.sh}).
#'
#' @param roi An \code{\link[sf]{sf}} (or \code{sfc}) object defining the
#' Region Of Interest, in any projection. With \code{NULL} (default), the
#' whole of France.
#' @param substances Character vector. Names of the active substances, as
#' given by \code{get_phytatmo_substances()}, for instance
#' \code{c("Folpel", "Glyphosate")}. Case is ignored. With \code{NULL}
#' (default), all substances.
#' @param years Integer vector. Years of sampling, for instance
#' \code{2019:2024}. With \code{NULL} (default), all years (2002 to 2024 in
#' the current version).
#' @param buffer Numeric. Distance in meters added around \code{roi}. The
#' sites are points, a few per department, so a field-scale \code{roi}
#' usually holds none; a buffer of 10 to 50 km finds the nearest ones.
#' Default is 0.
#' @param version Character. Version of the database, after the name of the
#' files published by Atmo France. Default is the latest one converted,
#' \code{"v_06_2026"}.
#' @param cache_dir Character. Directory where the downloaded files are kept,
#' so that later calls read them from the disk. Defaults to the user cache
#' directory of the package. The whole database takes 6 MB. Set to
#' \code{NULL} to keep nothing.
#' @param quiet Logical. If \code{FALSE} (default), reports the number of
#' sites read.
#' @param base_url Character. URL of the hosted files. Exposed mainly for
#' testing against a copy.
#' @param pattern Character. Regular expression to filter the substance
#' names (case is ignored). With \code{NULL} (default), all substances.
#' @param use Character vector. Uses to keep, among \code{"herbicide"},
#' \code{"fungicide"}, \code{"insecticide"}, \code{"acaricide"},
#' \code{"nematicide"}, \code{"molluscicide"}, \code{"rodenticide"},
#' \code{"growth regulator"} and \code{"other"}. With \code{NULL}
#' (default), all uses.
#' @param metabolites Logical. If \code{FALSE}, leaves out the degradation
#' products (\code{metabolite = TRUE}). Default is \code{TRUE}.
#'
#' @return
#' \code{get_phytatmo()} returns an \code{\link[sf]{sf}} object of points in
#' Lambert-93 (EPSG:2154), one row per sample and substance, sorted by site,
#' substance and date, with the columns:
#' \describe{
#'   \item{site_id}{Identifier of the site (one per AASQA, commune and
#'   position), shared with \code{get_phytatmo_sites()}.}
#'   \item{aasqa, commune, insee}{Network in charge, commune and its INSEE
#'   code.}
#'   \item{x_l93, y_l93}{Coordinates of the site in Lambert-93.}
#'   \item{coord_source}{\code{"aasqa"}: position given by the network;
#'   \code{"aasqa_corrected"}: position corrected (see Details);
#'   \code{"commune_centre"}: position missing in the source, set to the
#'   centre of the commune.}
#'   \item{date_start, date_end}{Start and end of the sampling. They are the
#'   clock times given by the network (local time of the site), stored with
#'   the time zone \code{"UTC"} so that R does not shift them.}
#'   \item{year, week}{Year and week number of the sampling.}
#'   \item{n_days}{Duration of the sampling, in days.}
#'   \item{pm_cut}{Size of the particles sampled: \code{"PM10"} or
#'   \code{"TSP"} (total suspended particles).}
#'   \item{flow_m3h}{Flow of the sampler, in m3/h.}
#'   \item{substance}{Name of the active substance.}
#'   \item{concentration}{Concentration in the air, in ng/m3, gas and
#'   particles together. It is 0 when the substance was not detected.}
#'   \item{flag}{\code{"quantified"}, \code{"<LQ"} (detected but below the
#'   limit of quantification) or \code{"<LD"} (below the limit of detection).}
#'   \item{ld, lq}{Limits of detection and of quantification, in ng/m3. They
#'   depend on the laboratory and the year, and are sometimes missing.}
#' }
#'
#' \code{get_phytatmo_sites()} returns an \code{sf} object of points in
#' Lambert-93, one row per site, with the columns \code{site_id},
#' \code{aasqa}, \code{commune}, \code{insee}, \code{x_l93}, \code{y_l93},
#' \code{coord_source}, \code{first_year}, \code{last_year},
#' \code{n_samples} (number of sampling periods), \code{n_substances} and
#' \code{n_measures}.
#'
#' \code{get_phytatmo_substances()} returns a data frame, one row per
#' substance, with the columns \code{substance}, \code{n_measures},
#' \code{n_quantified}, \code{n_sites}, \code{first_year},
#' \code{last_year}, and:
#' \describe{
#'   \item{use}{Use of the substance (\code{"herbicide"},
#'   \code{"fungicide"}, \code{"insecticide"}, ...). For a metabolite, the
#'   use of its parent substance.}
#'   \item{metabolite}{\code{TRUE} for a degradation product (for instance
#'   AMPA, from glyphosate, or desethylatrazine, from atrazine).}
#'   \item{use_source}{\code{"E-Phy"}: most frequent function of the
#'   products holding the substance in the E-Phy catalogue of ANSES
#'   (\url{https://www.data.gouv.fr/datasets/575e9fac88ee38072a640390}),
#'   withdrawn products included; \code{"manual"}: substance not found in
#'   E-Phy (old banned substances, metabolites, other spellings), classified
#'   by hand.}
#' }
#' PhytAtmo itself has no category of use. A safener such as benoxacor,
#' sold only in herbicide products, is classified as a herbicide.
#'
#' @details
#' \code{get_phytatmo()} first selects the sites in \code{roi} from the table
#' of sites, then downloads the file of each site (or, with
#' \code{roi = NULL}, one file of 6 MB for the whole of France), and keeps
#' the rows of \code{substances} and \code{years}.
#'
#' \strong{Censored values.} Most measures are below the limits of
#' detection or quantification (\code{flag}). The source gives them a
#' concentration of 0. Before computing means or fitting a model, choose how
#' to treat them, for instance replace them by \code{ld / 2} or \code{lq / 2},
#' or use a method for censored data.
#'
#' \strong{Corrections made to the source} (version \code{"v_06_2026"}):
#' \itemize{
#'   \item INSEE codes get back their leading zero (\code{"8218"} becomes
#'   \code{"08218"}).
#'   \item Sainte-Pazanne (44186): the x coordinate, 10 times too large, is
#'   divided by 10.
#'   \item Eight sites of ATMO GRAND EST (2021-2022) have no coordinates.
#'   They are placed at the centre of their commune
#'   (\url{https://geo.api.gouv.fr}).
#'   \item Eight sites of QUALITAIR CORSE have no INSEE code. It is taken
#'   from the commune that holds the site.
#' }
#'
#' \strong{Overseas.} The networks give the positions in Lambert-93 even in
#' the overseas departments (Guadeloupe, Martinique, Guyane, La Réunion,
#' Mayotte). These coordinates are far outside the usual extent of
#' Lambert-93, but they fall at the right place once projected, for
#' instance with \code{sf::st_transform(x, 4326)}.
#'
#' \strong{GIS.} The bucket also holds the whole database as one FlatGeobuf
#' file with a spatial index (about 400 MB), for QGIS or GDAL:
#' \url{https://spacemod-phytatmo.s3.fr-par.scw.cloud/phytatmo_v_06_2026.fgb}.
#'
#' \strong{Terms of use.} The data are under the Open Database License
#' (ODbL), and so is the converted copy read here: a database derived from it
#' and shared must stay under the ODbL. Cite them as: "Atmo France et
#' Associations agréées de surveillance de la qualité de l'air". They
#' describe the air compartment; there is no health reference value for
#' pesticides in ambient air.
#'
#' @note These functions require a working internet connection, unless the
#' files are already in \code{cache_dir}.
#'
#' @examples
#' \dontrun{
#'   data(roi_metaleurop)
#'
#'   # sites within 30 km of the Metaleurop site
#'   sites <- get_phytatmo_sites(roi_metaleurop, buffer = 30000)
#'   sites
#'
#'   # substances
#'   subs <- get_phytatmo_substances("chlor")
#'   head(subs[order(-subs$n_quantified), ])
#'   herbicides <- get_phytatmo_substances(use = "herbicide", metabolites = FALSE)
#'
#'   # time series of two substances at these sites
#'   x <- get_phytatmo(roi_metaleurop, buffer = 30000,
#'                     substances = c("Folpel", "Prosulfocarbe"),
#'                     years = 2019:2024)
#'   table(x$substance, x$flag)
#'
#'   library(ggplot2)
#'   ggplot(x, aes(date_start, concentration, colour = commune)) +
#'     geom_point(aes(shape = flag)) +
#'     facet_wrap(~substance, scales = "free_y")
#' }
#'
#' @name phytatmo
NULL

#' @rdname phytatmo
#' @export
get_phytatmo <- function(roi = NULL,
                         substances = NULL,
                         years = NULL,
                         buffer = 0,
                         version = .phytatmo_version,
                         cache_dir = tools::R_user_dir("spacemodR", "cache"),
                         quiet = FALSE,
                         base_url = .phytatmo_url) {

  if (!is.null(substances) &&
      (!is.character(substances) || length(substances) == 0 || anyNA(substances))) {
    stop("`substances` must be a character vector of substance names.")
  }
  if (!is.null(years) && (!is.numeric(years) || length(years) == 0 || anyNA(years))) {
    stop("`years` must be a numeric vector of years.")
  }
  area <- .phytatmo_roi(roi, buffer)

  # 1. SUBSTANCES: exact names, case ignored
  if (!is.null(substances)) {
    known <- get_phytatmo_substances(version = version, cache_dir = cache_dir,
                                     base_url = base_url)$substance
    idx <- match(tolower(substances), tolower(known))
    if (anyNA(idx)) {
      warning("Unknown substance(s): ", paste(substances[is.na(idx)], collapse = ", "),
              ". See get_phytatmo_substances().", call. = FALSE)
    }
    substances <- known[idx[!is.na(idx)]]
  }

  # 2. SITES in the roi
  sites <- get_phytatmo_sites(version = version, cache_dir = cache_dir, base_url = base_url)
  if (!is.null(area)) {
    sites <- sites[lengths(sf::st_intersects(sites, area)) > 0, ]
  }
  if (!is.null(years)) {
    sites <- sites[sites$last_year >= min(years) & sites$first_year <= max(years), ]
  }

  # 3. MEASURES of these sites
  if (nrow(sites) == 0 || (!is.null(substances) && length(substances) == 0)) {
    res <- NULL
  } else if (is.null(area)) {
    if (!quiet) message("Reading the PhytAtmo measures of all sites.")
    res <- .phytatmo_read(.phytatmo_file("all", version, base_url = base_url), cache_dir)
  } else {
    if (!quiet) message("Reading the PhytAtmo measures of ", nrow(sites), " site(s).")
    res <- do.call(rbind, lapply(sites$site_id, function(id) {
      x <- .phytatmo_read(.phytatmo_file("site", version, id, base_url), cache_dir)
      .phytatmo_filter(x, substances, years)
    }))
  }
  if (!is.null(res)) {
    res <- .phytatmo_filter(res, substances, years)
    res <- res[res$site_id %in% sites$site_id, ]
  }
  if (is.null(res) || nrow(res) == 0) {
    message("No PhytAtmo measure matches the query",
            if (!is.null(area) && buffer == 0) "; try a larger `buffer`" else "", ".")
    res <- .phytatmo_empty()
  }

  # 4. ADD THE SITES and make points
  site_cols <- c("site_id", "aasqa", "commune", "insee", "x_l93", "y_l93", "coord_source")
  site_tab <- sf::st_drop_geometry(sites)[, site_cols]
  res <- cbind(site_tab[match(res$site_id, site_tab$site_id), ], res[, names(res) != "site_id"])
  res <- res[order(res$site_id, res$substance, res$date_start), ]
  rownames(res) <- NULL
  if (nrow(res) == 0) {
    return(sf::st_sf(res, geometry = sf::st_sfc(crs = 2154)))
  }
  sf::st_as_sf(res, coords = c("x_l93", "y_l93"), crs = 2154, remove = FALSE)
}

#' @rdname phytatmo
#' @export
get_phytatmo_sites <- function(roi = NULL,
                               buffer = 0,
                               version = .phytatmo_version,
                               cache_dir = tools::R_user_dir("spacemodR", "cache"),
                               base_url = .phytatmo_url) {
  area <- .phytatmo_roi(roi, buffer)
  sites <- .phytatmo_read(.phytatmo_file("sites", version, base_url = base_url), cache_dir,
                          colClasses = c(insee = "character"))
  sites <- sf::st_as_sf(sites, coords = c("x_l93", "y_l93"), crs = 2154, remove = FALSE)
  if (!is.null(area)) {
    sites <- sites[lengths(sf::st_intersects(sites, area)) > 0, ]
    rownames(sites) <- NULL
  }
  sites
}

#' @rdname phytatmo
#' @export
get_phytatmo_substances <- function(pattern = NULL,
                                    use = NULL,
                                    metabolites = TRUE,
                                    version = .phytatmo_version,
                                    cache_dir = tools::R_user_dir("spacemodR", "cache"),
                                    base_url = .phytatmo_url) {
  subs <- .phytatmo_read(.phytatmo_file("substances", version, base_url = base_url), cache_dir)
  if (!is.null(pattern)) {
    subs <- subs[grepl(pattern, subs$substance, ignore.case = TRUE), ]
  }
  if (!is.null(use)) {
    subs <- subs[subs$use %in% use, ]
  }
  if (!metabolites) {
    subs <- subs[!subs$metabolite, ]
  }
  rownames(subs) <- NULL
  subs
}

# ROI in Lambert-93, buffered, or NULL
#' @noRd
.phytatmo_roi <- function(roi, buffer = 0) {
  if (!is.numeric(buffer) || length(buffer) != 1 || is.na(buffer) || buffer < 0) {
    stop("`buffer` must be a positive number of meters.")
  }
  if (is.null(roi)) {
    return(NULL)
  }
  if (!inherits(roi, "sf") && !inherits(roi, "sfc")) {
    stop("`roi` must be an 'sf' or 'sfc' spatial object.")
  }
  area <- sf::st_union(sf::st_transform(sf::st_geometry(roi), 2154))
  if (buffer > 0) area <- sf::st_buffer(area, buffer)
  area
}

#' @noRd
.phytatmo_filter <- function(x, substances = NULL, years = NULL) {
  if (!is.null(substances)) x <- x[x$substance %in% substances, ]
  if (!is.null(years)) x <- x[x$year %in% years, ]
  x
}

# Column types of the measure files
#' @noRd
.phytatmo_classes <- c(site_id = "integer", date_start = "character",
                       date_end = "character", year = "integer", week = "integer",
                       n_days = "numeric", pm_cut = "character", flow_m3h = "numeric",
                       substance = "character", concentration = "numeric",
                       flag = "character", ld = "numeric", lq = "numeric")

#' @noRd
.phytatmo_empty <- function() {
  x <- as.data.frame(lapply(.phytatmo_classes, vector, length = 0))
  x$date_start <- as.POSIXct(character(0), tz = "UTC")
  x$date_end <- as.POSIXct(character(0), tz = "UTC")
  x
}

# Read a hosted CSV (or CSV.gz), through the cache when cache_dir is set
#' @noRd
.phytatmo_read <- function(url, cache_dir = NULL, colClasses = NA) {
  measures <- grepl("\\.csv\\.gz$", url)
  if (measures) colClasses <- .phytatmo_classes

  path <- if (is.null(cache_dir)) {
    tempfile(fileext = sub(".*?(\\.csv(\\.gz)?)$", "\\1", url))
  } else {
    file.path(cache_dir, "phytatmo", sub("^.*://[^/]+/", "", url))
  }
  if (is.null(cache_dir)) on.exit(unlink(path), add = TRUE)

  if (!file.exists(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(path, ".part")
    resp <- tryCatch(
      httr::RETRY("GET", url, httr::write_disk(tmp, overwrite = TRUE),
                  httr::timeout(120), times = 3, quiet = TRUE),
      error = function(e) {
        unlink(tmp)
        stop("Failed to download ", url, ". Check the Internet connection.\n",
             conditionMessage(e), call. = FALSE)
      })
    if (httr::http_error(resp)) {
      unlink(tmp)
      stop(sprintf("Failed to download %s (HTTP %s).", url, httr::status_code(resp)),
           call. = FALSE)
    }
    file.rename(tmp, path)
  }

  x <- utils::read.csv(path, encoding = "UTF-8", stringsAsFactors = FALSE,
                       colClasses = colClasses, na.strings = "")
  if (measures) {
    x$date_start <- as.POSIXct(x$date_start, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
    x$date_end <- as.POSIXct(x$date_end, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
  }
  x
}
