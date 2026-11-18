# ===============================
# Deposition over time: emission -> dispersal -> degradation
# ===============================

#' Deposit of an emitted substance over time
#'
#' @description
#' Computes the deposit of a substance (e.g. a pesticide spray) emitted by
#' source polygons on given dates, dispersed by a kernel and degraded over
#' time. The result has one layer per date of `dates`.
#'
#' @details
#' For each emission date, the emissions of the sources are rasterised on
#' `template` (a cell takes the emission of the source covering its centre),
#' multiplied by `beta` and dispersed with `kernel` by
#' [compute_dispersal()]. The deposits are then accumulated along `dates`:
#' between two dates separated by \eqn{\Delta t}, a deposit is multiplied by
#' \eqn{2^{-\Delta t / DT50} (1 - loss)}. The degradation of a deposit starts on
#' its own emission date. Sources with different `dt50` decay at their own rate
#' (one pool per value of `dt50`).
#'
#' Because the kernel sums to 1, the deposit is in the unit of the emission:
#' an emission in kg/ha gives a deposit in kg/ha. The mass dispersed out of
#' `template` is lost.
#'
#' @param sources An `sf` object of polygons, with a column `id`.
#' @param emission A `data.frame` with one row per emission: a column `id`
#'   (the source), `date` (a `Date` or a number, one of `dates`) and
#'   `emission` (amount per unit area, e.g. kg/ha).
#' @param template A `SpatRaster` defining the grid (e.g. from [soil_grid()]).
#' @param kernel A kernel matrix built for the resolution of `template` (see
#'   [compute_kernel()]). `matrix(1)` means no dispersal.
#' @param id Character. Name of the column identifying the sources in
#'   `sources` and `emission`.
#' @param dates Vector of `Date` (or numbers, in days): the dates of the
#'   output layers. Default: every day from the first to the last emission.
#' @param dt50 `NULL` (no degradation), a number, or the name of a numeric
#'   column of `sources`: half-life of the deposit, in days. `NA` or `Inf`
#'   mean no degradation.
#' @param loss Numeric. Fraction of the deposit lost at each step of `dates`
#'   (e.g. wash-off), of length 1 or `length(dates)`; applied with the
#'   degradation, from the second date on.
#' @param beta Numeric. Fraction of the emission that is deposited.
#' @param method Character. Dispersal method passed to [compute_dispersal()]:
#'   `"fft"` (default) or `"convolution"`.
#'
#' @return A `SpatRaster` with one layer per date (names: the dates; for
#'   `Date`, also set with [terra::time()]).
#'
#' @seealso [compute_kernel()], [compute_dispersal()]
#' @examples
#' # two sources in a 2 x 2 grid of 10 m cells, no dispersal
#' grid <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 10)
#' cell <- function(x, y) sf::st_polygon(list(rbind(c(x, y), c(x + 10, y),
#'   c(x + 10, y + 10), c(x, y + 10), c(x, y))))
#' sources <- sf::st_sf(id = c("A", "B"), geometry = sf::st_sfc(cell(0, 10), cell(10, 0)))
#' emission <- data.frame(id = c("A", "B"), date = c(1, 4), emission = 10)
#' dep <- deposition(sources, emission, grid, kernel = matrix(1),
#'                   dates = 1:10, dt50 = 2)
#' terra::values(dep)[c(1, 4), ]
#' @export
deposition <- function(sources, emission, template, kernel, id = "id",
                       dates = NULL, dt50 = NULL, loss = 0, beta = 1,
                       method = "fft") {
  if (!inherits(sources, "sf")) stop("`sources` must be an sf object.")
  if (!inherits(template, "SpatRaster")) stop("`template` must be a SpatRaster.")
  if (!id %in% names(sources)) stop(sprintf("`sources` has no column '%s'.", id))
  if (!all(c(id, "date", "emission") %in% names(emission))) {
    stop(sprintf("`emission` must have the columns '%s', 'date' and 'emission'.", id))
  }
  emission <- emission[emission$emission != 0, , drop = FALSE]
  if (nrow(emission) == 0) stop("`emission` has no non-zero emission.")
  src_row <- match(emission[[id]], sources[[id]])
  if (anyNA(src_row)) stop("Some sources of `emission` are not in `sources`.")

  if (is.null(dates)) dates <- seq(min(emission$date), max(emission$date), by = 1)
  step <- match(emission$date, dates)
  if (anyNA(step)) stop("Every emission date must be one of `dates`.")
  if (length(loss) == 1) loss <- rep(loss, length(dates))
  if (length(loss) != length(dates)) stop("`loss` must be of length 1 or `length(dates)`.")

  # one degradation pool per value of dt50
  dt50 <- .check_dt50(dt50, sources)
  pools <- unique(dt50)
  pool <- match(dt50[src_row], pools)

  # cell -> source (row of `sources`)
  base <- terra::rast(template, nlyrs = 1)
  sources$.row <- seq_len(nrow(sources))
  cell_src <- terra::values(terra::rasterize(terra::vect(sources), base, field = ".row"),
                            mat = FALSE)

  # 1. one emission map per (date, pool), dispersed in one call
  event <- paste(step, pool)
  events <- unique(data.frame(step = step, pool = pool, key = event))
  maps <- vapply(events$key, function(e) {
    rate <- numeric(nrow(sources))
    sel <- event == e
    # several rows of a source on the same date add up
    tot <- rowsum(emission$emission[sel], src_row[sel])
    rate[as.integer(rownames(tot))] <- tot[, 1]
    v <- rate[cell_src] * beta
    v[is.na(v)] <- 0
    v
  }, numeric(terra::ncell(base)))
  ev_rast <- terra::rast(base, nlyrs = nrow(events))
  terra::values(ev_rast) <- maps
  dispersed <- terra::values(compute_dispersal(ev_rast, method = method,
                                               options = list(kernel = kernel)),
                             mat = TRUE)

  # 2. accumulate along the dates, with degradation and loss
  dt <- c(0, diff(as.numeric(dates)))
  pool_mass <- matrix(0, terra::ncell(base), length(pools))
  out <- matrix(0, terra::ncell(base), length(dates))
  for (t in seq_along(dates)) {
    if (t > 1) {
      decay <- 2^(-dt[t] / pools) * (1 - loss[t])
      pool_mass <- sweep(pool_mass, 2, decay, `*`)
    }
    for (e in which(events$step == t)) {
      p <- events$pool[e]
      pool_mass[, p] <- pool_mass[, p] + dispersed[, e]
    }
    out[, t] <- rowSums(pool_mass)
  }

  res <- terra::rast(base, nlyrs = length(dates))
  terra::values(res) <- out
  names(res) <- as.character(dates)
  if (inherits(dates, "Date")) terra::time(res) <- dates
  res
}

#' Expand `dt50` to one value per source (Inf: no degradation)
#' @noRd
.check_dt50 <- function(dt50, sources) {
  n <- nrow(sources)
  if (is.null(dt50)) return(rep(Inf, n))
  if (is.character(dt50)) {
    if (length(dt50) != 1 || !dt50 %in% names(sources)) {
      stop("`dt50` is a character string but not the name of a column of `sources`.")
    }
    dt50 <- sources[[dt50]]
  }
  if (!is.numeric(dt50)) stop("`dt50` must be NULL, numeric or the name of a numeric column.")
  if (length(dt50) == 1) dt50 <- rep(dt50, n)
  if (length(dt50) != n) stop("`dt50` must be of length 1 or the number of sources.")
  dt50[is.na(dt50)] <- Inf
  if (any(dt50 <= 0)) stop("`dt50` must be strictly positive (NA or Inf: no degradation).")
  as.numeric(dt50)
}
