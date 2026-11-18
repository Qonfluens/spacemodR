#' Create a 2D dispersal kernel as a matrix
#'
#' @description
#' Builds a square kernel matrix, centred on its middle cell, to be used by
#' [compute_dispersal()] or [deposition()]. By default the kernel is a
#' Gaussian of standard deviation `radius`, truncated at `size_std * radius`
#' on each side, as in the previous versions of the package. Other isotropic
#' kernel families are available with `family` (see Details).
#'
#' @details
#' A kernel family is a density \eqn{k(r)} of the distance \eqn{r} (m) to the
#' source, whose integral over the plane is 1. The families and their
#' parameters (in `options`) are:
#' \describe{
#'   \item{`"gaussian"`}{`sd`: \eqn{k(r) = \exp(-r^2 / 2 sd^2) / (2 \pi sd^2)}.
#'     `sd` defaults to `radius`.}
#'   \item{`"negExponential"`}{`a`: \eqn{k(r) = \exp(-r / a) / (2 \pi a^2)}.}
#'   \item{`"geometric"`}{`a < -2`: \eqn{k(r) = (a + 1)(a + 2) / (2 \pi) (1 + r)^a}.}
#'   \item{`"k2Dt"`}{`a > 0`, `b > 1` (2D Student):
#'     \eqn{k(r) = (b - 1) / (\pi a^2) (1 + r^2 / a^2)^{-b}}.}
#'   \item{`"invPowerLaw"`}{`a > 0`, `b > 2`:
#'     \eqn{k(r) = (b - 1)(b - 2) / (2 \pi a^2) (1 + r / a)^{-b}}.}
#'   \item{`"weibull"`}{`a > 0`, `b > 0`:
#'     \eqn{k(r) = b / (2 \pi a^2) r^{b - 2} \exp(-(r / a)^b)}.}
#' }
#' `family` can also be a function `function(r, options)` returning such a
#' density.
#'
#' Two ways of putting the kernel on the grid are available:
#' \describe{
#'   \item{`"point"`}{(default) the density is evaluated at the cell centres
#'     and the matrix is rescaled to sum to 1. Fine when the kernel is wider
#'     than a cell.}
#'   \item{`"cell"`}{each cell gets the mass of the kernel over the cell (mean
#'     of `subcells^2` points per cell times the cell area), and the mass that
#'     is not resolved (below the cell size, or beyond the window) stays in the
#'     central cell. Use it when the kernel is narrower than a cell, e.g. a
#'     spray-drift kernel fitted with [fit_kernel()].}
#' }
#'
#' @param radius Numeric. Scale of the kernel in metres: the window extends
#'   `size_std * radius` on each side of the centre. For the Gaussian family it
#'   is also the standard deviation (unless `options$sd` is given).
#' @param GSD Numeric. Ground sampling distance (cell size) in metres.
#' @param size_std Numeric. Half-size of the window, in number of `radius`.
#' @param family Character (one of the families in Details) or a function
#'   `function(r, options)`.
#' @param options List. Parameters of the kernel family.
#' @param discretisation Character. `"point"` or `"cell"` (see Details).
#' @param subcells Integer. Number of points per cell side used by
#'   `discretisation = "cell"`.
#'
#' @return A square matrix with an odd number of rows, summing to 1.
#'
#' @seealso [compute_dispersal()], [deposition()], [fit_kernel()]
#' @examples
#' k <- compute_kernel(radius = 50, GSD = 25)
#' sum(k)
#' # a long-tailed spray-drift kernel, over a window of 500 m
#' k <- compute_kernel(radius = 500, GSD = 20, size_std = 1,
#'                     family = "k2Dt", options = list(a = 0.08, b = 1.49),
#'                     discretisation = "cell")
#' k[26, 26]   # mass that stays in the cell of the source
#' @export
compute_kernel <- function(radius, GSD, size_std = 1.5, family = "gaussian",
                           options = list(), discretisation = c("point", "cell"),
                           subcells = 9) {
  discretisation <- match.arg(discretisation)
  if (identical(family, "gaussian") && is.null(options$sd)) options$sd <- radius
  dens <- .kernel_density(family, options)

  half_size <- ceiling(size_std * radius / GSD)
  d <- seq(-half_size, half_size) * GSD
  dist <- function(x, y) sqrt(x^2 + y^2)

  if (discretisation == "point") {
    k <- dens(outer(d, d, dist))
    if (any(!is.finite(k))) {
      stop("The kernel is not finite at the centre: use discretisation = \"cell\".")
    }
    return(k / sum(k))
  }

  sub <- (seq_len(subcells) - (subcells + 1) / 2) / subcells * GSD
  k <- matrix(0, length(d), length(d))
  for (sx in sub) for (sy in sub) k <- k + dens(outer(d + sx, d + sy, dist))
  k <- k / subcells^2 * GSD^2
  k[!is.finite(k)] <- 0
  i0 <- half_size + 1
  k[i0, i0] <- 0
  if (sum(k) > 1) {
    warning("The kernel mass outside the central cell exceeds 1: it is rescaled to 1.")
    k <- k / sum(k)
  }
  k[i0, i0] <- 1 - sum(k)
  k
}

# Isotropic kernel densities k(r) (r in metres), integrating to 1 over the plane
.kernel_families <- list(
  gaussian       = function(r, o) exp(-r^2 / (2 * o$sd^2)) / (2 * pi * o$sd^2),
  negExponential = function(r, o) exp(-r / o$a) / (2 * pi * o$a^2),
  geometric      = function(r, o) (o$a + 1) * (o$a + 2) / (2 * pi) * (1 + r)^o$a,
  k2Dt           = function(r, o) (o$b - 1) / (pi * o$a^2) * (1 + r^2 / o$a^2)^(-o$b),
  invPowerLaw    = function(r, o) (o$b - 1) * (o$b - 2) / (2 * pi * o$a^2) * (1 + r / o$a)^(-o$b),
  weibull        = function(r, o) o$b / (2 * pi * o$a^2) * r^(o$b - 2) * exp(-(r / o$a)^o$b)
)

#' Kernel density as a function of the distance only
#' @noRd
.kernel_density <- function(family, options) {
  f <- if (is.function(family)) family else .kernel_families[[family]]
  if (is.null(f)) {
    stop(sprintf("Unknown kernel family '%s'. Available: %s.", family,
                 paste(names(.kernel_families), collapse = ", ")))
  }
  function(r) f(r, options)
}
