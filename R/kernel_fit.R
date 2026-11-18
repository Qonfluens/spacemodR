# ===============================
# Spray-drift curves and fit of a dispersal kernel to them
# ===============================

#' Rautmann basic drift curve
#'
#' @description
#' Spray-drift deposit at a distance `d` (m) from the field edge, from the
#' basic drift values of Rautmann et al. (2001) as regressed in FOCUS (2001,
#' Appendix B): \eqn{A d^B} in \% of the applied dose. The function returns a
#' **fraction** of the applied dose, \eqn{A d^B / 100}.
#'
#' @details
#' The default parameters are the FOCUS values for arable crops, one
#' application, 90th percentile: 2.76 \% of the dose at 1 m, 0.29 \% at 10 m,
#' 0.06 \% at 50 m. As in FOCUS, `d` is set to `d_min` (1 m) below `d_min`.
#' The curves are fitted on 1 to 50 m.
#'
#' @param d Numeric. Distance to the field edge (m).
#' @param A,B Numeric. Parameters of the curve.
#' @param d_min Numeric. Distances below `d_min` are set to `d_min`.
#'
#' @return A numeric vector: deposit as a fraction of the applied dose.
#'
#' @references
#' Rautmann D, Streloke M, Winkler R (2001). New basic drift values in the
#' authorisation procedure for plant protection products. Mitteilungen aus der
#' Biologischen Bundesanstalt fur Land- und Forstwirtschaft 383, 133-141.
#'
#' FOCUS (2001). FOCUS Surface Water Scenarios in the EU Evaluation Process
#' under 91/414/EEC. SANCO/4802/2001-rev.2, Appendix B.
#'
#' @examples
#' rautmann(c(1, 10, 50)) * 100   # % of the dose
#' @export
rautmann <- function(d, A = 2.7593, B = -0.9778, d_min = 1) {
  A * pmax(d, d_min)^B / 100
}

#' Deposit of a kernel at a distance from the edge of a field
#'
#' @description
#' Deposit, as a fraction of the applied dose, at a distance `d` from the edge
#' of a large field (a half-plane) uniformly sprayed, when each point of the
#' field spreads its dose with an isotropic kernel. This is the quantity
#' described by drift curves such as [rautmann()].
#'
#' @details
#' For an isotropic kernel \eqn{k(r)} integrating to 1 over the plane,
#' \deqn{D(d) = \int_d^\infty k(r)\, 2 r \arccos(d / r)\, dr,}
#' the mass of the kernel beyond a line at distance \eqn{d}; \eqn{D(0) = 1/2}.
#'
#' @param d Numeric. Distances to the field edge (m).
#' @param family,options Kernel family and its parameters, as in
#'   [compute_kernel()].
#'
#' @return A numeric vector: deposit as a fraction of the applied dose.
#'
#' @examples
#' kernel_edge(c(1, 10, 50), "k2Dt", list(a = 0.08, b = 1.49))
#' rautmann(c(1, 10, 50))
#' @export
kernel_edge <- function(d, family, options) {
  dens <- .kernel_density(family, options)
  vapply(d, function(di) {
    if (di <= 0) return(0.5)
    stats::integrate(function(r) dens(r) * 2 * r * acos(pmin(di / r, 1)),
                     lower = di, upper = Inf, rel.tol = 1e-7,
                     subdivisions = 1000L, stop.on.error = FALSE)$value
  }, numeric(1))
}

# start values and bounds of the parameters, per kernel family
.fit_kernel_defaults <- list(
  gaussian       = list(start = c(sd = 1),         lower = c(sd = 0),        upper = c(sd = Inf)),
  negExponential = list(start = c(a = 1),          lower = c(a = 0),         upper = c(a = Inf)),
  geometric      = list(start = c(a = -3),         lower = c(a = -Inf),      upper = c(a = -2)),
  k2Dt           = list(start = c(a = 1, b = 1.5), lower = c(a = 0, b = 1),  upper = c(a = Inf, b = Inf)),
  invPowerLaw    = list(start = c(a = 1, b = 3),   lower = c(a = 0, b = 2),  upper = c(a = Inf, b = Inf)),
  weibull        = list(start = c(a = 1, b = 1),   lower = c(a = 0, b = 0),  upper = c(a = Inf, b = Inf))
)

#' Fit a dispersal kernel to a drift curve
#'
#' @description
#' Finds the parameters of an isotropic kernel whose field-edge deposit
#' ([kernel_edge()]) best matches a target drift curve, by default the
#' Rautmann curve for arable crops ([rautmann()]). The criterion is the sum of
#' squared differences of the log10 deposits at the distances `d`.
#'
#' @details
#' Each parameter is optimised on an unconstrained scale (logit or log of the
#' distance to its bounds) with [stats::optim()], so the bounds are never
#' reached. Start values and bounds are provided for the families of
#' [compute_kernel()]; for a function, give `start`, `lower` and `upper`.
#'
#' A kernel fitted to spray drift is usually much narrower than a cell (a few
#' centimetres): use it in [compute_kernel()] with `discretisation = "cell"`.
#'
#' @param family Kernel family, as in [compute_kernel()].
#' @param d Numeric. Distances to the field edge (m) where curves are compared.
#' @param target Numeric. Target deposit (fraction of the dose) at `d`.
#' @param start,lower,upper Named numeric vectors. Start values and bounds of
#'   the parameters.
#'
#' @return A list of class `kernel_fit` with `family`, `options` (the fitted
#'   parameters, to pass to [compute_kernel()]), `rmse_log10` (root mean
#'   square error of the log10 deposits), `convergence` (from `optim`) and
#'   `fit`, a data frame of `d`, `target` and `fitted`.
#'
#' @examples
#' \donttest{
#' fit <- fit_kernel("k2Dt")
#' fit
#' }
#' @export
fit_kernel <- function(family,
                       d = c(1, 2, 3, 5, 7.5, 10, 15, 20, 30, 50),
                       target = rautmann(d),
                       start = NULL, lower = NULL, upper = NULL) {
  if (length(d) != length(target)) stop("`d` and `target` must have the same length.")
  if (any(d <= 0) || any(target <= 0)) stop("`d` and `target` must be strictly positive.")
  def <- if (is.character(family)) .fit_kernel_defaults[[family]] else NULL
  start <- if (is.null(start)) def$start else start
  if (is.null(start) || is.null(names(start))) stop("Give a named `start` vector for this kernel.")
  lower <- if (is.null(lower)) def$lower[names(start)] else lower
  upper <- if (is.null(upper)) def$upper[names(start)] else upper
  if (is.null(lower)) lower <- rep(-Inf, length(start))
  if (is.null(upper)) upper <- rep(Inf, length(start))

  # constrained parameter <-> unconstrained scale, one parameter at a time
  to_par <- function(th) stats::setNames(mapply(function(t, lo, up) {
    if (is.finite(lo) && is.finite(up)) lo + (up - lo) * stats::plogis(t)
    else if (is.finite(lo)) lo + exp(t)
    else if (is.finite(up)) up - exp(t)
    else t
  }, th, lower, upper), names(start))
  to_theta <- function(p) mapply(function(v, lo, up) {
    if (is.finite(lo) && is.finite(up)) stats::qlogis((v - lo) / (up - lo))
    else if (is.finite(lo)) log(v - lo)
    else if (is.finite(up)) log(up - v)
    else v
  }, p, lower, upper)

  objective <- function(th) {
    v <- tryCatch(kernel_edge(d, family, as.list(to_par(th))), error = function(e) NA)
    if (any(!is.finite(v))) return(1e10)
    sum((log10(pmax(v, 1e-300)) - log10(target))^2)
  }
  th0 <- to_theta(start)
  if (length(th0) == 1) {
    opt <- stats::optim(th0, objective, method = "BFGS")
  } else {
    opt <- stats::optim(th0, objective, control = list(maxit = 2000, reltol = 1e-12))
    opt <- stats::optim(opt$par, objective, method = "BFGS")
  }
  options <- as.list(to_par(opt$par))
  structure(list(family = family,
                 options = options,
                 rmse_log10 = sqrt(opt$value / length(d)),
                 convergence = opt$convergence,
                 fit = data.frame(d = d, target = target,
                                  fitted = kernel_edge(d, family, options))),
            class = "kernel_fit")
}

#' @export
print.kernel_fit <- function(x, ...) {
  fam <- if (is.character(x$family)) x$family else "<function>"
  cat("Kernel", fam, "fitted on", nrow(x$fit), "distances\n")
  cat("Parameters:", paste(names(x$options), signif(unlist(x$options), 4),
                           sep = " = ", collapse = ", "), "\n")
  cat("RMSE of log10 deposit:", signif(x$rmse_log10, 3),
      "(factor", signif(10^x$rmse_log10, 3), ")\n")
  invisible(x)
}
