#' Disperse a species or variable over the landscape
#'
#' @description
#' Applies a dispersal mechanism to a specific layer of the `spacemodel` object.
#' This function acts as a wrapper around \code{\link{compute_dispersal}} to handle
#' the `spacemodel` class structure.
#'
#' @param spacemodel A \code{spacemodel} object.
#' @param layer Character or Integer. The name or index of the layer to disperse
#' (e.g., "Fox", 1).
#' @param method Character. The dispersal method to use. Options are:
#' \itemize{
#'   \item \code{"convolution"} (default): Uses a moving window (kernel).
#'   \item \code{"fft"}: Same convolution, computed by fast Fourier transform.
#'     Much faster for large kernels (e.g. long-tailed drift kernels).
#'   \item \code{"omniscape"}: Uses Circuit Theory (via Julia and Omniscape.jl).
#' }
#' @param method_option A list of parameters specific to the chosen method:
#' \itemize{
#'   \item For \code{"convolution"} and \code{"fft"}: must contain \code{kernel}
#'     (a matrix, see \code{\link{compute_kernel}}).
#'   \item For \code{"omniscape"}: must contain \code{resistance} (SpatRaster) and \code{radius} (numeric).
#' }
#' @param na_rule Character. How missing cells (`NA`, e.g. non-habitat) inside
#'   the kernel window are handled by `"convolution"` and `"fft"`: `"zero"`
#'   (default), `"window"` or `"renormalize"`. See [compute_dispersal()].
#'
#' @return The \code{spacemodel} object with the specified layer updated with dispersed values.
#'
#' @examples
#' \dontrun{
#' # 1. Convolution example
#' my_kernel <- matrix(1, nrow=3, ncol=3)
#' sm_updated <- dispersal(sm, layer = "Predator", method = "convolution",
#'                         method_option = list(kernel = my_kernel))
#'
#' # 2. Omniscape example (requires Julia)
#' sm_updated <- dispersal(sm, layer = "Predator", method = "omniscape",
#'                         method_option = list(resistance = res_map, radius = 10))
#' }
#'
#' @seealso \code{\link{compute_dispersal}}
#' @export
dispersal <- function(spacemodel,
                      layer = 1,
                      method = "convolution",
                      method_option = list(),
                      na_rule = c("zero", "window", "renormalize")) {
  na_rule <- match.arg(na_rule)

  # Secure raster for computing
  input_rast <- spacemodel[[layer]]
  # Compute dispersal using generic engine
  out_rast <- compute_dispersal(
    x = input_rast,
    method = method,
    options = method_option,
    mask = input_rast, # Apply mask to keep original NAs
    na_rule = na_rule
  )
  # Update the spacemodel layer
  spacemodel[[layer]] <- out_rast
  return(spacemodel)
}
# ===============================
# Dispersal Method
# ===============================

#' Compute dispersal or spread map (Generic Engine)
#'
#' @description
#' Low-level function to apply spatial processing (Convolution or External algorithms)
#' to a raster. It handles NA masking and method dispatch to Julia if necessary.
#'
#' @details
#' `"convolution"` and `"fft"` compute the same convolution of each layer of
#' `x` with `options$kernel` (a matrix with an odd number of rows and columns,
#' laid out like a raster). Cells outside the raster count as 0, so the mass
#' dispersed beyond the edges is lost. `NA` cells of `x` stay `NA` in the
#' output. `"convolution"` uses [terra::focal()], whose cost grows with the
#' size of the kernel; `"fft"` uses [stats::fft()] on a zero-padded grid, whose
#' cost does not depend on the kernel size: use it for kernels larger than
#' about 20 x 20 cells. Both give the same result for each `na_rule`.
#'
#' `na_rule` says how `NA` cells inside the kernel window count:
#' \itemize{
#'   \item `"zero"` (default): they count as 0, like the cells outside the
#'     raster. A cell next to a non-habitat cell keeps a value, but the part
#'     of the kernel on `NA` cells is lost. Use it to spread a habitat or a
#'     quantity (dispersal): what falls on `NA` cells is lost.
#'   \item `"renormalize"`: the sum is divided by the weight of the kernel on
#'     the cells that are not `NA` and inside the raster, so the result is the
#'     kernel-weighted mean of the valid cells. Use it for an average over a
#'     home range (exposure): an animal only feeds where it can go. With a
#'     kernel that sums to 1, it equals `"zero"` wherever the whole window is
#'     valid.
#'   \item `"window"`: a window that holds an `NA` cell gives `NA`
#'     ([terra::focal()] default). This was the rule of `"convolution"` before
#'     spacemodR 0.4.0; it removes every cell closer than half a kernel to an
#'     `NA` cell.
#' }
#'
#' @param x SpatRaster. Source layer(s) to disperse.
#' @param method Character. "convolution", "fft" or "omniscape".
#' @param options List. Parameters (e.g., `kernel` for convolution and fft).
#' @param mask SpatRaster (optional). A mask to apply after dispersion (e.g., maintain original NA structure).
#' @param na_rule Character. `"zero"` (default), `"renormalize"` or `"window"`:
#'   how `NA` cells inside the kernel window count (see Details). Not used by
#'   `"omniscape"`.
#'
#' @return A \code{\link[terra]{SpatRaster}} object containing the dispersed values.
#'
#' @export
compute_dispersal <- function(x, method = "convolution", options = list(), mask = NULL,
                              na_rule = c("zero", "window", "renormalize")) {
  na_rule <- match.arg(na_rule)

  # 1. Dispatch Method
  if (method %in% c("convolution", "fft")) {
    k <- options$kernel
    if (is.null(k) || !is.matrix(k)) {
      stop(sprintf("Method '%s' requires a 'kernel' matrix in 'method_option'.", method))
    }
    if (nrow(k) %% 2 == 0 || ncol(k) %% 2 == 0) {
      stop("The kernel must have an odd number of rows and columns.")
    }
  }

  if (method == "fft") {
    out <- .fft_dispersal(x, k, na_rule)

  } else if (method == "convolution") {
    # --- CONVOLUTION (Terra) ---
    # focal() computes a correlation: flip the kernel to get a convolution
    w <- k[nrow(k):1, ncol(k):1, drop = FALSE]
    focal_sum <- function(r, na.rm) terra::focal(
      r, w = w, fun = "sum", na.rm = na.rm,
      na.policy = "omit", fillvalue = 0, expand = FALSE
    )
    out <- focal_sum(x, na.rm = na_rule != "window")
    if (na_rule == "renormalize") {
      # weight of the kernel on the valid cells (inside the raster, not NA)
      valid <- terra::ifel(is.na(x), 0, 1)
      den <- focal_sum(valid, na.rm = FALSE)
      out <- terra::ifel(den > 0, out / den, NA)
    }
    names(out) <- names(x)   # focal() names the layers "focal_sum"

  } else if (method == "omniscape") {
    # --- OMNISCAPE (Julia) ---
    # Cette méthode nécessite Julia et le package Omniscape.jl
    out <- run_julia_omniscape(x, options)

  } else {
    stop(sprintf("Dispersal method '%s' is not recognized.", method))
  }

  # 2. Mask (Smart handling)
  if (!is.null(mask)) {
    out <- terra::mask(out, mask)
  }

  return(out)
}

#' Convolution of each layer of a raster with a kernel, by FFT
#' @noRd
.fft_dispersal <- function(x, kernel, na_rule = "zero") {
  nr <- terra::nrow(x); nc <- terra::ncol(x)
  kr <- nrow(kernel); kc <- ncol(kernel)
  # zero padding to avoid the wrap-around of the circular convolution
  pr <- stats::nextn(nr + kr - 1); pc <- stats::nextn(nc + kc - 1)
  pad <- function(m) {
    out <- matrix(0, pr, pc)
    out[seq_len(nrow(m)), seq_len(ncol(m))] <- m
    out
  }
  fk <- stats::fft(pad(kernel))
  conv2 <- function(m, f) {
    conv <- Re(stats::fft(stats::fft(pad(m)) * f, inverse = TRUE)) / (pr * pc)
    conv[rows, cols, drop = FALSE]
  }
  rows <- (kr - 1) / 2 + seq_len(nr)
  cols <- (kc - 1) / 2 + seq_len(nc)
  positive <- all(kernel >= 0)

  vals <- terra::values(x, mat = TRUE)   # one column per layer, cells by row
  out_vals <- vals
  # the whole window, for na_rule = "window"
  if (na_rule == "window") fw <- stats::fft(pad(matrix(1, kr, kc)))
  for (i in seq_len(ncol(vals))) {
    v <- vals[, i]
    miss <- is.na(v)
    v[miss] <- 0
    conv <- conv2(matrix(v, nr, nc, byrow = TRUE), fk)
    if (positive && all(v >= 0)) conv[conv < 0] <- 0   # rounding errors of the FFT
    if (any(miss) && na_rule == "window") {
      touched <- conv2(matrix(as.numeric(miss), nr, nc, byrow = TRUE), fw) > 0.5
      conv[touched] <- NA
    } else if (na_rule == "renormalize") {
      den <- conv2(matrix(as.numeric(!miss), nr, nc, byrow = TRUE), fk)
      conv <- ifelse(den > 1e-12, conv / den, NA)
    }
    out_vals[, i] <- as.vector(t(conv))
  }
  out_vals[is.na(vals)] <- NA
  out <- terra::rast(x)
  terra::values(out) <- out_vals
  out
}

#' @section Using Omniscape (Julia):
#' To use `method = "omniscape"`, you must have Julia installed on your machine
#' and the `JuliaCall` R package.
#'
#' \strong{First-time setup:}
#' \enumerate{
#'   \item Install Julia from \url{https://julialang.org/downloads/}
#'   \item In R, install JuliaCall: \code{install.packages("JuliaCall")}
#'   \item Setup Julia in R: \code{JuliaCall::julia_setup(installJulia = TRUE)}
#'   \item Install the Omniscape package in Julia (via R):
#'     \code{JuliaCall::julia_install_package("Omniscape")}
#' }
#'
#' \strong{Usage example:}
#' \preformatted{
#' # 1. Initialize Julia (Required at the start of the session)
#' library(JuliaCall)
#' julia_setup()
#'
#' # 2. Define inputs
#' my_habitat <- ... # SpatRaster
#' my_resistance <- ... # SpatRaster (1 = low resistance, 100 = high)
#'
#' # 3. Run dispersal
#' # This will compute connectivity using Circuit Theory
#' dispersed_map <- dispersal(
#'   spacemodel = my_model,
#'   layer = "Fox",
#'   method = "omniscape",
#'   method_option = list(
#'     resistance = my_resistance,
#'     radius = 15 # Moving window radius in pixels
#'   )
#' )
#' }
#'
#' @noRd
run_julia_omniscape <- function(x, options) {

  if (is.null(options$resistance) || is.null(options$radius)) {
    stop("Options 'resistance' and 'radius' are mandatory for omniscape.")
  }

  # --- A. PRÉPARATION DU DOSSIER TEMPORAIRE ---
  tmp_dir <- tempfile(pattern = "omniscape_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  src_file <- file.path(tmp_dir, "source.tif")
  res_file <- file.path(tmp_dir, "resistance.tif")
  out_dir  <- file.path(tmp_dir, "output")

  # --- B. EXPORT DES RASTERS (R -> Disque) ---
  src_rast <- x
  src_rast[is.na(src_rast)] <- 0

  terra::writeRaster(src_rast, src_file, overwrite = TRUE)
  terra::writeRaster(options$resistance, res_file, overwrite = TRUE)

  # --- C. CRÉATION DU FICHIER DE CONFIGURATION .INI ---
  ini_file <- file.path(tmp_dir, "config.ini")
  ini_content <- c(
    "[Required arguments]",
    sprintf("resistance_file = %s", res_file),
    sprintf("radius = %d", as.integer(options$radius)),
    sprintf("project_name = %s", out_dir),
    "",
    "[General options]",
    sprintf("source_file = %s", src_file),
    "block_size = 1",
    "source_from_resistance = false",
    "solver = cg+amg"
  )
  writeLines(ini_content, ini_file)

  # --- D. GÉNÉRATION DU SCRIPT JULIA ---
  jl_script <- file.path(tmp_dir, "run_omniscape.jl")

  # Julia ne fait plus que lire le fichier .ini !
  jl_code <- sprintf('
    using Pkg
    using Omniscape
    run_omniscape("%s")
  ', ini_file)

  writeLines(jl_code, jl_script)

  # --- E. EXÉCUTION ISOLÉE DE JULIA ---
  message("Running Omniscape in an isolated Julia sub-process...")
  status <- system2("julia", args = c(jl_script))

  if (status != 0) {
    stop("Omniscape Julia process failed. Check the logs above.")
  }

  # --- F. LECTURE DU RÉSULTAT (Disque -> R) ---
  out_file <- file.path(out_dir, "cum_currmap.tif")

  if (!file.exists(out_file)) {
    stop("Expected output file 'cum_currmap.tif' was not generated by Omniscape.")
  }

  out_rast_temp <- terra::rast(out_file)

  out_rast <- terra::rast(terra::ext(out_rast_temp),
                          resolution = terra::res(out_rast_temp),
                          crs = terra::crs(out_rast_temp))
  terra::values(out_rast) <- terra::values(out_rast_temp)

  out_rast[is.na(x)] <- NA

  return(out_rast)
}
