make_raster <- function(seed = 1) {
  set.seed(seed)
  r <- terra::rast(nrows = 30, ncols = 35, ext = c(0, 35, 0, 30))
  terra::values(r) <- runif(terra::ncell(r))
  r[sample(terra::ncell(r), 60)] <- NA
  r[10:13, 15:20] <- NA
  r
}
k <- compute_kernel(radius = 1.5, GSD = 1, size_std = 2)

test_that("convolution and fft agree for every na_rule", {
  r <- make_raster()
  for (rule in c("zero", "renormalize", "window")) {
    a <- terra::values(compute_dispersal(r, "convolution", list(kernel = k), na_rule = rule))
    b <- terra::values(compute_dispersal(r, "fft", list(kernel = k), na_rule = rule))
    expect_identical(is.na(a), is.na(b), info = rule)
    expect_equal(a, b, tolerance = 1e-10, info = rule)
  }
})

test_that("zero and renormalize keep every valid cell, window removes cells near NA", {
  r <- make_raster()
  valid <- sum(!is.na(terra::values(r)))
  n_valid <- function(rule) sum(!is.na(terra::values(compute_dispersal(r, "convolution", list(kernel = k), na_rule = rule))))
  expect_equal(n_valid("zero"), valid)
  expect_equal(n_valid("renormalize"), valid)
  expect_lt(n_valid("window"), valid)
})

test_that("window gives back the rule of spacemodR 0.3.5", {
  r <- make_raster()
  old <- terra::focal(r, w = k[nrow(k):1, ncol(k):1], fun = "sum",
                      na.policy = "omit", fillvalue = 0, expand = FALSE)
  new <- compute_dispersal(r, "convolution", list(kernel = k), na_rule = "window")
  expect_equal(terra::values(new, mat = FALSE), terra::values(old, mat = FALSE))
})

test_that("renormalize is a weighted mean of the valid cells", {
  r <- make_raster()
  const <- terra::ifel(is.na(r), NA, 3)
  out <- terra::values(compute_dispersal(const, "convolution", list(kernel = k), na_rule = "renormalize"))
  expect_equal(range(out, na.rm = TRUE), c(3, 3))
  # with no NA and away from the edges, it equals zero
  full <- terra::rast(nrows = 20, ncols = 20, vals = runif(400))
  a <- terra::values(compute_dispersal(full, "fft", list(kernel = k), na_rule = "renormalize"), mat = FALSE)
  b <- terra::values(compute_dispersal(full, "fft", list(kernel = k), na_rule = "zero"), mat = FALSE)
  inner <- matrix(seq_len(400), 20, 20, byrow = TRUE)[6:15, 6:15]
  expect_equal(a[inner], b[inner])
})

test_that("dispersal() and transfer() pass na_rule on", {
  st <- c(make_raster(1), make_raster(2), make_raster(3))
  names(st) <- c("soil", "a", "b")
  web <- trophic() |> add_link("soil", "a", 1) |> add_link("a", "b", 1)
  m <- spacemodel(st, web)
  d0 <- dispersal(m, "a", method_option = list(kernel = k))
  dw <- dispersal(m, "a", method_option = list(kernel = k), na_rule = "window")
  expect_gt(sum(!is.na(terra::values(d0[["a"]]))), sum(!is.na(terra::values(dw[["a"]]))))
  kernels <- list(soil = NA, a = k, b = k)
  t_def <- transfer(m, kernels, flux(m))
  t_ren <- transfer(m, kernels, flux(m), na_rule = "renormalize")
  t_win <- transfer(m, kernels, flux(m), na_rule = "window")
  expect_equal(terra::values(t_def), terra::values(t_ren))
  expect_gt(sum(!is.na(terra::values(t_def[["b"]]))), sum(!is.na(terra::values(t_win[["b"]]))))
  expect_error(transfer(m, kernels, flux(m), na_rule = "nope"))
})
