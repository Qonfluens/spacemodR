test_that("compute_kernel keeps the historical Gaussian kernel", {
  old <- function(radius, GSD, size_std = 1.5) {
    h <- ceiling(size_std * radius / GSD)
    g <- expand.grid(x = seq(-h, h), y = seq(-h, h))
    v <- exp(-(g$x^2 + g$y^2) / (2 * (radius / GSD)^2))
    matrix(v / sum(v), 2 * h + 1, 2 * h + 1)
  }
  expect_equal(compute_kernel(50, 25), old(50, 25))
  expect_equal(compute_kernel(150, 25, size_std = 0.5), old(150, 25, 0.5))
})

test_that("cell discretisation keeps the unresolved mass in the central cell", {
  k <- compute_kernel(500, 20, size_std = 1, family = "k2Dt",
                      options = list(a = 0.08, b = 1.49), discretisation = "cell")
  expect_equal(sum(k), 1)
  expect_gt(k[26, 26], 0.99)
  expect_error(compute_kernel(100, 20, family = "weibull", options = list(a = 1, b = 1)),
               "cell")
})

test_that("fft and focal convolutions agree", {
  r <- terra::rast(nrows = 30, ncols = 40, xmin = 0, xmax = 40, ymin = 0, ymax = 30)
  set.seed(1)
  terra::values(r) <- rpois(terra::ncell(r), 0.05)
  r <- c(r, r * 2)
  k <- matrix(runif(35), 5, 7)        # asymmetric: checks the orientation
  a <- compute_dispersal(r, "convolution", list(kernel = k))
  b <- compute_dispersal(r, "fft", list(kernel = k))
  expect_equal(terra::values(a), terra::values(b), ignore_attr = TRUE, tolerance = 1e-10)
  expect_error(compute_dispersal(r, "fft", list(kernel = matrix(1, 2, 2))), "odd")
})

test_that("deposition decays from each emission date with its own DT50", {
  grid <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 10)
  cell <- function(x, y) sf::st_polygon(list(rbind(c(x, y), c(x + 10, y),
    c(x + 10, y + 10), c(x, y + 10), c(x, y))))
  src <- sf::st_sf(id = c("A", "B"), dt50 = c(2, NA),
                   geometry = sf::st_sfc(cell(0, 10), cell(10, 0)))
  em <- data.frame(id = c("A", "B"), date = c(1, 4), emission = 10)
  dep <- deposition(src, em, grid, matrix(1), dates = 1:10, dt50 = "dt50")
  v <- unname(terra::values(dep))
  expect_equal(v[1, ], 10 * 2^(-(0:9) / 2))
  expect_equal(v[4, ], c(0, 0, 0, rep(10, 7)))
  dep2 <- deposition(src, em, grid, matrix(1), dates = 1:10, dt50 = 2)
  expect_equal(unname(terra::values(dep2))[4, ], c(0, 0, 0, 10 * 2^(-(0:6) / 2)))
  expect_error(deposition(src, em, grid, matrix(1), dates = 2:10), "dates")
  # two emissions of the same source on the same date add up
  em2 <- data.frame(id = "A", date = 1, emission = c(10, 5))
  dep3 <- deposition(src, em2, grid, matrix(1), dates = 1:2)
  expect_equal(unname(terra::values(dep3))[1, ], c(15, 15))
})

test_that("deposition conserves the mass inside the frame", {
  grid <- terra::rast(terra::ext(0, 1000, 0, 1000), resolution = 10, crs = "EPSG:2154")
  field <- sf::st_sf(id = 1, geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(400, 400), c(600, 400), c(600, 600), c(400, 600), c(400, 400)))), crs = 2154))
  k <- compute_kernel(30, 10, size_std = 3)
  em <- data.frame(id = 1, date = as.Date("2020-01-01"), emission = 1)
  dep <- deposition(field, em, grid, k, dates = as.Date("2020-01-01") + 0:1)
  expect_equal(sum(terra::values(dep[[2]])) * 100, 200 * 200, tolerance = 1e-8)
  expect_equal(as.Date(terra::time(dep)), as.Date("2020-01-01") + 0:1)
})

test_that("kernel_edge and fit_kernel match the Rautmann curve", {
  expect_equal(rautmann(c(0.5, 1)), c(0.027593, 0.027593))
  expect_equal(kernel_edge(0, "gaussian", list(sd = 1)), 0.5)
  # Gaussian: D(d) = 1 - pnorm(d / sd)
  expect_equal(kernel_edge(c(1, 2), "gaussian", list(sd = 1)), 1 - pnorm(c(1, 2)),
               tolerance = 1e-6)
  fit <- fit_kernel("k2Dt")
  expect_lt(fit$rmse_log10, 0.05)
  expect_equal(fit$options$b, 1 + 0.9778 / 2, tolerance = 0.02)
})
