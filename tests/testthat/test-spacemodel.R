make_stack <- function(names = c("soil", "a", "b")) {
  r <- terra::rast(nrows = 12, ncols = 12, nlyrs = length(names), vals = runif(144 * length(names)))
  names(r) <- names
  r
}
web <- trophic() |> add_link("soil", "a", 1) |> add_link("a", "b", 1)

test_that("spacemodel() returns a spacemodel that is a SpatRaster", {
  m <- spacemodel(make_stack(), web)
  expect_s4_class(m, "spacemodel")
  expect_true(inherits(m, "spacemodel"))
  expect_true(inherits(m, "SpatRaster"))
  expect_true(isTRUE(attr(m, "spacemodel")))
  expect_identical(attr(m, "trophic_tbl"), web)
})

test_that("the layer names must match the food web", {
  expect_error(spacemodel(make_stack(c("soil", "a", "c")), web), "same names")
  expect_error(spacemodel(make_stack(c("soil", "a", "a")), web), "same names")
  expect_error(spacemodel(make_stack(c("soil", "a")), web), "same length")
})

test_that("the class survives the workflow", {
  m <- spacemodel(make_stack(), web)
  k <- compute_kernel(radius = 2, GSD = 1, size_std = 2)
  m <- dispersal(m, "a", method_option = list(kernel = k))
  expect_s4_class(m, "spacemodel")
  m[["soil"]][] <- runif(144)
  expect_s4_class(m, "spacemodel")
  expect_false(is.null(attr(m, "trophic_tbl")))
  out <- transfer(m, list(soil = NA, a = k, b = k), flux(m))
  expect_true(inherits(out, "SpatRaster"))
  expect_equal(names(out), c("soil", "a", "b"))
})

test_that("printing shows the layers and their trophic level", {
  m <- spacemodel(make_stack(), web)
  out <- capture.output(print(m))
  expect_match(out[1], "spacemodel: 3 layers")
  expect_true(any(grepl("soil \\(1\\), a \\(2\\), b \\(3\\)", out)))
  expect_true(any(grepl("^resolution", out)))
})

test_that("plot() draws the food web or the layers", {
  m <- spacemodel(make_stack(), web)
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit({ grDevices::dev.off(); unlink(f) })
  expect_no_error(plot(m, graph = TRUE))
  expect_no_error(plot(m))
  expect_no_error(plot(m, 2))
})
