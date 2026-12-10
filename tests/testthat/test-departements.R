square <- function(x0, y0, size = 10000) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x0 + size, y0), c(x0 + size, y0 + size),
                            c(x0, y0 + size), c(x0, y0))))
}
# three departments side by side, in Lambert-93
dpts <- sf::st_sf(code = c("01", "02", "03"),
                  geometry = sf::st_sfc(square(0, 0), square(10000, 0), square(20000, 0),
                                        crs = 2154))

test_that("the ROI can be sf or sfc", {
  roi_sfc <- sf::st_sfc(square(2000, 2000, 1000), crs = 2154)
  expect_equal(spacemodR:::.dpt_intersect(dpts, roi_sfc), "01")
  expect_equal(spacemodR:::.dpt_intersect(dpts, sf::st_sf(geometry = roi_sfc)), "01")
})

test_that("all geometries of the ROI are used, not only the first", {
  roi <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(square(2000, 2000, 1000),
                                                   square(22000, 2000, 1000), crs = 2154))
  expect_equal(spacemodR:::.dpt_intersect(dpts, roi), c("01", "03"))
})

test_that("the ROI is reprojected to Lambert-93", {
  roi <- sf::st_transform(sf::st_sfc(square(12000, 2000, 1000), crs = 2154), 4326)
  expect_equal(spacemodR:::.dpt_intersect(dpts, roi), "02")
})

test_that("bad ROIs give clear errors", {
  expect_error(spacemodR:::.dpt_intersect(dpts, data.frame(x = 1)), "sf or sfc")
  expect_error(spacemodR:::.dpt_intersect(dpts, sf::st_sfc(square(0, 0))), "no CRS")
})

test_that("get_departements_for_roi() works on the documented example (online)", {
  skip_on_cran()
  skip_if_offline()
  roi <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = 600000, ymin = 6600000, xmax = 650000, ymax = 6650000), crs = 2154))
  codes <- tryCatch(get_departements_for_roi(roi), error = function(e) skip(conditionMessage(e)))
  expect_type(codes, "character")
  expect_gt(length(codes), 0)
})
