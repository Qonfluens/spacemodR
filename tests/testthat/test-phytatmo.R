test_that("phytatmo sites and substances tables", {

  testthat::skip_on_cran()
  testthat::skip_if_offline()
  cache <- tempfile("phytatmo_")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  sites <- tryCatch(spacemodR::get_phytatmo_sites(cache_dir = cache),
                    error = function(e) testthat::skip(conditionMessage(e)))
  expect_s3_class(sites, "sf")
  expect_true(nrow(sites) > 200)
  expect_equal(sf::st_crs(sites)$epsg, 2154L)
  expect_true(all(nchar(sites$insee) == 5))
  expect_false(anyDuplicated(sites$site_id) > 0)

  subs <- spacemodR::get_phytatmo_substances("^folpel$", cache_dir = cache)
  expect_equal(subs$substance, "Folpel")
  expect_true(subs$n_quantified > 0)
  expect_equal(subs$use, "fungicide")

  herb <- spacemodR::get_phytatmo_substances(use = "herbicide", metabolites = FALSE,
                                             cache_dir = cache)
  expect_true(all(c("Diflufenicanil", "Glyphosate", "Prosulfocarbe") %in% herb$substance))
  expect_false(any(herb$metabolite))
  expect_true(all(herb$use == "herbicide"))
})

test_that("phytatmo measures in a region of interest", {

  testthat::skip_on_cran()
  testthat::skip_if_offline()
  cache <- tempfile("phytatmo_")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  # Oysonville (LIGAIR), measured from 2002 to 2017
  roi <- sf::st_sfc(sf::st_point(c(622694, 6810607)), crs = 2154)
  x <- tryCatch(
    spacemodR::get_phytatmo(roi, buffer = 1000, substances = c("folpel", "Lindane"),
                            years = 2006:2007, cache_dir = cache, quiet = TRUE),
    error = function(e) testthat::skip(conditionMessage(e)))

  expect_s3_class(x, "sf")
  expect_true(nrow(x) > 0)
  expect_setequal(unique(x$substance), c("Folpel", "Lindane"))
  expect_true(all(x$year %in% 2006:2007))
  expect_true(all(x$flag %in% c("quantified", "<LQ", "<LD")))
  expect_true(all(x$commune == "Oysonville"))
  expect_s3_class(x$date_start, "POSIXct")
  expect_false(anyNA(x$date_start))
  expect_true(all(x$date_end > x$date_start))
  expect_equal(sf::st_crs(x)$epsg, 2154L)
  # the site file is now in the cache
  expect_true(length(list.files(cache, "^site_.*\\.csv\\.gz$", recursive = TRUE)) == 1)

  expect_warning(y <- spacemodR::get_phytatmo(roi, buffer = 1000, substances = c("Folpel", "nothing"),
                                              years = 2006, cache_dir = cache, quiet = TRUE),
                 "Unknown substance")
  expect_true(all(y$substance == "Folpel"))

  # 500 m away from the site, without buffer
  roi_off <- sf::st_sfc(sf::st_point(c(623194, 6810607)), crs = 2154)
  expect_message(none <- spacemodR::get_phytatmo(roi_off, cache_dir = cache),
                 "No PhytAtmo measure")
  expect_s3_class(none, "sf")
  expect_equal(nrow(none), 0)
})

test_that("get_phytatmo checks its arguments", {
  expect_error(get_phytatmo(roi = "here"), "sf")
  expect_error(get_phytatmo(substances = 1), "character")
  expect_error(get_phytatmo(years = "2020"), "numeric")
  roi <- sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154)
  expect_error(get_phytatmo(roi, buffer = -1), "positive")
})
