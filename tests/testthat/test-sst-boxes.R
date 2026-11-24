test_that("custom boxes override regions, add columns and update derived indices", {
  set.seed(7)
  lon <- seq(0, 350, 10); lat <- seq(-40, 40, 5); years <- 2001:2020
  x <- array(rnorm(36 * 17 * 20), c(36, 17, 20))
  original <- wass2s_sst_indices(x, lon, lat, years)
  explicit <- wass2s_sst_indices(x, lon, lat, years, boxes = .wass2s_sst_boxes())
  expect_equal(explicit, original)
  boxes <- list(n34 = c(west = 200, east = 220, south = -5, north = 5),
                atlantic = c(-60, -20, 0, 20))
  custom <- wass2s_sst_indices(x, lon, lat, years, boxes = boxes)
  z <- array(scale(t(matrix(x, nrow = 36 * 17))), c(20, 36, 17))
  expected <- apply(z[, lon >= 200 & lon <= 220, lat >= -5 & lat <= 5], 1, mean)
  expect_equal(custom$n34, expected)
  expect_false("wvg" %in% names(custom))
  expect_false("dmi" %in% names(custom))
  expect_true("atlantic" %in% names(custom))
  expect_equal(attr(custom, "boxes")$n34, unname(boxes$n34))
  reordered <- boxes
  reordered$n34 <- boxes$n34[c("north", "south", "east", "west")]
  expect_equal(wass2s_sst_indices(x, lon, lat, years, boxes = reordered), custom)
})

test_that("boxes support longitude wrapping and reject ambiguous bounds", {
  lon <- seq(0, 350, 10); lat <- seq(-40, 40, 5)
  set.seed(8); x <- array(rnorm(36 * 17 * 4), c(36, 17, 4))
  make <- function(b) wass2s_sst_indices(x, lon, lat, 2001:2004, boxes = b)
  wrapped <- make(list(test = c(350, 20, -5, 5)))
  conventional <- make(list(test = c(-10, 20, -5, 5)))
  expect_equal(wrapped$test, conventional$test)
  expect_equal(make(list(test = c(0, 360, -5, 5)))$test,
               make(list(test = c(-180, 180, -5, 5)))$test)
  expect_error(make(list(n34 = c(200, 220, 10, -10))), "geographic")
  expect_error(make(list(n34 = c(200, NA, -5, 5))), "finite")
  expect_error(make(list(n34 = c(200, 220, -5))), "four")
  expect_error(make(list(wvg = c(200, 220, -5, 5))), "reserved")
  expect_error(make(list(time = c(200, 220, -5, 5))), "reserved")
  expect_error(make(list(c(200, 220, -5, 5))), "named")
  expect_error(make(list(n34 = c(200, 220, -5, 5), n34 = c(190, 210, -5, 5))), "named")
})

test_that("downloader expands coverage and NetCDF exports effective boxes", {
  boxes <- list(north_atlantic = c(-60, -20, 45, 60))
  args <- list(init_month = 5, forecast_year = 2026, lead_months = 2:4,
               models = c("NASA", "SEAS51c"), dry_run = TRUE, boxes = boxes)
  requests <- do.call(wass2s_download_sst_indices, args)
  expect_true(all(grepl("%2860%29|/60/", requests$url)))
  skip_if_not_installed("ncdf4")
  set.seed(9)
  tab <- wass2s_sst_indices(array(rnorm(36 * 17 * 4), c(36, 17, 4)),
    seq(0, 350, 10), seq(-40, 40, 5), 2001:2004,
    boxes = list(atlantic = c(-60, -20, 0, 20)))
  file <- tempfile(fileext = ".nc")
  on.exit(unlink(file), add = TRUE)
  .wass2s_sst_write(tab, file, 5, 2004, 2:4, "test", "https://example.org", FALSE)
  nc <- ncdf4::nc_open(file)
  expect_equal(ncdf4::ncatt_get(nc, "atlantic", "region_bounds")$value, c(-60, -20, 0, 20))
  expect_equal(ncdf4::ncatt_get(nc, "n34", "region_bounds_order")$value, "west east south north")
  expect_true("atlantic" %in% names(nc$var))
  ncdf4::nc_close(nc)
})
