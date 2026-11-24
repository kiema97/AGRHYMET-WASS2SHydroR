test_that("regional indices match an independent cell-wise calculation", {
  set.seed(42)
  lon <- seq(0, 350, 10); lat <- seq(-40, 40, 5); years <- 2001:2020
  x <- array(rnorm(length(lon) * length(lat) * length(years)),
             c(length(lon), length(lat), length(years)))
  x[1, 1, ] <- 7 # A constant cell must not create infinite indices.
  x[7, 8, 2] <- NA
  out <- wass2s_sst_indices(x, lon, lat, years, 2001:2015)
  z <- x
  for (i in seq_along(lon)) for (j in seq_along(lat)) {
    v <- x[i, j, 1:15]
    z[i, j, ] <- (x[i, j, ] - mean(v, na.rm = TRUE)) / stats::sd(v, na.rm = TRUE)
  }
  expected <- apply(z[lon >= 190 & lon <= 240, lat >= -5 & lat <= 5, , drop = FALSE],
                    3, mean, na.rm = TRUE)
  expect_equal(out$n34, expected)
  expect_false("wvg" %in% names(out))
  expect_false("dmi" %in% names(out))
  expect_equal(wass2s_sst_indices(x, ifelse(lon > 180, lon - 360, lon), lat,
                                 years, 2001:2015), out)
  x[, , 20] <- x[, , 20] + 1000
  changed <- wass2s_sst_indices(x, lon, lat, years, 2001:2015)
  expect_equal(changed[1:19, ], out[1:19, ])
  expect_error(wass2s_sst_indices(x, lon, lat, years, c(1990, 1991)), "reference")
  expect_error(wass2s_sst_indices(x, lon, lat, rep(2001, 20)), "unique")
  expect_error(wass2s_sst_indices(x[1:3, , , drop = FALSE], lon[1:3], lat, years), "domain")
})

test_that("dry run builds original IRI queries without creating directories", {
  dest <- tempfile()
  r <- wass2s_download_sst_indices(9, 2026, 1:3, models = "CanSIP",
                                   out_dir = dest, dry_run = TRUE)
  expect_false(dir.exists(dest))
  expect_equal(nrow(r), 2L)
  expect_true(all(grepl("^https://.*data[.]nc$", r$url)))
  expect_true(all(grepl("%201%20Sep%20", r$url, fixed = TRUE)))
  expect_true(all(grepl("L/%281.5%29/%283.5%29", r$url, fixed = TRUE)))
  all_models <- names(.wass2s_sst_sources())
  all <- wass2s_download_sst_indices(9, 2026, 1:3, models = all_models, dry_run = TRUE)
  expect_equal(nrow(all), 28L)
  expect_false(any(grepl("[{}]", all$url)))
  expect_error(wass2s_download_sst_indices(13, 2026, dry_run = TRUE), "init_month")
  expect_error(wass2s_download_sst_indices(9, 2026, c(1, 3), dry_run = TRUE), "consecutive")
  expect_error(wass2s_download_sst_indices(9, 2026, models = "bad", dry_run = TRUE), "model")
})

test_that("calendar decoding preserves initialization year", {
  expect_equal(.wass2s_sst_yearmonth(c(0.5, 12.5), "months since 1960-09-01", "360_day"),
               data.frame(year = c(1960, 1961), month = c(9, 9)))
  expect_equal(.wass2s_sst_yearmonth(c(0, 360), "days since 2000-09-01", "360_day"),
               data.frame(year = c(2000, 2001), month = c(9L, 9L)))
  expect_equal(.wass2s_sst_yearmonth(c(0, 365), "days since 2000-09-01", "noleap")$year,
               c(2000, 2001))
  expect_error(.wass2s_sst_yearmonth(0, "unknown", "standard"), "units")
})

test_that("NetCDF reader handles axis order and writer round-trips time", {
  skip_if_not_installed("ncdf4")
  f <- tempfile(fileext = ".nc"); output <- tempfile(fileext = ".nc")
  on.exit(unlink(c(f, output)))
  lon <- seq(0, 350, 10); lat <- seq(-40, 40, 5); years <- 2001:2020
  dd <- list(ncdf4::ncdim_def("S", "months since 1960-01-01", (years - 1960) * 12 + 8),
             ncdf4::ncdim_def("Y", "degrees_north", lat),
             ncdf4::ncdim_def("X", "degrees_east", lon))
  nc <- ncdf4::nc_create(f, list(ncdf4::ncvar_def("sst", "C", dd, -9999, prec = "double")))
  set.seed(20)
  x <- array(rnorm(36 * 17 * 20), c(36, 17, 20))
  ncdf4::ncvar_put(nc, "sst", aperm(x, c(3, 2, 1))); ncdf4::nc_close(nc)
  read <- .wass2s_sst_read(f)
  expect_equal(read$sst, x)
  expect_equal(read$year, years)
  tab <- wass2s_sst_indices(read$sst, read$lon, read$lat, read$year)
  .wass2s_sst_write(tab, output, 9, 2020, 1:3, "test", "https://example.org", FALSE)
  nc <- ncdf4::nc_open(output)
  expect_equal(as.numeric(ncdf4::ncvar_get(nc, "atl3")), tab$atl3)
  expect_equal(.wass2s_sst_yearmonth(nc$dim$time$vals, nc$dim$time$units, "360_day")$year, years)
  expect_equal(ncdf4::ncatt_get(nc, 0, "reference_years")$value, years)
  ncdf4::nc_close(nc)
  expect_error(.wass2s_sst_write(tab, output, 9, 2020, 1:3, "test", "url", FALSE), "exists")
})

test_that("complete workflow runs offline from validated cached SST archives", {
  skip_if_not_installed("ncdf4")
  dest <- tempfile()
  dir.create(file.path(dest, "cache"), recursive = TRUE)
  on.exit(unlink(dest, recursive = TRUE))
  req <- wass2s_download_sst_indices(9, 2026, models = "CanSIP", out_dir = dest, dry_run = TRUE)
  lon <- seq(0, 350, 10); lat <- seq(-40, 40, 5)
  yy <- list(1993:2016, 2025:2026)
  for (j in 1:2) {
    dims <- list(ncdf4::ncdim_def("X", "degrees_east", lon),
                 ncdf4::ncdim_def("Y", "degrees_north", lat),
                 ncdf4::ncdim_def("S", "months since 1960-01-01", (yy[[j]] - 1960) * 12 + 8))
    nc <- ncdf4::nc_create(req$cache_file[j], list(ncdf4::ncvar_def("sst", "C", dims, -9999)))
    set.seed(j)
    ncdf4::ncvar_put(nc, "sst", array(rnorm(36 * 17 * length(yy[[j]])), c(36, 17, length(yy[[j]]))))
    ncdf4::nc_close(nc)
    writeLines(req$url[j], paste0(req$cache_file[j], ".url"))
  }
  expect_warning(result <- wass2s_download_sst_indices(9, 2026, models = "CanSIP",
                   out_dir = dest, first_year = 1993, reference_years = 1993:2016), "Unavailable")
  expect_equal(result$indices$year, c(1993:2016, 2025:2026))
  expect_true(all(result$indices$model == "CanSIP"))
  expect_true(file.exists(result$files))
  reused <- wass2s_download_sst_indices(9, 2026, models = "CanSIP", out_dir = dest,
                 first_year = 1993, reference_years = 1993:2016, on_error = "stop")
  expect_equal(reused$report$status, "reused")
  expect_equal(reused$indices, result$indices)
  expect_warning(expect_error(wass2s_download_sst_indices(9, 2026, models = "CanSIP",
                 out_dir = dest, first_year = 1993, reference_years = 1993:2020,
                 overwrite = TRUE, on_error = "stop"), "reference"), "Unavailable")
})
