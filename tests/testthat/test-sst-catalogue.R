test_that("all paired SST catalogue models can prepare index requests", {
  catalog <- .wass2s_iri_pycpt_sources()
  models <- sub("[.]SST$", "", intersect(
    grep("[.]SST$", names(catalog$hindcasts), value = TRUE),
    grep("[.]SST$", names(catalog$forecasts), value = TRUE)))
  requests <- wass2s_download_sst_indices(5, 2026, 2:4, models = models,
    first_year = 1993, reference_years = 1993:2016, dry_run = TRUE)
  expect_equal(nrow(requests), 2L * length(models))
  expect_true(all(c("SEAS51c", "SPEARb", "GLOSEA6", "METEOFRANCE9") %in% requests$model))
  expect_false(any(grepl("[{}]", requests$url)))
  expect_true(all(grepl("^https://", requests$url)))
  all <- wass2s_download_sst_indices(5, 2026, 2:4, models = "all", dry_run = TRUE)
  expect_true(all(.wass2s_iri_model_identity(unique(requests$model)) %in% all$model))
})

test_that("catalogue index calculation handles retained members and local caches", {
  skip_if_not_installed("ncdf4")
  skip_if_not_installed("curl")
  folder <- tempfile()
  dir.create(file.path(folder, "cache"), recursive = TRUE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(init_month = 5, forecast_year = 2026, lead_months = 2:4,
    models = "SEAS51c", first_year = 1993, reference_years = 1993:2016, out_dir = folder)
  requests <- do.call(wass2s_download_sst_indices, c(args, list(dry_run = TRUE)))
  lon <- seq(0, 350, 10); lat <- seq(-40, 40, 5)
  for (i in 1:2) {
    years <- if (i == 1) 1993:2016 else 2026
    dims <- list(ncdf4::ncdim_def("X", "degrees_east", lon),
      ncdf4::ncdim_def("Y", "degrees_north", lat),
      ncdf4::ncdim_def("M", "1", 1:2),
      ncdf4::ncdim_def("S", "months since 1960-01-01", (years - 1960) * 12 + 4))
    nc <- ncdf4::nc_create(requests$cache_file[i], ncdf4::ncvar_def("sst", "K", dims, -9999, prec = "double"))
    set.seed(i)
    x <- array(rnorm(36 * 17 * 2 * length(years)), c(36, 17, 2, length(years)))
    ncdf4::ncvar_put(nc, "sst", x); ncdf4::nc_close(nc)
    writeLines(requests$url[i], paste0(requests$cache_file[i], ".url"))
    read <- .wass2s_sst_read(requests$cache_file[i], average_extra = TRUE)
    expect_equal(read$sst, apply(x, c(1, 2, 4), mean))
  }
  expect_warning(result <- do.call(wass2s_download_sst_indices, args), "Unavailable")
  expect_equal(result$indices$year, c(1993:2016, 2026))
  expect_true(all(is.finite(result$indices$n34)))
  expect_true(file.exists(result$files))
})
