test_that("raw downloads continue after one model fails and support strict mode", {
  skip_if_not_installed("ncdf4")
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(variable = "PRCP", models = c("NASA", "CCSM4"), init_month = 5,
    years = 2026, lead_months = 2:4, area = c(north = 1, west = 10, south = 0, east = 11),
    out_dir = folder)
  plan <- do.call(wass2s_download_iri, c(args, list(dry_run = TRUE)))
  i <- which(plan$model == "CCSM4")
  d <- ncdf4::ncdim_def("X", "degrees_east", 10:11)
  nc <- ncdf4::nc_create(plan$file[i], ncdf4::ncvar_def("prec", "mm/day", list(d), -9999))
  ncdf4::ncvar_put(nc, "prec", c(1, 2)); ncdf4::nc_close(nc)
  writeLines(plan$url[i], paste0(plan$file[i], ".url"))
  original <- .wass2s_sst_fetch
  testthat::local_mocked_bindings(.wass2s_sst_fetch = function(url, ...) {
    if (grepl("NASA-GEOSS2S", url, fixed = TRUE)) stop("simulated network failure")
    original(url, ...)
  }, .package = "WASS2SHydroR")
  expect_warning(result <- do.call(wass2s_download_iri, args), "simulated network")
  expect_equal(result$status, c("failed", "success"))
  expect_match(result$error[1], "simulated network")
  expect_equal(result$units[2], "mm/day")
  expect_error(do.call(wass2s_download_iri, c(args, list(on_error = "stop"))), "simulated network")
})

test_that("seasonal downloads continue to the next model after HTTP failures", {
  skip_if_not_installed("ncdf4"); skip_if_not_installed("curl")
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(variable = "PRCP", models = c("GEOSS2S", "CCSM4"), init_month = 5,
    years = 2026, target = "Jul-Sep", product = "forecast",
    area = c(north = 1, west = 10, south = 0, east = 11), out_dir = folder)
  plan <- do.call(wass2s_download_iri, c(args, list(dry_run = TRUE)))
  i <- which(plan$model == "CCSM4")
  d <- ncdf4::ncdim_def("X", "degrees_east", 10:11)
  nc <- ncdf4::nc_create(plan$file[i], ncdf4::ncvar_def("prec", "mm", list(d), -9999))
  ncdf4::ncvar_put(nc, "prec", c(10, 20)); ncdf4::nc_close(nc)
  writeLines(plan$url[i], paste0(plan$file[i], ".url"))
  original <- .wass2s_iri_catalog_fetch
  testthat::local_mocked_bindings(.wass2s_iri_catalog_fetch = function(url, ...) {
    if (grepl("NASA-GEOSS2S", url, fixed = TRUE)) stop("simulated HTTP 404")
    original(url, ...)
  }, .package = "WASS2SHydroR")
  expect_warning(result <- do.call(wass2s_download_iri, args), "simulated HTTP")
  expect_equal(result$status, c("failed", "success"))
  expect_equal(result$units[2], "mm")
  expect_error(do.call(wass2s_download_iri, c(args, list(on_error = "stop"))), "simulated HTTP")
})

test_that("SST indices retain successful models, report failures and handle all-failed runs", {
  skip_if_not_installed("ncdf4")
  folder <- tempfile(); dir.create(file.path(folder, "cache"), recursive = TRUE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(init_month = 5, forecast_year = 2026, lead_months = 2:4,
    models = c("NASA", "CCSM4"), first_year = 1993, reference_years = 1993:2016,
    out_dir = folder, overwrite = TRUE)
  plan <- do.call(wass2s_download_sst_indices, c(args, list(dry_run = TRUE)))
  rows <- plan[plan$model == "CCSM4", ]
  for (i in 1:2) {
    years <- if (i == 1) 1993:2025 else 2026
    dims <- list(ncdf4::ncdim_def("X", "degrees_east", seq(0, 350, 10)),
      ncdf4::ncdim_def("Y", "degrees_north", seq(-40, 40, 5)),
      ncdf4::ncdim_def("S", "months since 1960-01-01", (years - 1960) * 12 + 4))
    nc <- ncdf4::nc_create(rows$cache_file[i], ncdf4::ncvar_def("sst", "K", dims, -9999))
    set.seed(i)
    ncdf4::ncvar_put(nc, "sst", array(rnorm(36 * 17 * length(years)), c(36, 17, length(years))))
    ncdf4::nc_close(nc)
    writeLines(rows$url[i], paste0(rows$cache_file[i], ".url"))
  }
  original <- .wass2s_sst_fetch
  testthat::local_mocked_bindings(.wass2s_sst_fetch = function(url, ...) {
    if (grepl("NASA-GEOSS2S", url, fixed = TRUE)) stop("simulated missing SST variable")
    original(url, ...)
  }, .package = "WASS2SHydroR")
  expect_warning(result <- do.call(wass2s_download_sst_indices, args), "Skipping SST indices")
  expect_equal(result$report$status, c("failed", "success"))
  expect_equal(unique(result$indices$model), "CCSM4")
  expect_equal(names(result$files), "CCSM4")
  expect_true(file.exists(result$files))
  args$models <- "NASA"
  expect_warning(empty <- do.call(wass2s_download_sst_indices, args), "Skipping SST indices")
  expect_equal(nrow(empty$indices), 0L)
  expect_length(empty$files, 0L)
  expect_equal(empty$report$status, "failed")
  expect_error(do.call(wass2s_download_sst_indices, c(args, list(on_error = "stop"))), "simulated missing")
  args$models <- "CCSM4"
  nc <- ncdf4::nc_open(rows$cache_file[1], write = TRUE)
  ncdf4::ncvar_put(nc, "sst", array(280, c(36, 17, 33)))
  ncdf4::nc_close(nc)
  expect_warning(invalid <- do.call(wass2s_download_sst_indices, args), "All forecast SST indices are missing")
  expect_equal(invalid$report$status, "failed")
  expect_length(invalid$files, 0L)
})
