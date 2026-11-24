test_that("force_download reuses cached sources and supports the refresh alias", {
  skip_if_not_installed("ncdf4")
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(variable = "PRCP", models = "NASA", init_month = 5, years = 2026,
    lead_months = 2:4, area = c(north = 1, west = 10, south = 0, east = 11), out_dir = folder)
  request <- do.call(wass2s_download_iri, c(args, list(dry_run = TRUE)))
  d <- ncdf4::ncdim_def("X", "degrees_east", 10:11)
  nc <- ncdf4::nc_create(request$file, ncdf4::ncvar_def("prec", "mm/day", list(d), -9999))
  ncdf4::ncvar_put(nc, "prec", c(1, 2)); ncdf4::nc_close(nc)
  writeLines(request$url, paste0(request$file, ".url"))
  attempts <- 0L
  testthat::local_mocked_bindings(download.file = function(...) {
    attempts <<- attempts + 1L
    stop("simulated forced download")
  }, .package = "utils")
  result <- do.call(wass2s_download_iri, c(args, list(force_download = FALSE)))
  expect_equal(result$status, "success")
  expect_equal(attempts, 0L)
  expect_warning(do.call(wass2s_download_iri, c(args, list(force_download = TRUE))), "forced download")
  expect_equal(attempts, 1L)
  expect_warning(do.call(wass2s_download_iri, c(args, list(refresh = TRUE))), "forced download")
  expect_equal(attempts, 2L)
  expect_error(do.call(wass2s_download_iri,
    c(args, list(refresh = TRUE, force_download = FALSE))), "must agree")
})

test_that("existing compatible index outputs are returned without source downloads", {
  skip_if_not_installed("ncdf4")
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(init_month = 5, forecast_year = 2026, models = "NASA", lead_months = 2:4,
    first_year = 1993, reference_years = 1993:2016, out_dir = folder)
  requests <- do.call(wass2s_download_sst_indices, c(args, list(dry_run = TRUE)))
  set.seed(12)
  tab <- wass2s_sst_indices(array(rnorm(36 * 17 * 34), c(36, 17, 34)),
    seq(0, 350, 10), seq(-40, 40, 5), 1993:2026, reference_years = 1993:2016)
  file <- file.path(folder, "sstJASWPGNASA.nc")
  .wass2s_sst_write(tab, file, 5, 2026, 2:4, "NASA", requests$url, FALSE, first_year = 1993)
  checksum <- tools::md5sum(file)
  testthat::local_mocked_bindings(.wass2s_sst_fetch = function(...) stop("Unexpected network call"),
                                  .package = "WASS2SHydroR")
  result <- do.call(wass2s_download_sst_indices, c(args, list(force_download = FALSE)))
  expect_equal(result$report$status, "reused")
  expect_equal(result$indices$n34, tab$n34)
  expect_equal(tools::md5sum(file), checksum)
  expect_equal(unname(result$files), file)
  alias_args <- args
  alias_args$models <- "GEOSS2S"
  alias <- do.call(wass2s_download_sst_indices, alias_args)
  expect_equal(alias$report$status, "reused")
  expect_true(all(alias$indices$model == "GEOSS2S"))
  expect_equal(basename(unname(alias$files)), "sstJASWPGGEOSS2S.nc")
  nc <- ncdf4::nc_open(alias$files[[1]])
  expect_equal(ncdf4::ncatt_get(nc, 0, "model")$value, "GEOSS2S")
  ncdf4::nc_close(nc)

  expect_warning(changed <- do.call(wass2s_download_sst_indices,
    c(args, list(boxes = list(n34 = c(190, 230, -5, 5))))), "bounds for n34")
  expect_equal(changed$report$status, "failed")
  expect_length(changed$files, 0L)
  expect_warning(do.call(wass2s_download_sst_indices,
    c(args, list(force_download = TRUE))), "requires overwrite")
})
