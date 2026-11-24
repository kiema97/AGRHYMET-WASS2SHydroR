test_that("precipitation requests preserve dates, domains and members", {
  folder <- tempfile()
  area <- c(north = 20, west = -20, south = 0, east = 40)
  plan <- wass2s_download_prcp("NASA", 9, c(2016, 2020), 1:3, area,
                               out_dir = folder, dry_run = TRUE)
  expect_false(dir.exists(folder))
  expect_equal(plan$phase, c("historical", "forecast"))
  expect_true(all(grepl("/.prec/", plan$url, fixed = TRUE)))
  expect_false(any(grepl("average|[{}]|[.]sst", plan$url)))
  expect_true(all(grepl("X/%2820W%29/%2840E%29", plan$url, fixed = TRUE)))
  expect_true(all(startsWith(basename(plan$file), "PRCP_")))
  expect_true(all(is.na(plan$units)))
  mean_plan <- wass2s_download_prcp("CCSM4", 9, 2020, 1:3, area,
                                    ensemble_mean = TRUE, seasonal_mean = TRUE,
                                    dry_run = TRUE)
  expect_true(grepl("/%5BM%5D/average", mean_plan$url, fixed = TRUE))
  expect_true(grepl("/%5BL%5D/average", mean_plan$url, fixed = TRUE))
  expect_error(wass2s_download_prcp("unknown", 9, 2020, 1, area), "Supported")
  expect_error(wass2s_download_prcp("NASA", 9, 2020, c(1, 3), area), "consecutive")
  expect_error(wass2s_download_prcp("NASA", 9, 2020, 1, area, dry_run = NA), "dry_run")
})

test_that("precipitation cache preserves field values, members and source units", {
  skip_if_not_installed("ncdf4")
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  area <- c(north = 1, west = 10, south = 0, east = 11)
  plan <- wass2s_download_prcp("NASA", 9, 2020, 1, area,
                               out_dir = folder, dry_run = TRUE)
  dimensions <- list(ncdf4::ncdim_def("X", "degrees_east", 10:11),
                      ncdf4::ncdim_def("Y", "degrees_north", 0:1),
                      ncdf4::ncdim_def("M", "1", 1:2))
  nc <- ncdf4::nc_create(plan$file, ncdf4::ncvar_def("prec", "mm/day", dimensions, -9999))
  values <- array(seq_len(8), c(2, 2, 2))
  ncdf4::ncvar_put(nc, "prec", values)
  ncdf4::nc_close(nc)
  writeLines(plan$url, paste0(plan$file, ".url"))
  result <- wass2s_download_prcp("NASA", 9, 2020, 1, area, out_dir = folder)
  expect_equal(result$units, "mm/day")
  nc <- ncdf4::nc_open(result$file)
  expect_equal(ncdf4::ncvar_get(nc, "prec"), values)
  expect_equal(nc$dim$M$len, 2L)
  ncdf4::nc_close(nc)
})
