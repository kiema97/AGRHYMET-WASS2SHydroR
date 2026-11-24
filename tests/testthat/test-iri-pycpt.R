test_that("bundled PyCPT catalogue is discoverable and variable-filtered", {
  all <- wass2s_download_iri(list_available = TRUE)
  expect_equal(nrow(all), 404L)
  expect_equal(sum(all$product == "hindcast"), 186L)
  expect_equal(sum(all$product == "observations"), 32L)
  rain <- wass2s_download_iri(variable = "prcp", product = "hindcast", list_available = TRUE)
  expect_true(all(rain$variable == "PRCP"))
  expect_true("SEAS51.PRCP" %in% rain$dataset)
})

test_that("catalogue seasons, pressure and precipitation conversions are explicit", {
  args <- list(variable = "PRCP", models = "SEAS51", init_month = 9,
    years = 1993:2016, area = c(north = 20, west = -20, south = 0, east = 40),
    product = "hindcast", target = "Oct-Dec", dry_run = TRUE)
  plan <- do.call(wass2s_download_iri, args)
  expect_equal(plan$target, "Oct-Dec")
  expect_true(grepl("/L/1.5/3.5/", plan$url, fixed = TRUE))
  expect_true(grepl("/92/", plan$url, fixed = TRUE))
  expect_true(grepl("/.prcp/", plan$url, fixed = TRUE))
  expect_false(grepl("[{}]", plan$url))
  expect_true(endsWith(plan$url, "data.nc"))
  expect_error(do.call(wass2s_download_iri, c(args, list(seasonal_mean = FALSE))), "seasonal")
  args$variable <- "GPH"
  expect_error(do.call(wass2s_download_iri, args), "pressure")
  pressure <- do.call(wass2s_download_iri, c(args, list(pressure = 850)))
  expect_true(grepl("/850/", pressure$url, fixed = TRUE))
  args$variable <- "TMAX"; args$models <- "CanCM4i"
  expect_error(do.call(wass2s_download_iri, args), "blocked")
})

test_that("initialization dates and cross-year observations are consistent", {
  area <- c(north = 20, west = -20, south = 0, east = 40)
  forecast <- wass2s_download_iri("PRCP", "GEOSS2S", fdate = "2026-09-01",
    area = area, product = "forecast", target = "Oct-Dec", dry_run = TRUE)
  expect_equal(forecast$first_year, 2026)
  obs <- wass2s_download_iri("PRCP", "UCSB", init_month = 11, years = 2021,
    area = area, product = "observations", target = "Dec-Feb",
    year_basis = "target", dry_run = TRUE)
  expect_equal(obs$first_year, 2020)
  expect_true(grepl("Jan%202020", obs$url, fixed = TRUE))
  expect_true(grepl("Dec%202021", obs$url, fixed = TRUE))
  expect_equal(.wass2s_iri_target("Dec-Feb", 11, NULL)$days, 90.25)
  expect_equal(.wass2s_iri_target("Oct-Nov", 9, NULL)$center, "Oct")
  expect_error(wass2s_download_iri("PRCP", "UCSB", init_month = 11, years = 2021,
    lead_months = 0:2, area = area, product = "observations", target = "Dec-Feb",
    dry_run = TRUE), "disagree")
})

test_that("PyCPT downloads reuse only matching, valid single-variable files", {
  skip_if_not_installed("ncdf4")
  skip_if_not_installed("curl")
  dir <- tempfile(); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  args <- list(variable = "PRCP", models = "GEOSS2S", init_month = 9, years = 2020,
    area = c(north = 1, west = 10, south = 0, east = 11),
    product = "hindcast", target = "Oct-Dec", out_dir = dir)
  request <- do.call(wass2s_download_iri, c(args, list(dry_run = TRUE)))
  d <- ncdf4::ncdim_def("T", "months since 1960-01-01", 728)
  nc <- ncdf4::nc_create(request$file, ncdf4::ncvar_def("prec", "mm", list(d), -9999))
  ncdf4::ncvar_put(nc, "prec", 123)
  ncdf4::nc_close(nc)
  writeLines(request$url, paste0(request$file, ".url"))
  result <- do.call(wass2s_download_iri, args)
  expect_equal(result$units, "mm")
  expect_equal(result$variable, "prec")
  expect_equal(result$file, request$file)
  changed <- args; changed$ensemble_mean <- TRUE
  other <- do.call(wass2s_download_iri, c(changed, list(dry_run = TRUE)))
  expect_false(identical(other$file, request$file))
})

