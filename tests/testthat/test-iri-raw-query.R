test_that("raw NASA requests use canonical IRI averaging syntax", {
  args <- list(variable = "PRCP", models = "NASA", product = "raw",
    init_month = 9, years = 2020, lead_months = 1,
    area = c(north = 1, west = 10, south = 0, east = 11), dry_run = TRUE)
  mean <- do.call(wass2s_download_iri, c(args, list(ensemble_mean = TRUE)))
  expect_true(grepl("/%5BM%5D/average/", mean$url, fixed = TRUE))
  expect_false(grepl("/%5BM/%5Daverage", mean$url, fixed = TRUE))
  members <- do.call(wass2s_download_iri, args)
  expect_false(grepl("average", members$url, fixed = TRUE))
  seasonal <- do.call(wass2s_download_iri, c(args, list(seasonal_mean = TRUE)))
  expect_true(grepl("/%5BL%5D/average/", seasonal$url, fixed = TRUE))
  expect_equal(.wass2s_iri_normalize_averages(mean$url), mean$url)
})

test_that("short names distinguish domains and reuse earlier cache files", {
  skip_if_not_installed("ncdf4")
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  args <- list(variable = "PRCP", models = "NASA", product = "raw",
    init_month = 9, years = 2020, lead_months = 1,
    area = c(north = 1, west = 10, south = 0, east = 11),
    ensemble_mean = TRUE, out_dir = directory)
  plan <- do.call(wass2s_download_iri, c(args, list(dry_run = TRUE)))
  expect_match(basename(plan$file), "^PRCP_NASA_f_2020_i09_L1_[a-f0-9]{8}[.]nc$")
  changed <- args; changed$area["north"] <- 2
  other <- do.call(wass2s_download_iri, c(changed, list(dry_run = TRUE)))
  expect_false(identical(plan$file, other$file))
  old <- attr(plan, "legacy_files")
  nc <- ncdf4::nc_create(old, ncdf4::ncvar_def("prec", "mm/day",
    list(ncdf4::ncdim_def("X", "degrees_east", 10:11)), -9999))
  ncdf4::ncvar_put(nc, "prec", c(1, 2)); ncdf4::nc_close(nc)
  writeLines(plan$url, paste0(old, ".url"))
  result <- do.call(wass2s_download_iri, args)
  expect_true(file.exists(result$file))
  expect_equal(result$units, "mm/day")
  expect_equal(unname(tools::md5sum(result$file)), unname(tools::md5sum(old)))
})

test_that("DNS overrides preserve HTTPS names and reject invalid mappings", {
  resolve <- c("iridl.ldeo.columbia.edu" = "129.236.110.88")
  expect_equal(.wass2s_iri_curl_resolve(resolve), "iridl.ldeo.columbia.edu:443:129.236.110.88")
  expect_error(.wass2s_iri_curl_resolve("129.236.110.88"), "named")
  expect_error(.wass2s_iri_curl_resolve(c(host = "999.1.1.1")), "IPv4")
  args <- list(variable = "PRCP", models = "NASA", product = "raw",
    init_month = 9, years = 2020, lead_months = 1,
    area = c(north = 1, west = 10, south = 0, east = 11), dry_run = TRUE)
  original <- do.call(wass2s_download_iri, args)
  overridden <- do.call(wass2s_download_iri, c(args, list(resolve = resolve)))
  expect_equal(overridden$url, original$url)
  expect_true(startsWith(overridden$url, "https://iridl.ldeo.columbia.edu/"))
})
