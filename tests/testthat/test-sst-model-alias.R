test_that("GEOSS2S resolves to NASA for SST indices", {
  args <- list(init_month = 5, forecast_year = 2026, lead_months = 2:4,
               first_year = 1993, reference_years = 1993:2016, dry_run = TRUE)
  nasa <- do.call(wass2s_download_sst_indices, c(args, list(models = "NASA")))
  alias <- do.call(wass2s_download_sst_indices, c(args, list(models = "GEOSS2S")))
  expect_equal(alias$url, nasa$url)
  expect_true(all(grepl("GEOSS2S", basename(alias$cache_file))))
  expect_true(all(alias$model == "GEOSS2S"))
  expect_error(do.call(wass2s_download_sst_indices,
    c(args, list(models = c("NASA", "GEOSS2S")))), "duplicate")
})

test_that("catalogue aliases are resolved and unsupported names are explicit", {
  args <- list(init_month = 5, forecast_year = 2026, lead_months = 2:4,
               first_year = 1993, reference_years = 1993:2016, dry_run = TRUE)
  plan <- do.call(wass2s_download_sst_indices,
    c(args, list(models = c("CanSIPSIC4", "SPEAR", "GEOSS2S"))))
  expect_equal(unique(plan$model), c("CanSIPSIC4", "SPEAR", "GEOSS2S"))
  expect_error(do.call(wass2s_download_sst_indices,
    c(args, list(models = c("CESM1", "SEAS51c")))), "CESM1")
  expect_error(do.call(wass2s_download_sst_indices,
    c(args, list(models = c("GEOSS2S", "NASA")))), "duplicate identifiers: NASA")
})
