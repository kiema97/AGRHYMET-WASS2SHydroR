test_that("general IRI entry point delegates SST and PRCP consistently", {
  area <- c(north = 5, west = 50, south = -5, east = 55)
  args <- list(models = "NASA", init_month = 9, years = 2020,
               lead_months = 1:3, area = area, out_dir = "example", dry_run = TRUE)
  for (variable in c("SST", "PRCP")) {
    general <- do.call(wass2s_download_iri, c(list(variable = variable), args))
    legacy <- do.call(if (variable == "SST") wass2s_download_sst else wass2s_download_prcp, args)
    expect_equal(general, legacy)
    expect_equal(general$variable, if (variable == "SST") "sst" else "prec")
  }
  custom <- lapply(.wass2s_sst_sources()["NASA"], function(urls)
    gsub("/.sst/", "/.temp/", urls, fixed = TRUE))
  plan <- do.call(wass2s_download_iri, c(list(variable = "TEMP", sources = custom), args))
  expect_equal(plan$variable, "temp")
  expect_true(startsWith(basename(plan$file), "TEMP_"))
  expect_error(do.call(wass2s_download_iri, c(list(variable = "TEMP"), args)), "sources")
  expect_error(do.call(wass2s_download_iri, c(list(variable = "../bad"), args)), "identifier")
})
