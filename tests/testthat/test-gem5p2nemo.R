test_that("GEM5p2NEMO clones PRCP and SST templates at the IC4 path", {
  catalog <- .wass2s_iri_pycpt_sources()
  for (phase in c("hindcasts", "forecasts")) for (variable in c("PRCP", "SST")) {
    expected <- sub("/.CanSIPS-IC3/.GEM5-NEMO/", "/.CanSIPS-IC4/.GEM5.2-NEMO/",
      catalog[[phase]][[paste0("GEM5NEMO.", variable)]], fixed=TRUE)
    expect_identical(catalog[[phase]][[paste0("GEM5p2NEMO.", variable)]], expected)
    product <- if (phase == "hindcasts") "hindcast" else "forecast"
    listed <- wass2s_download_iri(variable=variable, product=product, list_available=TRUE)
    expect_true("GEM5p2NEMO" %in% listed$model)
  }
  for (variable in c("PRCP", "SST")) {
    plan <- wass2s_download_iri(variable=variable,models="GEM5p2NEMO",init_month=5,
      years=c(1993,2026),lead_months=2:4,area=c(north=1,west=10,south=0,east=11),dry_run=TRUE)
    expect_equal(plan$phase,c("historical","forecast"))
    expect_true(all(grepl("/.CanSIPS-IC4/.GEM5.2-NEMO/",plan$url,fixed=TRUE)))
    expect_true(all(grepl("GEM5p2NEMO",basename(plan$file),fixed=TRUE)))
    expect_false(any(grepl("average|/mul",plan$url)))
  }
  indices <- wass2s_download_sst_indices(5,2026,2:4,models="GEM5p2NEMO",first_year=1993,dry_run=TRUE)
  expect_equal(indices$model,rep("GEM5p2NEMO",2))
  expect_true(all(grepl("/.CanSIPS-IC4/.GEM5.2-NEMO/",indices$url,fixed=TRUE)))
})
