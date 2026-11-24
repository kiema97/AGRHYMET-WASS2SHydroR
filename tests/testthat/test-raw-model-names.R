test_that("raw PRCP covers operational model names without SST or seasonal operators", {
  models <- c("CFSv2", "CanSIPSIC4", "GEOSS2S", "DWD", "SEAS51c", "SPEAR", "ECMWF", "CCSM4", "METEOFRANCE9")
  plan <- wass2s_download_iri("PRCP", models, 5, c(1993, 2016, 2026), 2:4,
    c(north=25, west=-20, south=0, east=20), dry_run=TRUE)
  expect_identical(unique(plan$model), models)
  expect_true(all(plan$variable %in% c("prec", "prcp")))
  expect_false(any(grepl("average|/mul|[.]sst", plan$url)))
  expect_true(all(vapply(seq_len(nrow(plan)), function(i)
    grepl(paste0("PRCP_", plan$model[i], "_"), basename(plan$file[i]), fixed=TRUE), logical(1))))
  expect_true(all(models %in% plan$model[plan$phase == "forecast"]))
  expect_false(any(grepl("appended", plan$url[plan$model == "SEAS51c"])))
})

test_that("raw alias reuses a canonical named cache without downloading", {
  skip_if_not_installed("ncdf4")
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  args <- list(variable="PRCP", models="NASA", init_month=5, years=2026,
    lead_months=2:4, area=c(north=1,west=10,south=0,east=11), out_dir=folder)
  plan <- do.call(wass2s_download_iri, c(args,list(dry_run=TRUE)))
  d <- ncdf4::ncdim_def("X","degrees_east",10:11)
  nc <- ncdf4::nc_create(plan$file, ncdf4::ncvar_def("prec","mm/day",list(d),-9999))
  ncdf4::ncvar_put(nc,"prec",c(1,2));ncdf4::nc_close(nc)
  writeLines(plan$url,paste0(plan$file,".url"))
  testthat::local_mocked_bindings(download.file=function(...) stop("Unexpected network"),.package="utils")
  args$models <- "GEOSS2S"
  result <- do.call(wass2s_download_iri,args)
  expect_equal(result$status,"success")
  expect_equal(result$model,"GEOSS2S")
  expect_true(grepl("PRCP_GEOSS2S_",basename(result$file),fixed=TRUE))
})
