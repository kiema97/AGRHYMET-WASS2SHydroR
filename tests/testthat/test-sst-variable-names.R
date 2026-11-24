test_that("regridded SST files are read and reused without expecting sst", {
  skip_if_not_installed("ncdf4")
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  path <- file.path(directory, "regridded.nc")
  dims <- list(ncdf4::ncdim_def("X", "degrees_east", c(190, 200)),
               ncdf4::ncdim_def("Y", "degrees_north", c(0, 5)),
               ncdf4::ncdim_def("S", "months since 1960-01-01", c(724, 736)))
  nc <- ncdf4::nc_create(path, ncdf4::ncvar_def("sst_regridded", "K", dims, -9999))
  values <- array(280:287, c(2, 2, 2))
  ncdf4::ncvar_put(nc, "sst_regridded", values); ncdf4::nc_close(nc)
  writeLines("https://example.org/.sst_regridded/data.nc", paste0(path, ".url"))
  .wass2s_sst_fetch("https://example.org/.sst_regridded/data.nc", path, FALSE,
                     variable = "sst_regridded")
  read <- .wass2s_sst_read(path)
  expect_equal(read$sst, values)
  expect_equal(read$year, c(2020, 2021))
  expect_equal(read$month, c(5, 5))
})
