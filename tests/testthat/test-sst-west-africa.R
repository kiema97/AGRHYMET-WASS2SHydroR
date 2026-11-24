test_that("West African defaults match supplied domains and meridian selection", {
  boxes <- list(n34=c(190,240,-5,5),ni4=c(160,210,-5,5),atl3=c(340,360,-3,3),
    ngg=c(352,2,3,6),tna=c(302.5,345,5.5,23.5),tsa=c(330,10,-20,0),
    med=c(355,35,30,45),tio=c(50,110,-10,10))
  expect_identical(.wass2s_sst_boxes(), boxes)
  lon <- seq(0,359); lat <- seq(-20,45); years <- 2001:2004
  set.seed(72); x <- array(rnorm(length(lon)*length(lat)*4),c(length(lon),length(lat),4))
  # Simulate missing land cells within Mediterranean and Gulf domains.
  x[lon==0,lat>=3,] <- NA_real_
  out <- wass2s_sst_indices(x,lon,lat,years,2001:2003)
  expect_identical(names(out),c("year",names(boxes)))
  z <- x
  for (i in seq_along(lon)) for (j in seq_along(lat)) {
    v <- x[i,j,1:3]; z[i,j,] <- (x[i,j,]-mean(v,na.rm=TRUE))/sd(v,na.rm=TRUE)
  }
  for (nm in c("atl3","ngg","tsa","med")) {
    b <- boxes[[nm]]
    # Independent longitude selections in conventional signed coordinates.
    signed <- ifelse(lon>180,lon-360,lon)
    west <- if (b[1]>180) b[1]-360 else b[1]
    east <- if (b[2]>180) b[2]-360 else b[2]
    expected <- apply(z[signed>=west & signed<=east,lat>=b[3] & lat<=b[4],,drop=FALSE],3,mean,na.rm=TRUE)
    expect_equal(out[[nm]],expected)
  }
  expect_equal(wass2s_sst_indices(x,ifelse(lon>180,lon-360,lon),lat,years,2001:2003),out)
  requests <- wass2s_download_sst_indices(5,2026,models=c("NASA","SEAS51c"),dry_run=TRUE)
  expect_true(all(grepl("%2845%29|/45/",requests$url)))
})

test_that("legacy derived indices require their component boxes", {
  set.seed(8);x <- array(rnorm(36*17*4),c(36,17,4))
  boxes <- list(wnp=c(160,210,20,35),wep=c(120,160,-15,20),wsp=c(155,210,-30,-15),
    iodw=c(50,70,-10,10),iode=c(90,110,-10,0))
  out <- wass2s_sst_indices(x,seq(0,350,10),seq(-40,40,5),2001:2004,boxes=boxes)
  expect_equal(out$wvg,out$n34-(out$wnp+out$wep+out$wsp)/3)
  expect_equal(out$dmi,out$iodw-out$iode)
})
test_that("West African NetCDF metadata and cache exclude legacy regional outputs", {
  skip_if_not_installed("ncdf4")
  set.seed(9); x <- array(rnorm(36*18*4),c(36,18,4))
  boxes <- .wass2s_sst_boxes()
  tab <- wass2s_sst_indices(x,seq(0,350,10),seq(-40,45,5),2001:2004)
  folder <- tempfile();dir.create(folder)
  on.exit(unlink(folder,recursive=TRUE),add=TRUE)
  path <- file.path(folder,"indices.nc")
  .wass2s_sst_write(tab,path,5,2004,2:4,"test","https://example.org",FALSE)
  nc <- ncdf4::nc_open(path)
  expect_setequal(names(nc$var),names(boxes))
  expect_equal(ncdf4::ncatt_get(nc,"med","region_bounds")$value,boxes$med)
  expect_false(ncdf4::ncatt_get(nc,0,"dmi_definition")$hasatt)
  ncdf4::nc_close(nc)
  cached <- .wass2s_sst_read_indices(path,"test",5,2004,2001,2:4,NULL,boxes,"https://example.org")
  expect_equal(cached$atl3,tab$atl3)
  legacy <- list(wnp=c(160,210,20,35),wep=c(120,160,-15,20),wsp=c(155,210,-30,-15),
    iodw=c(50,70,-10,10),iode=c(90,110,-10,0))
  old <- wass2s_sst_indices(x,seq(0,350,10),seq(-40,45,5),2001:2004,boxes=legacy)
  .wass2s_sst_write(old,path,5,2004,2:4,"test","https://example.org",TRUE)
  expect_error(.wass2s_sst_read_indices(path,"test",5,2004,2001,2:4,NULL,boxes,"https://example.org"),"regional variables")
})
