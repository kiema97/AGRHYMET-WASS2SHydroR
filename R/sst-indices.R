#' Compute indices from seasonal SST fields
#'
#' Computes regional thermal indicators from standardized seasonal SST fields.
#'
#' @param sst Numeric array ordered longitude, latitude, year. Supply seasonal
#'   ensemble-mean SST, not monthly fields or individual ensemble members.
#' @param lon,lat Numeric coordinate vectors. Longitudes may use either convention.
#' @param years Unique integer years corresponding to the third dimension.
#' @param reference_years Years for cell-wise sample mean and standard deviation.
#'   Defaults to all supplied years.
#'   Use a fixed historical period to avoid forecast-dependent scaling.
#' @param boxes Optional named list of regional boxes. Each numeric vector is
#'   c(west, east, south, north), in degrees. Named vectors using these four
#'   labels are also accepted in any order. Supplied regions override defaults;
#'   additional names create additional regional indices. NULL keeps all defaults.
#'   Longitudes may range from -180 to 360. A west bound greater than the east
#'   bound selects the eastward arc across the longitude origin. A 360-degree
#'   span selects all longitudes. Names year, time, model, wvg and dmi are reserved.
#' @return Data frame with year and one dimensionless column per region.
#'   Default columns are n34, ni4, atl3, ngg, tna, tsa, med and tio.
#'   Constant or insufficient-reference cells are missing; a domain with no grid
#'   cells raises an error. The boxes attribute records effective definitions.
#' @section Standardization:
#' Each cell is transformed as \eqn{z = (SST - \mu)/s}, using the mean and
#' sample standard deviation of its finite values during reference_years.
#' The transformed cells are averaged without latitude weighting over each
#' regional box. Boundaries are inclusive. Longitudes are converted to 0--360
#' degrees internally. Missing cells are omitted from regional means.
#' A cell needs at least two finite reference values and a positive standard
#' deviation. An entirely missing regional mean is returned as NA.
#' All indicators are dimensionless. A positive regional value indicates warmer
#' conditions relative to the reference. The resulting regional series need not
#' have unit variance. No temporal detrending is performed.
#' Use a fixed historical reference to compare calibration and forecast years.
#' These standardized indicators use a different scale from published Celsius
#' anomalies, including conventional Nino3.4 and DMI products.
#' @section Index definitions:
#' \describe{
#'   \item{n34}{Nino3.4. 170--120 W, 5 S--5 N.}
#'   \item{ni4}{Nino4. 160 E--150 W, 5 S--5 N.}
#'   \item{atl3}{Equatorial Atlantic (Atlantic Nino region). 20 W--0, 3 S--3 N.}
#'   \item{ngg}{Northern Gulf of Guinea. 8 W--2 E, 3--6 N.}
#'   \item{tna}{Tropical North Atlantic. 57.5--15 W, 5.5--23.5 N.}
#'   \item{tsa}{Tropical South Atlantic. 30 W--10 E, 20 S--0.}
#'   \item{med}{Mediterranean region. 5 W--35 E, 30--45 N.}
#'   \item{tio}{Tropical Indian Ocean. 50--110 E, 10 S--10 N.}
#' }
#' Default boxes target West African seasonal applications. These are rectangular
#' domains; no coastline or basin polygon mask is applied. Land cells are omitted
#' when the supplied SST marks them missing. Finite land values are not detected.
#' WVG and DMI are not default outputs. Supplying wnp, wep and wsp adds
#' wvg = n34 - (wnp + wep + wsp)/3; supplying iodw and iode adds dmi = iodw - iode.
#' These derived indices remain dimensionless.
#' @export
#' @examples
#' set.seed(1)
#' x <- array(rnorm(36 * 17 * 20), c(36, 17, 20))
#' indices <- wass2s_sst_indices(x, seq(0, 350, 10), seq(-40, 40, 5),
#'                              2001:2020, 2001:2015)
#' custom <- wass2s_sst_indices(x, seq(0, 350, 10), seq(-40, 40, 5),
#'   2001:2020, reference_years = 2001:2015,
#'   boxes = list(wnp = c(160, 220, 13, 30),
#'                atlantic = c(-60, -20, 0, 20)))
wass2s_sst_indices <- function(sst, lon, lat, years,
                               reference_years = years, boxes = NULL) {
  boxes <- .wass2s_sst_boxes(boxes)
  if (!is.numeric(sst) || length(dim(sst)) != 3L ||
      !identical(as.integer(dim(sst)), as.integer(c(length(lon), length(lat), length(years)))))
    stop("sst must be a numeric [longitude, latitude, year] array.", call. = FALSE)
  if (!is.numeric(lon) || !is.numeric(lat) || any(!is.finite(c(lon, lat))) ||
      any(abs(lat) > 90) || anyDuplicated(lon %% 360) || anyDuplicated(lat))
    stop("Coordinates must be finite, unique, and latitudes within [-90, 90].", call. = FALSE)
  .wass2s_sst_years(years, "years")
  .wass2s_sst_years(reference_years, "reference_years")
  if (length(reference_years) < 2L || !all(reference_years %in% years))
    stop("At least two reference years must occur in years.", call. = FALSE)
  ref <- match(reference_years, years)
  x <- matrix(sst, nrow = length(lon) * length(lat))
  x[!is.finite(x)] <- NA_real_
  mu <- rowMeans(x[, ref, drop = FALSE], na.rm = TRUE)
  sd <- apply(x[, ref, drop = FALSE], 1L, stats::sd, na.rm = TRUE)
  sd[!is.finite(sd) | sd <= 0] <- NA_real_
  z <- array((x - mu) / sd, dim(sst))
  out <- data.frame(year = years)
  for (nm in names(boxes)) {
    b <- boxes[[nm]]
    span <- if (abs(b[2] - b[1]) == 360) 360 else (b[2] - b[1]) %% 360
    ix <- which((lon - b[1]) %% 360 <= span)
    iy <- which(lat >= b[3] & lat <= b[4])
    if (!length(ix) || !length(iy))
      stop("SST grid does not cover index domain: ", nm, call. = FALSE)
    vals <- colMeans(matrix(z[ix, iy, , drop = FALSE], ncol = length(years)), na.rm = TRUE)
    vals[!is.finite(vals)] <- NA_real_
    out[[nm]] <- vals
  }
  if ("wvg" %in% .wass2s_sst_derived(boxes))
    out$wvg <- out$n34 - (out$wnp + out$wep + out$wsp) / 3
  if ("dmi" %in% .wass2s_sst_derived(boxes))
    out$dmi <- out$iodw - out$iode
  attr(out, "reference_years") <- reference_years
  attr(out, "boxes") <- boxes
  out
}

.wass2s_sst_boxes <- function(boxes = NULL) {
  defaults <- list(n34 = c(190, 240, -5, 5), ni4 = c(160, 210, -5, 5),
    atl3 = c(340, 360, -3, 3), ngg = c(352, 2, 3, 6),
    tna = c(302.5, 345, 5.5, 23.5), tsa = c(330, 10, -20, 0),
    med = c(355, 35, 30, 45), tio = c(50, 110, -10, 10))
  if (is.null(boxes)) return(defaults)
  if (!is.list(boxes) || !length(boxes) || is.null(names(boxes)) ||
      anyNA(names(boxes)) || anyDuplicated(names(boxes)) ||
      any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", names(boxes))) ||
      any(names(boxes) %in% c("year", "time", "model", "wvg", "dmi")))
    stop("boxes must be a nonempty uniquely named list of regional bounds; year, time, model, wvg and dmi are reserved.", call. = FALSE)
  order <- c("west", "east", "south", "north")
  for (nm in names(boxes)) {
    b <- boxes[[nm]]
    if (!is.numeric(b) || length(b) != 4L || any(!is.finite(b)))
      stop("Box ", nm, " must have four finite numeric bounds: west, east, south, north.", call. = FALSE)
    if (!is.null(names(b))) {
      if (anyDuplicated(names(b)) || !setequal(names(b), order))
        stop("Named bounds for ", nm, " must be west, east, south and north.", call. = FALSE)
      b <- b[order]
    }
    b <- unname(b)
    if (any(b[1:2] < -180 | b[1:2] > 360) || abs(b[2] - b[1]) > 360 ||
        any(abs(b[3:4]) > 90) || b[3] > b[4])
      stop("Invalid geographic bounds for box ", nm, ".", call. = FALSE)
    defaults[[nm]] <- b
  }
  defaults
}

.wass2s_sst_years <- function(x, label) {
  if (!is.numeric(x) || !length(x) || any(!is.finite(x)) ||
      any(x != floor(x)) || anyDuplicated(x))
    stop(label, " must contain unique finite integer years.", call. = FALSE)
}

# Internal reader: all source queries have already averaged L and M on IRI.
.wass2s_sst_read <- function(path, average_extra = FALSE) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  variables <- intersect(c("sst", "sst_regridded", "tos"), names(nc$var))
  if (length(variables) != 1L)
    stop("Expected one SST variable (sst, sst_regridded or tos), found: ",
         paste(names(nc$var), collapse = ", "), ". File: ", path)
  variable <- variables[1]
  dims <- nc$var[[variable]]$dim
  nms <- tolower(vapply(dims, function(x) x$name, character(1)))
  axes <- list(c("x", "lon", "longitude"), c("y", "lat", "latitude"), c("s", "time", "t"))
  pos <- vapply(axes, function(a) {
    hit <- which(nms %in% a)
    if (length(hit) != 1L) stop("Ambiguous or missing SST spatial/time dimension: ", path)
    hit
  }, integer(1))
  extra <- setdiff(seq_along(dims), pos)
  if (any(vapply(dims[extra], function(x) x$len, integer(1)) != 1L) &&
      (!average_extra || any(!nms[extra] %in% c("m", "l", "member", "ensemble", "lead"))))
    stop("SST must be averaged over lead and ensemble dimensions: ", path)
  x <- ncdf4::ncvar_get(nc, variable, collapse_degen = FALSE)
  x <- aperm(x, c(pos, extra))
  if (average_extra && length(extra)) {
    x <- apply(x, 1:3, mean, na.rm = TRUE)
    x[!is.finite(x)] <- NA_real_
  }
  dim(x) <- vapply(dims[pos], function(x) x$len, integer(1))
  td <- dims[[pos[3]]]
  cal <- ncdf4::ncatt_get(nc, td$name, "calendar")
  ym <- .wass2s_sst_yearmonth(td$vals, td$units,
                            if (isTRUE(cal$hasatt)) cal$value else "standard")
  list(sst = x, lon = dims[[pos[1]]]$vals, lat = dims[[pos[2]]]$vals,
       year = ym$year, month = ym$month)
}

.wass2s_sst_yearmonth <- function(time, units, calendar) {
  if (any(!is.finite(time))) stop("Non-finite SST time coordinates.")
  m <- regexec("^(months|days|hours|seconds) since ([0-9]{4})-([0-9]{2})-([0-9]{2})", units)
  p <- regmatches(units, m)[[1]]
  if (length(p) != 5L) stop("Unsupported SST time units: ", units)
  yr <- as.integer(p[3]); mo <- as.integer(p[4]); day <- as.integer(p[5])
  if (p[2] == "months") {
    total <- yr * 12 + mo - 1 + floor(time + 1e-7)
    return(data.frame(year = total %/% 12, month = total %% 12 + 1L))
  }
  days <- time / switch(p[2], days = 1, hours = 24, seconds = 86400)
  if (calendar %in% c("360_day", "365_day", "noleap")) {
    lens <- if (calendar == "360_day") rep(30, 12) else c(31,28,31,30,31,30,31,31,30,31,30,31)
    total <- sum(lens) * yr + sum(lens[seq_len(mo - 1)]) + day - 1 + floor(days)
    doy <- total %% sum(lens)
    return(data.frame(year = total %/% sum(lens),
                      month = findInterval(doy, c(0, cumsum(lens)))))
  }
  if (!calendar %in% c("standard", "gregorian", "proleptic_gregorian"))
    stop("Unsupported SST calendar: ", calendar)
  dates <- as.Date(sprintf("%04d-%02d-%02d", yr, mo, day)) + floor(days)
  data.frame(year = as.integer(format(dates, "%Y")), month = as.integer(format(dates, "%m")))
}

# Derived indices exist only when all component regions are supplied.
.wass2s_sst_derived <- function(boxes) {
  c(if (all(c("n34", "wnp", "wep", "wsp") %in% names(boxes))) "wvg",
    if (all(c("iodw", "iode") %in% names(boxes))) "dmi")
}
