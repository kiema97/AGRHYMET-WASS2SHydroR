.wass2s_sst_read_indices <- function(path, model, init_month, forecast_year,
    first_year, leads, reference_years, boxes, urls) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  incompatible <- function(reason)
    stop("Existing index output is incompatible (", reason,
         "); set overwrite = TRUE to recompute from the source cache.", call. = FALSE)
  attribute <- function(name) {
    value <- ncdf4::ncatt_get(nc, 0, name)
    if (isTRUE(value$hasatt)) value$value else NULL
  }
  same <- function(a, b) isTRUE(all.equal(a, b, check.attributes = FALSE))
  for (name in c("model", "initialization_month", "forecast_year", "lead_months")) {
    expected <- switch(name, model = model, initialization_month = init_month,
                       forecast_year = forecast_year, lead_months = leads)
    actual <- attribute(name)
    if (name == "model") {
      actual <- .wass2s_iri_model_identity(actual)
      expected <- .wass2s_iri_model_identity(expected)
    }
    if (!same(actual, expected)) incompatible(name)
  }
  variables <- c(names(boxes), .wass2s_sst_derived(boxes))
  if (!setequal(names(nc$var), variables)) incompatible("regional variables")
  if (!"time" %in% names(nc$dim)) incompatible("time coordinate")
  td <- nc$dim$time
  ym <- .wass2s_sst_yearmonth(td$vals, td$units, "360_day")
  if (anyDuplicated(ym$year) || any(ym$month != init_month) ||
      !forecast_year %in% ym$year || any(ym$year < first_year | ym$year > forecast_year))
    incompatible("requested years")
  saved_first <- attribute("first_year")
  if (is.null(saved_first)) saved_first <- min(ym$year)
  if (!same(saved_first, first_year)) incompatible("first_year")
  saved_reference <- attribute("reference_years")
  expected_reference <- if (is.null(reference_years)) ym$year else reference_years
  if (!same(sort(saved_reference), sort(expected_reference))) incompatible("reference_years")
  saved_urls <- attribute("source_urls")
  if (is.null(saved_urls) || !identical(strsplit(saved_urls, "\n", fixed = TRUE)[[1]], unname(urls)))
    incompatible("source URLs")
  # Only the original pre-metadata domains may omit saved bounds.
  defaults <- list(wnp=c(160,210,20,35), wep=c(120,160,-15,20),
    wsp=c(155,210,-30,-15), ni4=c(160,210,-5,5), n34=c(190,240,-5,5),
    iodw=c(50,70,-10,10), iode=c(90,110,-10,0), swi=c(20,60,-40,-20))
  for (name in names(boxes)) {
    saved <- ncdf4::ncatt_get(nc, name, "region_bounds")
    if (!isTRUE(saved$hasatt)) {
      # Files written before custom boxes existed used precisely these defaults.
      if (!name %in% names(defaults) || !same(boxes[[name]], defaults[[name]]))
        incompatible(paste("missing bounds for", name))
    } else if (!same(saved$value, boxes[[name]])) incompatible(paste("bounds for", name))
  }
  tab <- data.frame(year = ym$year)
  for (name in variables) {
    values <- as.numeric(ncdf4::ncvar_get(nc, name))
    if (length(values) != length(ym$year)) incompatible(paste("dimensions of", name))
    tab[[name]] <- values
  }
  if (!any(is.finite(unlist(tab[tab$year == forecast_year, variables, drop = FALSE]))))
    incompatible("all forecast indices are missing")
  tab$model <- model
  attr(tab, "boxes") <- boxes
  attr(tab, "reference_years") <- saved_reference
  tab
}
