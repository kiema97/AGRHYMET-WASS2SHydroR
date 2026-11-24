#' Download regional fields from IRI Data Library
#'
#' Common entry point for raw model fields and seasonal catalogue products.
#' Raw downloads retain source units, monthly leads and ensemble members by
#' default. Seasonal products apply the catalogue's averaging and conversions.
#'
#' @param variable Case-insensitive variable identifier. Built-in raw sources
#'   support SST and PRCP. Seasonal products support the variables returned by
#'   list_available = TRUE. May be omitted when listing all catalogue entries.
#' @details GEM5p2NEMO provides PRCP and SST from the CanSIPS-IC4
#'   GEM5.2-NEMO archive. Its query templates follow GEM5NEMO with the
#'   dataset path replaced; upstream availability must be checked for requested years.
#' @param models Model identifiers. Built-in SST sources include the 14 models
#'   listed in [wass2s_download_sst_indices()] and paired catalogue sources.
#'   Raw PRCP also supports CFSv2, CanSIPSIC4, GEOSS2S, DWD, SEAS51c,
#'   SPEAR, ECMWF, CCSM4 and METEOFRANCE9. Names supplied by the caller
#'   are preserved in messages, output tables and filenames.
#' @inheritParams wass2s_download_sst
#' @param sources Optional named list of two IRI URL templates per model,
#'   historical then forecast, for the selected variable. This extends the
#'   registry to other model-variable pairs. Follow the templates used by
#'   [wass2s_download_sst_indices()], including X, Y and L ranges, S initialization
#'   ranges, and optional M/L averaging operators. The last dotted dataset
#'   component must name the NetCDF variable. All URLs must use HTTPS.
#' @return Request data frame containing model, phase, first_year, last_year,
#'   variable (the actual NetCDF name), url, file, units, status and error.
#'   status is planned, success or failed. A failed row's file path is not a
#'   validated output for this run, even if a previous file exists there.
#'   Units is NA for
#'   dry runs and otherwise read from the downloaded NetCDF. Returns invisibly
#'   after downloading. Raw products preserve source units. Catalogue products
#'   report the units after their model-specific conversions.
#' @param product "raw" preserves the original field-download behavior.
#'   "hindcast", "forecast" and "observations" use the bundled seasonal
#'   catalogue, with its averaging and unit-conversion operators. These products
#'   are seasonal aggregates. Explicit seasonal_mean = FALSE is rejected.
#' @param target Target month or season, e.g. "Oct-Dec" or "Jan". For catalogue
#'   products, provide target or lead_months. If both are given they must agree.
#' @param fdate Optional initialization date. Supplies init_month, and the year
#'   for forecasts when years is omitted. Conflicting months raise an error.
#' @param pressure Pressure level in hPa for upper-air catalogue variables.
#' @param year_basis Whether years denote initialization years (default) or
#'   target-season midpoint years. Only used for catalogue products.
#' @param list_available Return the bundled catalogue instead of downloading.
#'   Variable filtering is optional. product = "raw" lists all seasonal entries.
#' @param cookie_file Optional Netscape-format cookie jar for IRI authentication,
#'   supplied to curl for catalogue downloads. No credentials are stored here.
#' @param resolve Optional named character vector mapping a hostname to an IPv4
#'   address, e.g. c("iridl.ldeo.columbia.edu" = "129.236.110.88"). Obtain the
#'   current address from your DNS service. Applies only to these requests via
#'   curl's resolve option. HTTPS hostname and certificate verification remain
#'   enabled. Requires curl even for raw downloads.
#' @param on_error "continue" (default) records failed downloads in status and
#'   error columns and proceeds to the next request. "stop" raises the first
#'   download error. Invalid global arguments still raise errors immediately.
#' @param force_download Force downloading source data again. FALSE (default)
#'   reuses matching validated source caches. This is an alias for refresh.
#'   If both are explicitly supplied they must agree.
#' @details Catalogue entries do not guarantee current server availability.
#'   Precipitation conversions follow the operators stored in each query,
#'   including climatological February = 28.25 days where
#'   applicable. The two reversed CanCM4i TMIN/TMAX hindcast entries in that
#'   snapshot are listed but blocked. Raw queries retain their original units.
#'   Filenames use variable, model, product abbreviation (h/f/o), year range,
#'   initialization month, lead range and an eight-character query identifier.
#'   Matching files under the previous naming convention are copied to the
#'   compact name and reused, leaving the previous file available.
#' @export
#' @examples
#' available <- wass2s_download_iri(product = "hindcast", list_available = TRUE)
#' seasonal <- wass2s_download_iri(
#'   variable = "PRCP", models = "SEAS51", product = "hindcast",
#'   init_month = 9, years = 1993:2016, target = "Oct-Dec",
#'   area = c(north = 20, west = -20, south = 0, east = 40), dry_run = TRUE
#' )
#' requests <- wass2s_download_iri(
#'   variable = "PRCP", models = "NASA", init_month = 9, years = 2020,
#'   lead_months = 1:3,
#'   area = c(north = 20, west = -20, south = 0, east = 40),
#'   dry_run = TRUE
#' )
wass2s_download_iri <- function(variable = NULL, models = NULL, init_month = NULL,
                                years = NULL, lead_months = NULL,
                                area = NULL, ensemble_mean = FALSE,
                                seasonal_mean = FALSE,
                                out_dir = file.path("data", tolower(variable)),
                                dry_run = FALSE, refresh = FALSE,
                                timeout_sec = 600, sources = NULL,
                                product = c("raw", "hindcast", "forecast", "observations"),
                                target = NULL, fdate = NULL, pressure = NULL,
                                year_basis = c("initialization", "target"),
                                list_available = FALSE, cookie_file = NULL,
                                resolve = NULL, on_error = c("continue", "stop"),
                                force_download = FALSE) {
  refresh <- .wass2s_iri_force_download(refresh, force_download,
                                       !missing(refresh), !missing(force_download))
  on_error <- match.arg(on_error)
  product <- match.arg(product)
  year_basis <- match.arg(year_basis)
  if (!is.logical(list_available) || length(list_available) != 1L || is.na(list_available))
    stop("list_available must be TRUE or FALSE.")
  if (list_available) return(.wass2s_iri_catalog_table(product, variable))
  .wass2s_iri_curl_resolve(resolve)
  if (product != "raw") {
    if (!is.null(sources)) stop("sources applies to product = 'raw'.")
    if (!missing(seasonal_mean) && !isTRUE(seasonal_mean))
      stop("Catalogue products are seasonal. Use seasonal_mean = TRUE or product = 'raw'.")
    return(.wass2s_iri_pycpt_download(
      variable, models, init_month, years, lead_months, area, ensemble_mean,
      out_dir, dry_run, refresh, timeout_sec, product, target, fdate, pressure,
      year_basis, cookie_file, resolve, on_error
    ))
  }
  if (!is.null(target) || !is.null(fdate) || !is.null(pressure) ||
      year_basis != "initialization" || !is.null(cookie_file))
    stop("target, fdate, pressure, year_basis and cookie_file require a seasonal catalogue product.")
  if (!is.character(variable) || length(variable) != 1L || is.na(variable) ||
      !grepl("^[A-Za-z][A-Za-z0-9_]*$", variable))
    stop("variable must be a single alphanumeric identifier.")
  variable <- toupper(variable)
  registry <- .wass2s_iri_raw_sources(variable, init_month, max(years))
  if (!is.null(sources)) {
    if (!is.list(sources) || !length(sources) || is.null(names(sources)) ||
        anyNA(names(sources)) || any(!grepl("^[A-Za-z0-9_-]+$", names(sources))) ||
        anyDuplicated(names(sources))) stop("sources must be a named list of model templates.")
    for (urls in sources)
      if (!is.character(urls) || length(urls) != 2L || anyNA(urls) ||
          any(!grepl("^https://", urls))) stop("Each source needs two HTTPS templates.")
    registry[names(sources)] <- sources
  }
  if (!length(registry)) stop("Provide sources for variable ", variable, ".")
  if (!is.logical(dry_run) || length(dry_run) != 1L || is.na(dry_run))
    stop("dry_run must be TRUE or FALSE.")
  if (!is.character(models) || !length(models) || anyNA(models) ||
      anyDuplicated(models) || any(!models %in% names(registry)))
    stop("Supported models for ", variable, " are ", paste(names(registry), collapse = ", "), ".")
  plan <- .wass2s_download_iri_fields(
    models, init_month, years, lead_months, area, ensemble_mean, seasonal_mean,
    out_dir, TRUE, refresh, timeout_sec, registry, variable
  )
  plan$units <- NA_character_
  plan$status <- "planned"
  plan$error <- ""
  if (any(!grepl("^https://", plan$url)) || any(grepl("[{}]", plan$url)))
    stop("IRI request contains an invalid URL or unresolved placeholder.")
  if (dry_run) return(plan)
  if (!requireNamespace("ncdf4", quietly = TRUE))
    stop("Install the optional package 'ncdf4' to validate IRI downloads.")
  if (!dir.exists(out_dir) && !dir.create(out_dir, recursive = TRUE))
    stop("Cannot create IRI output directory.")
  old_options <- options(timeout = max(timeout_sec, getOption("timeout", 60)))
  on.exit(options(old_options), add = TRUE)
  for (i in seq_len(nrow(plan))) {
    message(variable, ": ", plan$model[i], " ", plan$phase[i], " ",
            plan$first_year[i], "-", plan$last_year[i])
    tryCatch({
      .wass2s_sst_fetch(plan$url[i], plan$file[i], refresh, plan$variable[i], resolve,
                        attr(plan, "legacy_files")[i])
      plan$units[i] <- .wass2s_iri_units(plan$file[i], plan$variable[i])
      plan$status[i] <- "success"
    }, error = function(e) {
      message <- paste0("IRI download failed for ", variable, "/", plan$model[i], " (",
           plan$phase[i], ", ", plan$first_year[i], "-", plan$last_year[i],
           "): ", conditionMessage(e))
      if (on_error == "stop") stop(message, call. = FALSE)
      plan$status[i] <<- "failed"
      plan$error[i] <<- message
      warning(message, call. = FALSE)
    })
  }
  invisible(plan)
}

.wass2s_iri_force_download <- function(refresh, force_download, refresh_supplied, force_supplied) {
  for (flag in list(refresh, force_download))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
      stop("refresh and force_download must be TRUE or FALSE.", call. = FALSE)
  if (force_supplied && refresh_supplied && !identical(refresh, force_download))
    stop("refresh and force_download must agree when both are supplied.", call. = FALSE)
  if (force_supplied) force_download else refresh
}

.wass2s_iri_curl_resolve <- function(resolve) {
  if (is.null(resolve)) return(NULL)
  if (!is.character(resolve) || !length(resolve) || is.null(names(resolve)) ||
      anyNA(resolve) || anyNA(names(resolve)) || anyDuplicated(names(resolve)) ||
      any(!grepl("^[A-Za-z0-9][A-Za-z0-9.-]*$", names(resolve))))
    stop("resolve must be a named character vector of hostname-to-IPv4 mappings.")
  valid <- vapply(resolve, function(ip) {
    if (!grepl("^[0-9]{1,3}(\\.[0-9]{1,3}){3}$", ip)) return(FALSE)
    all(as.integer(strsplit(ip, ".", fixed = TRUE)[[1]]) <= 255L)
  }, logical(1))
  if (!all(valid)) stop("resolve must contain valid IPv4 addresses.")
  paste0(names(resolve), ":443:", unname(resolve))
}

.wass2s_iri_units <- function(file, variable) {
  nc <- ncdf4::nc_open(file)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  units <- ncdf4::ncatt_get(nc, variable, "units")
  if (isTRUE(units$hasatt)) as.character(units$value) else NA_character_
}
