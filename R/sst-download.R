#' Download seasonal SST and compute  indices
#'
#' Queries IRI Data Library for seasonal ensemble-mean SST fields, caches the
#' resulting NetCDF files, and computes standardized regional indices.
#' Model versions and archive periods are defined by the bundled source registry.
#' Availability of these external archives is not guaranteed.
#'
#' @param init_month Integer initialization month, 1 to 12.
#' @param forecast_year Integer final initialization year to request.
#' @param lead_months Consecutive lead months, with 0 denoting the initialization
#'   month. For September initialization and OND use \code{1:3}. IRI lead
#'   coordinates are generated as \code{lead_months + 0.5}.
#' @details GEM5p2NEMO provides PRCP and SST from the CanSIPS-IC4
#'   GEM5.2-NEMO archive. Its query templates follow GEM5NEMO with the
#'   dataset path replaced; upstream availability must be checked for requested years.
#' @param models Model names from \code{CanSIP, NASA, GFDLS, CCSM4, CFSv2, ECMWF,
#'   CMCC, DWD, JMA, MetF, UKMO, CanCM4, GFDLA, GFDLB}.
#'   GEOSS2S, CanSIPSIC4 and SPEAR are aliases for NASA, CanSIP and GFDLS,
#'   respectively. Returned identifiers, console messages and filenames preserve supplied names.
#'   Aliases resolving to the same model
#'   cannot be requested together.
#'   All model identifiers with SST in both the historical and forecast IRI
#'   catalogue are also accepted. models = "all" selects their union with the
#'   original source registry, removing aliases. Catalogue presence does not
#'   guarantee availability for the requested initialization and years.
#' @param first_year First initialization year retained, default 1982.
#' @param reference_years Optional fixed standardization years. Every requested
#'   year must be available for every model. NULL uses each model's available
#'   years through forecast_year, matching the original NCL behavior.
#' @param out_dir Directory for index NetCDF files and the raw-data cache.
#' @param overwrite Replace existing index outputs. If FALSE, compatible index
#'   files are read and returned with report status reused. Incompatible files
#'   raise a model error with instructions to use overwrite = TRUE.
#'   Raw downloads are reused
#'   only when their saved query matches exactly and the NetCDF is readable.
#' @param refresh Force a fresh raw-data download.
#' @param force_download FALSE (default) reuses matching source caches. TRUE
#'   downloads source fields again. Alias for refresh; explicitly supplied
#'   values must agree. Set overwrite = TRUE to replace existing index outputs
#'   when refreshing sources.
#' @param dry_run Return the request table without network or filesystem writes.
#' @param timeout_sec Download timeout in seconds; restored on exit.
#' @param resolve Optional hostname-to-IPv4 mapping, as in [wass2s_download_iri()].
#' @param cookie_file Optional IRI authentication cookie jar for models accessed
#'   through the seasonal catalogue. See [wass2s_download_iri()].
#' @param on_error "continue" (default) records model failures and processes
#'   the remaining models. "stop" raises the first model error.
#' @inheritParams wass2s_sst_indices
#' @param sources Optional named list of two URL templates per model, historical
#'   then forecast. Supports placeholders \code{\{XXX\}}, \code{\{YYYY\}},
#'   \code{\{Leadi\}} and \code{\{Leadf\}} for initialization month abbreviation,
#'   final year and lead coordinate bounds. Use this to update upstream archives.
#'
#' @return With dry_run, a data frame of requests. Otherwise a list containing
#'   \code{indices} (one row per initialization year and model), \code{files}
#'   (named output paths), and \code{requests} (URLs and cache paths). Each index
#'   file contains dimensionless indices and a time coordinate for the
#'   initialization month. Season-crossing
#'   indices remain labelled by initialization year. Output metadata includes
#'   initialization, lead range, reference years and source URLs.
#'   The report element contains one status and error message per model.
#'   files contains only successful outputs. If all models fail with
#'   on_error = "continue", indices is an empty data frame with the usual columns.
#'
#' @details The SST field is standardized at each grid cell using sample standard
#'   deviation before unweighted regional averaging. In particular DMI is not in
#'   degrees Celsius. Missing reference years cause an error when explicitly
#'   requested. Historical archive gaps are warned about, never interpolated.
#'   If archives overlap, the forecast archive takes precedence with a warning.
#'   Models are processed sequentially to limit memory use. Network and numerical
#'   errors are handled per model according to on_error. Completed model files
#'   remain available and validated source caches can be reused on the next run.
#'   No precipitation data, regression, detrending or cartography is involved.
#' @inheritSection wass2s_sst_indices Standardization
#' @inheritSection wass2s_sst_indices Index definitions
#' @export
#' @examples
#' requests <- wass2s_download_sst_indices(
#'   init_month = 9, forecast_year = 2026, lead_months = 1:3,
#'   models = "CanSIP", dry_run = TRUE
#' )
#' \dontrun{
#' result <- wass2s_download_sst_indices(
#'   init_month = 9, forecast_year = 2026, lead_months = 1:3,
#'   models = c("CanSIP", "NASA"), out_dir = "sstdat"
#' )
#' }
wass2s_download_sst_indices <- function(
    init_month, forecast_year, lead_months = 1:3,
    models = c("CanSIP", "NASA", "GFDLS", "CCSM4", "CFSv2", "ECMWF",
               "CMCC", "DWD", "JMA", "MetF"),
    first_year = 1982L, reference_years = NULL, out_dir = "sstdat",
    overwrite = FALSE, refresh = FALSE, dry_run = FALSE,
    timeout_sec = 600, sources = NULL, resolve = NULL, cookie_file = NULL,
    on_error = c("continue", "stop"), boxes = NULL, force_download = FALSE) {
  refresh <- .wass2s_iri_force_download(refresh, force_download,
                                       !missing(refresh), !missing(force_download))
  on_error <- match.arg(on_error)
  boxes <- .wass2s_sst_boxes(boxes)
  south <- min(-40, vapply(boxes, function(b) b[3], numeric(1)))
  north <- max(40, vapply(boxes, function(b) b[4], numeric(1)))
  catalog <- .wass2s_iri_pycpt_sources()
  catalogue_models <- sub("[.]SST$", "", intersect(
    grep("[.]SST$", names(catalog$hindcasts), value = TRUE),
    grep("[.]SST$", names(catalog$forecasts), value = TRUE)))
  aliases <- c(GEOSS2S = "NASA", CanSIPSIC4 = "CanSIP", SPEAR = "GFDLS")
  if (identical(models, "all")) {
    models <- unique(c(names(.wass2s_sst_sources()),
                       setdiff(catalogue_models, names(aliases))))
  }
  requested_models <- models
  if (is.character(models)) {
    matched <- !is.na(models) & models %in% names(aliases)
    models[matched] <- unname(aliases[models[matched]])
  }
  .wass2s_iri_curl_resolve(resolve)
  integer_scalar <- function(x, label, lo, hi) {
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
        x != floor(x) || x < lo || x > hi) stop("Invalid ", label, call. = FALSE)
  }
  integer_scalar(init_month, "init_month", 1, 12)
  integer_scalar(forecast_year, "forecast_year", 1982, 9999)
  integer_scalar(first_year, "first_year", 1, forecast_year)
  if (!is.numeric(lead_months) || !length(lead_months) || any(!is.finite(lead_months)) ||
      any(lead_months < 0 | lead_months > 11 | lead_months != floor(lead_months)) ||
      (length(lead_months) > 1L && any(diff(lead_months) != 1)))
    stop("lead_months must be consecutive increasing integers in 0:11.", call. = FALSE)
  for (flag in list(overwrite = overwrite, refresh = refresh, dry_run = dry_run))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) stop("Flags must be TRUE or FALSE.")
  if (!is.numeric(timeout_sec) || length(timeout_sec) != 1L ||
      !is.finite(timeout_sec) || timeout_sec <= 0) stop("Invalid timeout_sec.")
  if (!is.character(out_dir) || length(out_dir) != 1L || is.na(out_dir) || !nzchar(out_dir))
    stop("out_dir must be a nonempty path.")
  if (!is.null(reference_years)) {
    .wass2s_sst_years(reference_years, "reference_years")
    if (length(reference_years) < 2L || any(reference_years < first_year | reference_years > forecast_year))
      stop("reference_years must contain at least two years within the retained range.")
  }
  registry <- .wass2s_sst_sources()
  if (!is.null(sources)) {
    if (!is.list(sources) || is.null(names(sources)) || anyNA(names(sources)) ||
        any(!nzchar(names(sources))) || anyDuplicated(names(sources))) stop("sources must be a named list.")
    registry[names(sources)] <- sources
  }
  if (!is.character(models) || !length(models) || anyNA(models) ||
      any(!grepl("^[A-Za-z0-9_-]+$", models)))
    stop("models must contain nonempty valid model identifiers.", call. = FALSE)
  supported <- union(names(registry), catalogue_models)
  unknown <- setdiff(models, supported)
  repeated <- unique(models[duplicated(models)])
  problems <- character()
  if (length(unknown)) problems <- c(problems,
    paste0("Unsupported SST-index models: ", paste(unknown, collapse = ", "), "."))
  if (length(repeated)) problems <- c(problems,
    paste0("Models resolve to duplicate identifiers: ", paste(repeated, collapse = ", "),
           ". Request each model once (GEOSS2S and NASA identify the same model)."))
  if (length(problems)) stop(paste(problems, collapse = "\n"),
    "\nSupported SST-index models: ", paste(supported, collapse = ", "), call. = FALSE)
  season_months <- (init_month - 1L + lead_months) %% 12L + 1L
  season <- paste0(substr(month.abb[season_months], 1, 1), collapse = "")
  tag <- sprintf("init%02d_%d_lead%d-%d", init_month, forecast_year,
                 min(lead_months), max(lead_months))
  req <- do.call(rbind, lapply(models, function(model) {
    if (!model %in% names(registry)) {
      if (first_year >= forecast_year) stop("Catalogue indices require first_year < forecast_year.")
      rows <- lapply(c("hindcast", "forecast"), function(product) {
        requested_years <- if (product == "hindcast") seq.int(first_year, forecast_year - 1L) else forecast_year
        plan <- wass2s_download_iri("SST", model, init_month, requested_years,
          lead_months, area = c(north = north, west = -180, south = south, east = 179),
          ensemble_mean = TRUE, seasonal_mean = TRUE,
          out_dir = file.path(out_dir, "cache"), product = product, dry_run = TRUE,
          resolve = resolve)
        data.frame(model = model, phase = if (product == "hindcast") "historical" else "forecast",
                   url = plan$url, cache_file = plan$file, engine = "catalogue")
      })
      return(do.call(rbind, rows))
    }
    urls <- .wass2s_iri_normalize_averages(registry[[model]])
    if (!is.character(urls) || length(urls) != 2L || anyNA(urls))
      stop("Each source requires historical and forecast URLs: ", model)
    if (south < -40 || north > 40) {
      pattern <- "Y/[^/]+/[^/]+/RANGEEDGES"
      if (any(!grepl(pattern, urls))) stop("SST source lacks latitude bounds for custom boxes: ", model)
      replacement <- paste0("Y/%28", south, "%29/%28", north, "%29/RANGEEDGES")
      urls <- sub(pattern, replacement, urls)
    }
    for (nm in c("XXX", "YYYY", "Leadi", "Leadf")) {
      value <- switch(nm, XXX = month.abb[init_month], YYYY = as.character(forecast_year),
                      Leadi = as.character(min(lead_months) + 0.5),
                      Leadf = as.character(max(lead_months) + 0.5))
      urls <- gsub(paste0("{", nm, "}"), value, urls, fixed = TRUE)
    }
    if (any(!grepl("^https://", urls))) stop("SST sources must use HTTPS.")
    phase <- c("historical", "forecast")
    data.frame(model = model, phase = phase, url = urls,
               cache_file = file.path(out_dir, "cache", paste0(model, "_", tag, "_", phase, ".nc")),
               engine = "original", stringsAsFactors = FALSE)
  }))
  req$legacy_cache_file <- req$cache_file
  for (i in seq_along(models)) {
    rows <- req$model == models[i]
    req$cache_file[rows] <- file.path(dirname(req$cache_file[rows]),
      sub(models[i], requested_models[i], basename(req$cache_file[rows]), fixed = TRUE))
  }
  req$model <- requested_models[match(req$model, models)]
  source_models <- stats::setNames(models, requested_models)
  models <- requested_models
  rownames(req) <- NULL
  if (dry_run) return(req)
  if (!requireNamespace("ncdf4", quietly = TRUE))
    stop("Install the optional package 'ncdf4' to process SST NetCDF data.", call. = FALSE)
  files <- stats::setNames(file.path(out_dir, paste0("sst", season, "WPG", models, ".nc")), models)
  if (!dir.exists(file.path(out_dir, "cache")) &&
      !dir.create(file.path(out_dir, "cache"), recursive = TRUE)) stop("Cannot create cache directory.")
  old <- options(timeout = max(timeout_sec, getOption("timeout", 60)))
  on.exit(options(old), add = TRUE)
  results <- vector("list", length(models))
  report <- data.frame(model = models, status = "pending", error = "",
                       file = unname(files), stringsAsFactors = FALSE)
  for (i in seq_along(models)) {
    model <- models[i]
    results[i] <- list(tryCatch({
    rows <- req[req$model == model, , drop = FALSE]
    old_file <- file.path(out_dir, paste0("sst", season, "WPG", source_models[[model]], ".nc"))
    if (!overwrite && !file.exists(files[[model]]) && file.exists(old_file)) {
      .wass2s_sst_read_indices(old_file, model, init_month, forecast_year,
        first_year, lead_months, reference_years, boxes, rows$url)
      if (!file.copy(old_file, files[[model]])) stop("Cannot reuse index cache.")
      nc <- ncdf4::nc_open(files[[model]], write = TRUE)
      tryCatch(ncdf4::ncatt_put(nc, 0, "model", model), finally = ncdf4::nc_close(nc))
    }
    if (!overwrite && file.exists(files[[model]])) {
      if (refresh) stop("Refreshing sources with existing index output requires overwrite = TRUE.")
      tab <- .wass2s_sst_read_indices(files[[model]], model, init_month, forecast_year,
                                      first_year, lead_months, reference_years, boxes, rows$url)
      report$status[i] <- "reused"
      message("SST indices reused: ", model)
      tab
    } else {
    message("SST indices: ", model)
    fields <- lapply(seq_len(2), function(j) {
      r <- rows[j, ]
      tryCatch({
        if (r$engine == "catalogue") {
          if (!requireNamespace("curl", quietly = TRUE)) stop("Install 'curl' for catalogue SST downloads.")
          .wass2s_iri_catalog_fetch(r$url, r$cache_file, refresh, timeout_sec, cookie_file, resolve)
        } else {
          variable <- sub(".*[/][.]([^/]+)[/].*", "\\1", r$url)
          .wass2s_sst_fetch(r$url, r$cache_file, refresh, variable = variable, resolve = resolve,
                            legacy_path = r$legacy_cache_file)
        }
        .wass2s_sst_read(r$cache_file, average_extra = r$engine == "catalogue")
      }, error = function(e) stop("SST indices: ", model, " (", r$phase, "): ",
                                  conditionMessage(e), call. = FALSE))
    })
    a <- fields[[1]]; b <- fields[[2]]
    if (!isTRUE(all.equal(a$lon, b$lon)) || !isTRUE(all.equal(a$lat, b$lat)))
      stop("Historical and forecast SST grids differ for ", model)
    years <- c(a$year, b$year); months <- c(a$month, b$month)
    if (any(months != init_month)) stop("Unexpected initialization months for ", model)
    if (anyDuplicated(a$year) || anyDuplicated(b$year)) stop("Duplicate years within an archive for ", model)
    x <- array(NA_real_, c(length(a$lon), length(a$lat), length(years)))
    x[, , seq_along(a$year)] <- a$sst
    x[, , length(a$year) + seq_along(b$year)] <- b$sst
    keep <- which(years >= first_year & years <= forecast_year)
    if (anyDuplicated(years[keep])) warning("Overlapping archives for ", model, "; forecast archive takes precedence.")
    keep <- keep[!duplicated(years[keep], fromLast = TRUE)]
    keep <- keep[order(years[keep])]
    yy <- years[keep]
    if (!forecast_year %in% yy) stop("Forecast year absent from SST archive for ", model)
    gaps <- setdiff(seq.int(first_year, forecast_year), yy)
    if (length(gaps)) warning("Unavailable initialization years for ", model, ": ", paste(gaps, collapse = ", "))
    refs <- if (is.null(reference_years)) yy else reference_years
    tab <- wass2s_sst_indices(x[, , keep, drop = FALSE], a$lon, a$lat, yy, refs, boxes = boxes)
    forecast_indices <- unlist(tab[tab$year == forecast_year, setdiff(names(tab), "year"), drop = FALSE])
    if (!any(is.finite(forecast_indices)))
      stop("All forecast SST indices are missing for ", model, ". Check source data and reference years.")
    .wass2s_sst_write(tab, files[[model]], init_month, forecast_year, lead_months,
                      model, rows$url, overwrite, first_year = first_year)
    tab$model <- model
    report$status[i] <- "success"
    tab
    }
    }, error = function(e) {
      if (on_error == "stop") stop(e)
      report$status[i] <<- "failed"
      report$error[i] <<- conditionMessage(e)
      warning("Skipping SST indices for ", model, ": ", conditionMessage(e), call. = FALSE)
      NULL
    }))
  }
  successful <- report$status %in% c("success", "reused")
  indices <- do.call(rbind, results[successful])
  if (is.null(indices)) {
    columns <- c("year", names(boxes), .wass2s_sst_derived(boxes))
    indices <- as.data.frame(matrix(numeric(), nrow = 0, ncol = length(columns)))
    names(indices) <- columns
    indices$model <- character()
  }
  rownames(indices) <- NULL
  attr(indices, "reference_years") <- NULL # May differ by model; stored per NetCDF.
  attr(indices, "boxes") <- boxes
  list(indices = indices, files = files[successful], requests = req, report = report)
}

.wass2s_sst_fetch <- function(url, path, refresh, variable = "sst", resolve = NULL,
                              legacy_path = NULL) {
  sidecar <- paste0(path, ".url")
  if (!refresh && !file.exists(path) && !is.null(legacy_path) &&
      file.exists(legacy_path) && file.exists(paste0(legacy_path, ".url")) &&
      identical(readLines(paste0(legacy_path, ".url"), warn = FALSE), url)) {
    if (!file.copy(legacy_path, path) || !file.copy(paste0(legacy_path, ".url"), sidecar))
      stop("Cannot reuse the existing IRI cache under its shorter filename.")
  }
  if (!refresh && file.exists(path) && file.exists(sidecar) &&
      identical(readLines(sidecar, warn = FALSE), url)) {
    good <- tryCatch({
      nc <- ncdf4::nc_open(path)
      valid <- variable %in% names(nc$var)
      ncdf4::nc_close(nc)
      valid
    },
                     error = function(e) FALSE)
    if (good) return(invisible(path))
  }
  tmp <- tempfile("sst-download-", tmpdir = dirname(path), fileext = ".nc")
  on.exit(unlink(tmp), add = TRUE)
  if (!is.null(resolve)) {
    if (!requireNamespace("curl", quietly = TRUE)) stop("Install 'curl' to use resolve.")
    handle <- curl::new_handle(resolve = .wass2s_iri_curl_resolve(resolve),
      timeout = getOption("timeout", 60), connecttimeout = min(30, getOption("timeout", 60)))
    result <- curl::curl_fetch_disk(url, tmp, handle = handle)
    if (result$status_code >= 400) stop("IRI HTTP ", result$status_code, ". URL: ", url)
  } else {
  diagnostics <- character()
  status <- tryCatch(withCallingHandlers(
    utils::download.file(url, tmp, method = "libcurl", mode = "wb", quiet = TRUE),
    warning = function(w) {
      diagnostics <<- c(diagnostics, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  ), error = function(e) {
    stop(paste(c(conditionMessage(e), diagnostics), collapse = "\n"), call. = FALSE)
  })
  if (status != 0L) stop("SST download failed: ", url)
  }
  nc <- ncdf4::nc_open(tmp)
  valid <- variable %in% names(nc$var)
  ncdf4::nc_close(nc)
  if (!valid) stop("Downloaded file lacks variable ", variable, ": ", url)
  if (!file.copy(tmp, path, overwrite = TRUE)) stop("Cannot save SST cache: ", path)
  writeLines(url, sidecar)
  invisible(path)
}

.wass2s_iri_normalize_averages <- function(urls) {
  for (axis in c("M", "L")) {
    urls <- gsub(paste0("/%5B", axis, "/%5Daverage"),
                 paste0("/%5B", axis, "%5D/average"), urls, fixed = TRUE)
  }
  urls
}

.wass2s_sst_write <- function(tab, path, init_month, forecast_year, leads, model, urls, overwrite,
                               first_year = min(tab$year)) {
  if (file.exists(path) && !overwrite) stop("Output already exists: ", path)
  tmp <- tempfile("sst-indices-", tmpdir = dirname(path), fileext = ".nc")
  on.exit(unlink(tmp), add = TRUE)
  time <- (tab$year - 1960) * 12 + init_month - 1
  td <- ncdf4::ncdim_def("time", "months since 1960-01-01 00:00:00", time,
                         calendar = "360_day")
  vars <- lapply(setdiff(names(tab), "year"), function(nm)
    ncdf4::ncvar_def(nm, "1", list(td), missval = -9999, prec = "double"))
  nc <- ncdf4::nc_create(tmp, vars)
  on.exit(if (!is.null(nc)) ncdf4::nc_close(nc), add = TRUE)
  for (v in vars) ncdf4::ncvar_put(nc, v, tab[[v$name]])
  for (nm in names(attr(tab, "boxes"))) {
    ncdf4::ncatt_put(nc, nm, "region_bounds", attr(tab, "boxes")[[nm]])
    ncdf4::ncatt_put(nc, nm, "region_bounds_order", "west east south north")
  }
  attrs <- list(title = "WASS2SHydroR seasonal standardized SST indices", model = model,
                initialization_month = init_month, forecast_year = forecast_year,
                first_year = first_year,
                lead_months = leads, reference_years = attr(tab, "reference_years"),
                standardization = "Cell-wise sample z-score, then unweighted regional mean",
                source_urls = paste(urls, collapse = "\n"))
  if ("dmi" %in% names(tab)) attrs$dmi_definition <- "iodw - iode; dimensionless, not Celsius DMI"
  if ("wvg" %in% names(tab)) attrs$wvg_definition <- "n34 - (wnp + wep + wsp)/3"
  for (nm in names(attrs)) ncdf4::ncatt_put(nc, 0, nm, attrs[[nm]])
  ncdf4::nc_close(nc); nc <- NULL
  if (!file.copy(tmp, path, overwrite = overwrite)) stop("Cannot save index file: ", path)
  invisible(path)
}
