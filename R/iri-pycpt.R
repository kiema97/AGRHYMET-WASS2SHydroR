.wass2s_iri_catalog_table <- function(product, variable = NULL) {
  groups <- .wass2s_iri_pycpt_sources()
  selected <- switch(product, raw = names(groups), hindcast = "hindcasts",
                     forecast = "forecasts", observations = "observations")
  result <- do.call(rbind, lapply(selected, function(group) {
    keys <- names(groups[[group]])
    data.frame(product = sub("s$", "", group),
               model = sub("[.][^.]+$", "", keys),
               variable = sub(".*[.]", "", keys), dataset = keys,
               status = ifelse(group == "hindcasts" & keys %in% c("CanCM4i.TMAX", "CanCM4i.TMIN"),
                               "blocked: reversed upstream TMIN/TMAX", "configured"),
               stringsAsFactors = FALSE)
  }))
  result$product[result$product == "observation"] <- "observations"
  if (!is.null(variable)) result <- result[result$variable %in% toupper(variable), , drop = FALSE]
  rownames(result) <- NULL
  result
}

.wass2s_iri_target <- function(target, init_month, lead_months) {
  if (!is.null(target)) {
    if (!is.character(target) || length(target) != 1L || is.na(target)) stop("Invalid target.")
    endpoints <- strsplit(target, "-", fixed = TRUE)[[1]]
    months <- match(tolower(endpoints), tolower(month.abb))
    if (!length(months) || length(months) > 2L || anyNA(months))
      stop("target must be a month or range such as 'Oct-Dec'.")
    count <- (tail(months, 1) - months[1]) %% 12 + 1L
    low <- (months[1] - init_month) %% 12
    computed <- seq.int(low, length.out = count)
    if (!is.null(lead_months) && !identical(as.numeric(lead_months), as.numeric(computed)))
      stop("target and lead_months disagree.")
    lead_months <- computed
  }
  if (!is.numeric(lead_months) || !length(lead_months) ||
      anyNA(lead_months) || !all(lead_months %in% 0:23) ||
      any(diff(lead_months) != 1) || length(lead_months) > 12)
    stop("Supply target or consecutive monthly leads in 0:23 (at most 12 months).")
  months <- (init_month - 1 + lead_months) %% 12 + 1
  label <- if (length(months) == 1L) month.abb[months] else
    paste(month.abb[c(months[1], tail(months, 1))], collapse = "-")
  # PyCPT uses a climatological February length of 28.25 days.
  lengths <- c(31, 28.25, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
  list(leads = lead_months, months = months, label = label,
       days = sum(lengths[months]), center = month.abb[months[((length(months) - 1L) %/% 2) + 1L]],
       target_year_offset = floor((init_month - 1 + min(lead_months) + length(months) / 2) / 12))
}

.wass2s_iri_pycpt_download <- function(variable, models, init_month, years, lead_months,
    area, ensemble_mean, out_dir, dry_run, refresh, timeout_sec, product, target,
    fdate, pressure, year_basis, cookie_file, resolve = NULL, on_error = "continue") {
  if (!is.character(variable) || length(variable) != 1L || is.na(variable))
    stop("Choose a single variable from list_available = TRUE.")
  variable <- toupper(variable)
  if (!is.null(fdate)) {
    date <- tryCatch(as.Date(fdate), error = function(e) as.Date(NA))
    if (length(date) != 1L || is.na(date)) stop("fdate must be a valid date.")
    month <- as.integer(format(date, "%m"))
    if (!is.null(init_month) && !identical(as.numeric(init_month), as.numeric(month)))
      stop("fdate and init_month disagree.")
    init_month <- month
    if (is.null(years) && product == "forecast") years <- as.integer(format(date, "%Y"))
  }
  if (!is.numeric(init_month) || length(init_month) != 1L || !init_month %in% 1:12)
    stop("Provide init_month in 1:12 or fdate.")
  season <- .wass2s_iri_target(target, init_month, lead_months)
  .wass2s_sst_years(years, "years")
  if (any(years < 1000 | years > 9999)) stop("years must contain four-digit years.")
  if (year_basis == "target") years <- years - season$target_year_offset
  .wass2s_iri_validate_fields(init_month, years, 0, area, ensemble_mean,
    TRUE, out_dir, dry_run, refresh, timeout_sec)
  catalog <- .wass2s_iri_pycpt_sources()[[switch(product,
    hindcast = "hindcasts", forecast = "forecasts", observations = "observations")]]
  if (!is.character(models) || !length(models) || anyNA(models) || anyDuplicated(models))
    stop("models must contain unique dataset or model names.")
  keys <- ifelse(endsWith(models, paste0(".", variable)), models, paste0(models, ".", variable))
  if (any(!keys %in% names(catalog)))
    stop("Unavailable model-variable pairs: ", paste(keys[!keys %in% names(catalog)], collapse = ", "),
         ". Inspect list_available = TRUE.")
  templates <- catalog[keys]
  if (product == "hindcast" && any(keys %in% c("CanCM4i.TMAX", "CanCM4i.TMIN")))
    stop("CanCM4i TMIN/TMAX hindcasts are blocked because the upstream catalogue reverses their variables.")
  if (any(grepl("{{PRESSURE}}", templates, fixed = TRUE))) {
    if (!is.numeric(pressure) || length(pressure) != 1L || !is.finite(pressure) || pressure <= 0)
      stop("A positive pressure level in hPa is required for this variable.")
  }
  if (is.null(pressure)) pressure <- 0
  if (!is.null(cookie_file) && (!is.character(cookie_file) || length(cookie_file) != 1L ||
      is.na(cookie_file) || !file.exists(cookie_file))) stop("cookie_file must be an existing cookie jar.")
  groups <- if (product == "forecast") as.list(sort(years)) else
    split(sort(years), cumsum(c(TRUE, diff(sort(years)) != 1)))
  area <- area[c("north", "west", "south", "east")]
  plan <- list()
  for (i in seq_along(keys)) for (run in groups) {
    span <- range(run)
    first <- span[1]; last <- span[2]
    if (product == "observations") {
      first <- first + floor((init_month - 1 + min(season$leads)) / 12)
      last <- last + floor((init_month - 1 + max(season$leads)) / 12)
    }
    values <- c(MONTH = month.abb[init_month], MONTH_NUMBER = init_month,
      FIRST = first, LAST = last, YEAR = span[1],
      LOW = min(season$leads) + 0.5, HIGH = max(season$leads) + 0.5,
      TARGET = season$label, DAYS = season$days, NMONTHS = length(season$leads),
      CENTER = season$center, PRESSURE = pressure,
      NORTH = area["north"], WEST = area["west"], SOUTH = area["south"], EAST = area["east"],
      M_AVERAGE = if (ensemble_mean) "%5BM%5D/average/" else "",
      M_OR_S = if (ensemble_mean) "%5BM%5D/average" else "S")
    names(values) <- sub("[.].*$", "", names(values))
    url <- sub("^http:", "https:", templates[[i]])
    for (nm in names(values)) url <- gsub(paste0("{{", nm, "}}"), values[[nm]], url, fixed = TRUE)
    if (grepl("[{}]", url) || !startsWith(url, "https://")) stop("Unresolved catalogue URL for ", keys[i])
    # Complete query identity in the name prevents collisions after source/config changes.
    legacy <- file.path(out_dir, paste0(product, "_", keys[i], "_", span[1], "-", span[2], "_", .wass2s_iri_url_id(url), ".nc"))
    file <- file.path(out_dir, .wass2s_iri_filename(variable,
      sub("[.][^.]+$", "", keys[i]), product, span, init_month, season$leads, url))
    plan[[length(plan) + 1L]] <- data.frame(model = models[i], phase = product,
      first_year = span[1], last_year = span[2], variable = variable,
      url = url, file = file, units = NA_character_, target = season$label,
      processing = "IRI seasonal catalogue", legacy_file = legacy, stringsAsFactors = FALSE)
  }
  plan <- do.call(rbind, plan)
  attr(plan, "legacy_files") <- plan$legacy_file
  plan$legacy_file <- NULL
  plan$status <- "planned"
  plan$error <- ""
  rownames(plan) <- NULL
  if (dry_run) return(plan)
  if (!requireNamespace("ncdf4", quietly = TRUE) || !requireNamespace("curl", quietly = TRUE))
    stop("Install optional packages 'ncdf4' and 'curl' for seasonal catalogue downloads.")
  if (!dir.exists(out_dir) && !dir.create(out_dir, recursive = TRUE)) stop("Cannot create output directory.")
  for (i in seq_len(nrow(plan))) {
    message("IRI ", product, ": ", plan$model[i], " ", variable)
    tryCatch({
    .wass2s_iri_catalog_fetch(plan$url[i], plan$file[i], refresh, timeout_sec, cookie_file, resolve,
                              attr(plan, "legacy_files")[i])
    nc <- ncdf4::nc_open(plan$file[i])
    data_variables <- .wass2s_iri_data_variables(nc)
    if (length(data_variables) != 1L) { ncdf4::nc_close(nc); stop("Expected one data variable in catalogue download.") }
    plan$variable[i] <- data_variables[1]
    units <- ncdf4::ncatt_get(nc, plan$variable[i], "units")
    plan$units[i] <- if (isTRUE(units$hasatt)) as.character(units$value) else NA_character_
    ncdf4::nc_close(nc)
    plan$status[i] <- "success"
    }, error = function(e) {
      if (on_error == "stop") stop(e)
      plan$status[i] <<- "failed"
      plan$error[i] <<- conditionMessage(e)
      warning("Skipping IRI ", product, " for ", plan$model[i], ": ",
              conditionMessage(e), call. = FALSE)
    })
  }
  invisible(plan)
}

.wass2s_iri_url_id <- function(url) {
  file <- tempfile()
  on.exit(unlink(file), add = TRUE)
  writeLines(url, file, useBytes = TRUE)
  unname(tools::md5sum(file))
}

.wass2s_iri_data_variables <- function(nc) {
  auxiliary <- c("S", "T", "Ti", "Tf", "X", "Y", "M", "L", "Z", "station",
                 "lat", "lon", "latitude", "longitude", "time", "time_bnds", "time_bounds")
  referenced <- unlist(lapply(names(nc$var), function(variable) {
    attrs <- ncdf4::ncatt_get(nc, variable)
    values <- unlist(attrs[intersect(names(attrs), c("bounds", "coordinates"))])
    if (length(values)) unlist(strsplit(paste(values, collapse = " "), " +")) else character()
  }), use.names = FALSE)
  setdiff(names(nc$var), union(auxiliary, referenced))
}

.wass2s_iri_catalog_fetch <- function(url, path, refresh, timeout_sec, cookie_file, resolve = NULL,
                                      legacy_path = NULL) {
  sidecar <- paste0(path, ".url")
  if (!refresh && !file.exists(path) && !is.null(legacy_path) &&
      file.exists(legacy_path) && file.exists(paste0(legacy_path, ".url")) &&
      identical(readLines(paste0(legacy_path, ".url"), warn = FALSE), url)) {
    if (!file.copy(legacy_path, path) || !file.copy(paste0(legacy_path, ".url"), sidecar))
      stop("Cannot reuse the existing IRI cache under its shorter filename.")
  }
  valid <- function(file) tryCatch({
    nc <- ncdf4::nc_open(file)
    on.exit(ncdf4::nc_close(nc))
    length(.wass2s_iri_data_variables(nc)) == 1L
  }, error = function(e) FALSE)
  if (!refresh && file.exists(path) && file.exists(sidecar) &&
      identical(readLines(sidecar, warn = FALSE), url) && valid(path)) return(invisible(path))
  tmp <- tempfile("iri-", tmpdir = dirname(path), fileext = ".nc")
  on.exit(unlink(tmp), add = TRUE)
  handle <- curl::new_handle()
  opts <- list(post = TRUE, postfields = "", followlocation = TRUE,
               timeout = timeout_sec, connecttimeout = min(30, timeout_sec))
  if (!is.null(cookie_file)) opts$cookiefile <- normalizePath(cookie_file, winslash = "/")
  if (!is.null(resolve)) opts$resolve <- .wass2s_iri_curl_resolve(resolve)
  do.call(curl::handle_setopt, c(list(handle = handle), opts))
  result <- curl::curl_fetch_disk(url, tmp, handle = handle)
  if (result$status_code >= 400) stop("IRI HTTP ", result$status_code, ". URL: ", url)
  if (!valid(tmp)) stop("IRI returned an invalid or non-single-variable NetCDF. Authentication may be required.")
  # Keep previous files until the replacement has been fully downloaded and validated.
  if (!file.copy(tmp, path, overwrite = TRUE)) stop("Cannot save IRI download.")
  writeLines(url, sidecar)
  invisible(path)
}

.wass2s_iri_filename <- function(variable, model, phase, years, init_month, leads, url) {
  period <- if (years[1] == years[2]) as.character(years[1]) else paste(years, collapse = "-")
  lead <- if (length(leads) == 1L) as.character(leads) else paste(range(leads), collapse = "-")
  product <- switch(phase, historical = "h", hindcast = "h", forecast = "f", observations = "o")
  paste0(variable, "_", model, "_", product, "_", period,
         sprintf("_i%02d_L", init_month), lead, "_", substr(.wass2s_iri_url_id(url), 1, 8), ".nc")
}
