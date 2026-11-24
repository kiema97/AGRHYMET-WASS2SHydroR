.wass2s_download_iri_fields <- function(models, init_month, years, lead_months, area,
                                ensemble_mean = FALSE, seasonal_mean = FALSE,
                                out_dir = "data/sst", dry_run = FALSE,
                                refresh = FALSE, timeout_sec = 600, registry, field) {
  if (!is.character(models) || !length(models) || anyNA(models) ||
      anyDuplicated(models) || !all(models %in% names(registry)))
    stop("Choose unique model names from: ", paste(names(registry), collapse = ", "))
  .wass2s_iri_validate_fields(init_month, years, lead_months, area, ensemble_mean,
                              seasonal_mean, out_dir, dry_run, refresh, timeout_sec)
  coord <- function(value, negative, positive)
    paste0(format(abs(value), scientific = FALSE, trim = TRUE, decimal.mark = "."),
           ifelse(value < 0, negative, positive))
  xy <- c(X = paste0("X/%28", coord(area["west"], "W", "E"), "%29/%28",
                    coord(area["east"], "W", "E"), "%29/RANGEEDGES"),
          Y = paste0("Y/%28", coord(area["south"], "S", "N"), "%29/%28",
                    coord(area["north"], "S", "N"), "%29/RANGEEDGES"))
  tag <- paste(c(sprintf("init%02d", init_month),
                 paste0("L", range(lead_months)),
                 coord(area, "m", "p"), if (ensemble_mean) "Mmean" else "Mmembers",
                 if (seasonal_mean) "Lmean" else "Lmonthly"), collapse = "_")
  requests <- list()
  legacy_files <- character()
  for (model in models) {
    covered <- integer()
    for (i in seq_along(registry[[model]])) {
      url <- .wass2s_iri_normalize_averages(registry[[model]][i])
      pattern <- "/S/%280000%201%20[{]XXX[}]%20([0-9]{4})-([0-9]{4}|[{]YYYY[}])(?:%20)?%29/VALUES"
      archive <- regmatches(url, regexec(pattern, url, perl = TRUE))[[1]]
      if (length(archive) != 3L) stop("Invalid IRI archive template for ", model)
      last <- if (archive[3] == "{YYYY}") max(years) else as.integer(archive[3])
      selected <- sort(years[years >= as.integer(archive[2]) & years <= last])
      if (!length(selected)) next
      covered <- union(covered, selected)
      phase <- c("historical", "forecast")[i]
      for (axis in names(xy))
        url <- sub(paste0(axis, "/[^/]+/[^/]+/RANGEEDGES"), xy[[axis]], url)
      url <- gsub("{Leadi}", as.character(min(lead_months) + 0.5), url, fixed = TRUE)
      url <- gsub("{Leadf}", as.character(max(lead_months) + 0.5), url, fixed = TRUE)
      if (!ensemble_mean) url <- sub("/%5BM%5D/average", "", url, fixed = TRUE)
      if (!seasonal_mean) url <- sub("/%5BL%5D/average", "", url, fixed = TRUE)
      variable <- sub(".*[/][.]([^/]+)[/].*", "\\1", url)
      for (run in split(selected, cumsum(c(TRUE, diff(selected) != 1)))) {
        span <- range(run)
        time <- sprintf("/S/%%280000%%201%%20%s%%20%d-%d%%29/VALUES",
                        month.abb[init_month], span[1], span[2])
        legacy <- file.path(out_dir, sprintf(paste0(if (field == "SST") "" else paste0(field, "_"), "%s_%s_%d-%d_%s.nc"),
                                          model, phase, span[1], span[2], tag))
        query <- sub(pattern, time, url, perl = TRUE)
        file <- file.path(out_dir, .wass2s_iri_filename(field, model, phase, span,
                                                       init_month, lead_months, query))
        canonical <- .wass2s_iri_model_identity(model)
        if (canonical != model && !file.exists(legacy)) {
          previous <- file.path(out_dir, .wass2s_iri_filename(field, canonical, phase, span,
            init_month, lead_months, query))
          if (!file.exists(previous)) previous <- file.path(out_dir,
            sub(model, canonical, basename(legacy), fixed = TRUE))
          if (file.exists(previous)) legacy <- previous
        }
        legacy_files <- c(legacy_files, legacy)
        requests[[length(requests) + 1L]] <- data.frame(
          model = model, phase = phase, first_year = span[1], last_year = span[2],
          variable = variable, url = query, file = file)
      }
    }
    missing <- setdiff(years, covered)
    if (length(missing))
      warning("Years outside the configured archives for ", model, ": ",
              paste(sort(missing), collapse = ", "), call. = FALSE)
  }
  if (!length(requests)) stop("No requested years match the configured archives.")
  plan <- do.call(rbind, requests)
  attr(plan, "legacy_files") <- legacy_files
  plan
}

.wass2s_iri_validate_fields <- function(init_month, years, lead_months, area, ensemble_mean,
                                         seasonal_mean, out_dir, dry_run, refresh, timeout_sec) {
  if (!is.numeric(init_month) || length(init_month) != 1L ||
      !init_month %in% 1:12) stop("init_month must be in 1:12.")
  .wass2s_sst_years(years, "years")
  if (any(years < 1000 | years > 9999)) stop("years must contain four-digit years.")
  if (!is.numeric(lead_months) || !length(lead_months) ||
      !all(lead_months %in% 0:11) || any(diff(lead_months) != 1))
    stop("lead_months must be consecutive integers in 0:11.")
  bounds <- c("north", "west", "south", "east")
  if (!is.numeric(area) || length(area) != 4L || !setequal(names(area), bounds) ||
      any(!is.finite(area))) stop("area must contain north, west, south and east.")
  area <- area[bounds]
  if (any(abs(area[c("north", "south")]) > 90) ||
      any(abs(area[c("west", "east")]) > 180) ||
      area["south"] >= area["north"] || area["west"] >= area["east"])
    stop("Invalid geographic bounds.")
  for (flag in list(ensemble_mean, seasonal_mean, dry_run, refresh))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
      stop("Flags must be TRUE or FALSE.")
  if (!is.character(out_dir) || length(out_dir) != 1L || is.na(out_dir) || !nzchar(out_dir))
    stop("out_dir must be a nonempty path.")
  if (!is.numeric(timeout_sec) || length(timeout_sec) != 1L ||
      !is.finite(timeout_sec) || timeout_sec <= 0) stop("Invalid timeout_sec.")

  invisible(NULL)
}
