# Source identity is separate from the identifier displayed to users.
.wass2s_iri_model_identity <- function(x) {
  aliases <- c(GEOSS2S = "NASA", CanSIPSIC4 = "CanSIP", SPEAR = "GFDLS")
  hit <- x %in% names(aliases)
  x[hit] <- unname(aliases[x[hit]])
  x
}

# Raw requests retain native units and all members/leads unless averaging is requested.
.wass2s_iri_raw_sources <- function(variable, init_month, final_year) {
  if (!variable %in% c("SST", "PRCP")) return(list())
  legacy <- .wass2s_sst_sources()
  if (variable == "PRCP") {
    legacy <- lapply(legacy, function(urls) vapply(urls, function(url) {
      field <- if (grepl("/.NMME/", url, fixed = TRUE)) "prec" else "prcp"
      gsub("/[.]sst(_regridded)?/", paste0("/.", field, "/"), url)
    }, character(1), USE.NAMES = FALSE))
  }
  catalog <- .wass2s_iri_pycpt_sources()
  keys <- intersect(names(catalog$hindcasts), names(catalog$forecasts))
  keys <- keys[endsWith(keys, paste0(".", variable))]
  periods <- .wass2s_iri_archive_periods()
  if (variable == "PRCP") legacy$CFSv2 <- NULL
  for (key in keys) {
    model <- sub(paste0("[.]", variable, "$"), "", key)
    if (model %in% names(legacy)) next
    canonical <- .wass2s_iri_model_identity(model)
    if (canonical %in% names(legacy)) {
      legacy[[model]] <- legacy[[canonical]]
      next
    }
    dates <- periods[[model]]
    if (is.null(dates) && model %in% c("SEAS51b", "SEAS51c")) dates <- periods$SEAS51
    if (is.null(dates)) next
    roots <- vapply(c(catalog$hindcasts[[key]], catalog$forecasts[[key]]), function(url) {
      pattern <- if (variable == "SST") "/[.](sst_regridded|sst|tos)/" else "/[.](prec|prcp)/"
      match <- regexpr(pattern, url)
      if (match[1] < 0) stop("Missing raw dataset in catalogue: ", key)
      substr(url, 1, match[1] + attr(match, "match.length") - 1L)
    }, character(1))
    if (model == "SEAS51c") {
      roots[1] <- sub("/.appended/", "/.hindcast/", roots[1], fixed = TRUE)
      roots[2] <- sub("/.appended/", "/.forecast/", roots[2], fixed = TRUE)
    }
    start <- as.integer(substr(dates[c(1,3)], 1, 4))
    start[2] <- start[2] + as.integer(as.integer(substr(dates[3],6,7)) > init_month)
    end <- as.integer(substr(dates[c(2,4)],1,4))
    finite_end <- !is.na(end)
    end[finite_end] <- end[finite_end] - as.integer(as.integer(substr(dates[c(2,4)][finite_end],6,7)) < init_month)
    end[is.na(end)] <- final_year
    if (is.na(dates[2]) && start[2] > start[1]) end[1] <- min(end[1], start[2]-1L)
    # Appended templates select the first (historical) root; separate forecast roots
    # are used for the forecast phase, avoiding mixing ensemble definitions.
    if (grepl("appendstream", catalog$hindcasts[[key]], fixed = TRUE)) end[1] <- min(end[1], start[2]-1L)
    urls <- vapply(1:2, function(i) paste0(roots[i],
      "X/%280E%29/%28359E%29/RANGEEDGES/L/%28{Leadi}%29/%28{Leadf}%29/RANGEEDGES/",
      "Y/%2840S%29/%2840N%29/RANGEEDGES/S/%280000%201%20{XXX}%20",
      start[i], "-", end[i], "%29/VALUES/%5BM%5D/average/%5BL%5D/average/-9999/setmissing_value/data.nc"), character(1))
    legacy[[model]] <- urls
  }
  legacy
}
