#' Download regional SST fields from IRI
#'
#' Downloads model SST on its archived grid and in its original units.
#' By default, each monthly lead and ensemble member is retained.
#'
#' @param models Model names supported by [wass2s_download_sst_indices()].
#' @param init_month Initialization month, from 1 to 12.
#' @param years Initialization years. Requested years are intersected with the
#'   configured historical and forecast archive ranges for each model.
#' @param lead_months Consecutive integer leads in 0:11. Zero is the
#'   initialization month. Available leads depend on the archive.
#' @param area Named numeric bounding box with north, west, south and east.
#'   Latitudes are in [-90, 90] and longitudes in [-180, 180].
#'   West must be less than east.
#' @param ensemble_mean Average the available ensemble members.
#' @param seasonal_mean Average the selected monthly leads.
#' @param out_dir Destination directory.
#' @param dry_run Return the request plan without accessing the network or disk.
#' @param refresh Download again even if a matching file already exists.
#' @param timeout_sec Minimum download timeout in seconds.
#' @param resolve Optional DNS mapping. See [wass2s_download_iri()].
#' @param on_error Continue after failures or stop. See [wass2s_download_iri()].
#' @param force_download Force source downloads. See [wass2s_download_iri()].
#' @return A data frame with model, archive phase, year bounds, URL and file.
#'   Files are separated by model, archive phase and contiguous year range.
#'   Configured archive ranges do not guarantee live availability.
#' @export
wass2s_download_sst <- function(models, init_month, years, lead_months, area,
                                ensemble_mean = FALSE, seasonal_mean = FALSE,
                                out_dir = "data/sst", dry_run = FALSE,
                                refresh = FALSE, timeout_sec = 600,
                                resolve = NULL, on_error = c("continue", "stop"),
                                force_download = FALSE) {
  refresh <- .wass2s_iri_force_download(refresh, force_download,
                                       !missing(refresh), !missing(force_download))
  on_error <- match.arg(on_error)
  wass2s_download_iri("SST", models, init_month, years, lead_months, area,
                       ensemble_mean, seasonal_mean, out_dir, dry_run, refresh, timeout_sec,
                       resolve = resolve, on_error = on_error)
}
