#' Download regional seasonal-model precipitation fields from IRI
#'
#' Downloads archived monthly precipitation fields for NASA GEOS-S2S and
#' COLA-RSMAS CCSM4 using the IRI NMME variable prec. Values and units are
#' preserved from the source NetCDF. Monthly leads and members are retained
#' by default. A seasonal mean averages the source values over leads and
#' is not a conversion to accumulated seasonal rainfall.
#'
#' @param models Character vector containing NASA and/or CCSM4.
#' @inheritParams wass2s_download_sst
#' @return A data frame with model, phase, first_year, last_year, variable,
#'   url, file and units. With dry_run, units is NA. Successful downloads are
#'   cached with their exact query URL. Source availability can change.
#' @references
#' Giannini et al. (2020), Advances in the Lead Time of Sahel Rainfall
#' Prediction With the North American Multimodel Ensemble,
#' doi:10.1029/2020GL087341, supporting information (IRI prec queries).
#' @export
#' @examples
#' requests <- wass2s_download_prcp(
#'   models = "NASA", init_month = 9, years = 2020,
#'   lead_months = 1:3,
#'   area = c(north = 20, west = -20, south = 0, east = 40),
#'   dry_run = TRUE
#' )
wass2s_download_prcp <- function(models = c("NASA", "CCSM4"), init_month,
                                 years, lead_months, area,
                                 ensemble_mean = FALSE, seasonal_mean = FALSE,
                                 out_dir = "data/prcp", dry_run = FALSE,
                                 refresh = FALSE, timeout_sec = 600,
                                 resolve = NULL, on_error = c("continue", "stop"),
                                 force_download = FALSE) {
  refresh <- .wass2s_iri_force_download(refresh, force_download,
                                       !missing(refresh), !missing(force_download))
  on_error <- match.arg(on_error)
  wass2s_download_iri("PRCP", models, init_month, years, lead_months, area,
                       ensemble_mean, seasonal_mean, out_dir, dry_run, refresh, timeout_sec,
                       resolve = resolve, on_error = on_error)
}
