###############################################################################
## CLIMATE: ANTCLIMNOW ANTARCTIC CLIMATE INDICATORS (ACI) ####
###############################################################################

#' Trend lines of the AntClimNow Antarctic Climate Indicators
#'
#' Downloads the monthly Antarctic Climate Indicators (ACI) from the private
#' AntClimNow GitHub repository (\code{TomBracegirdle/antclimnow_aci}) and
#' draws one trend-line figure per indicator: the smoothed series (dark blue)
#' on top of the raw monthly anomalies (light blue). The six indicators are
#' the Marshall SAM index, surface air temperature (ERA5), atmospheric rivers
#' (IVT method), and Southern Ocean heat content, surface salinity and sea
#' surface temperature.
#'
#' @param token Character. A GitHub personal access token (PAT) with read
#'   access to the repository's contents. Defaults to the \code{GITHUB_PAT}
#'   environment variable; see \emph{Details}.
#' @param cache_dir Character. Directory where the downloaded NetCDF files are
#'   cached, so that each file is only fetched once. Created if it does not
#'   exist. Defaults to \code{"aci_nc"}.
#'
#' @return A named list of [ggplot2::ggplot] objects, one per indicator (the
#'   names are the figure titles), in the order listed above.
#'
#' @details The repository is private, so downloads need a GitHub personal
#'   access token. Create one at GitHub > Settings > Developer settings >
#'   Personal access tokens (fine-grained: select the \code{antclimnow_aci}
#'   repository and the permission \dQuote{Contents: Read}) and save it once
#'   with \code{usethis::edit_r_environ()} as
#'   \code{GITHUB_PAT=your_token_here}, then restart R. Never write the token
#'   in a script.
#'
#'   Dates are built from the \code{year} and \code{month_number} variables of
#'   each file, because the time units differ between files. The x-axis starts
#'   at the 5-year mark at or before the first observation and has a tick
#'   every 5 years. Figure titles and y-axis labels are defined inside the
#'   function and can be edited there to match the official ACI figures.
#'
#' @seealso [theme_antarctic()]
#'
#' @examples
#' \dontrun{
#' aci_plots <- antclimnow_trendlines()
#' aci_plots[["Southern Ocean surface temperature"]]
#'
#' for (i in seq_along(aci_plots)) {
#'   ggplot2::ggsave(paste0("aci_", i, ".png"), aci_plots[[i]],
#'                   width = 8, height = 4, dpi = 300)
#' }
#' }
#'
#' @export
antclimnow_trendlines <- function(token     = Sys.getenv("GITHUB_PAT"),
                                  cache_dir = "aci_nc") {

  if (!nzchar(token)) {
    stop("No GitHub token found. Save a personal access token as GITHUB_PAT ",
         "(usethis::edit_r_environ()) or pass it via `token`.", call. = FALSE)
  }

  api <- "https://api.github.com/repos/TomBracegirdle/antclimnow_aci/contents/t_srs/data4figs/"
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

  # One row per figure. Edit `title` and `ylab` to match the ACI figures.
  # The raw file name is the smoothed one without "_sm".
  indicators <- tibble::tribble(
    ~title,                                     ~ylab,       ~smooth,
    "Marshall SAM index monthly",               "SAM index", "aci_SAM_marshall_sm_monthly_anom_v2.0.nc",
    "Surface Air Temperature Monthly Anomaly",  "\u00B0C", "aci_t2m_ERA5_sm_monthly_anom_v2.0.nc",
    "Atmospheric rivers (IVT method) monthly",  "Anomaly",   "aci_AR_ant_IVT_sm_monthly_anom_v2.0.nc",
    "Southern Ocean heat content anomaly",      "Anomaly",   "aci_Southern_Ocean_HTC_sm_monthly_anom_v2.0.nc",
    "Southern Ocean surface salinity",          "Anomaly",   "aci_Southern_Ocean_SSS_sm_monthly_anom_v2.0.nc",
    "Southern Ocean surface temperature",       "Anomaly",   "aci_Southern_Ocean_SST_sm_monthly_anom_v2.0.nc"
  ) |>
    dplyr::mutate(raw = sub("_sm_", "_", .data$smooth))

  # Legend labels and colours
  line_labels  <- c(raw = "Monthly anomaly", smooth = "Smoothed")
  line_colours <- c(raw = "lightblue",       smooth = "darkblue")

  # ── Download (cached) ──────────────────────────────────────────────────────
  download_nc <- function(f) {
    dest <- file.path(cache_dir, f)
    if (!file.exists(dest)) {
      message("  Downloading ", f, "...")
      tryCatch(
        utils::download.file(paste0(api, f), dest, mode = "wb", quiet = TRUE,
                             method = "libcurl",
                             headers = c(Authorization = paste("Bearer", token),
                                         Accept = "application/vnd.github.raw+json")),
        error = function(e) {
          unlink(dest)   # do not keep a partial/empty file in the cache
          stop("Could not download ", f, ": ", conditionMessage(e), call. = FALSE)
        }
      )
    }
  }
  purrr::walk(c(indicators$smooth, indicators$raw), download_nc)

  # ── Read ───────────────────────────────────────────────────────────────────
  read_aci <- function(f) {
    nc <- ncdf4::nc_open(file.path(cache_dir, f))
    on.exit(ncdf4::nc_close(nc))

    var <- names(nc$var)[1]   # first variable is the indicator

    # Time units differ between files, so build dates from year and month_number
    tibble::tibble(
      date  = as.Date(sprintf("%d-%02d-01",
                              as.integer(ncdf4::ncvar_get(nc, "year")),
                              as.integer(ncdf4::ncvar_get(nc, "month_number")))),
      value = as.vector(ncdf4::ncvar_get(nc, var))
    )
  }

  read_pair <- function(smooth, raw) {
    dplyr::bind_rows(raw = read_aci(raw),
                     smooth = read_aci(smooth),
                     .id = "type")
  }

  aci <- indicators |>
    dplyr::mutate(data = purrr::map2(.data$smooth, .data$raw, read_pair)) |>
    dplyr::select(dplyr::all_of(c("title", "ylab", "data"))) |>
    tidyr::unnest(cols = "data") |>
    dplyr::mutate(type = factor(.data$type, levels = names(line_labels)))

  # ── One figure per indicator, smoothed (dark) over raw (light) ─────────────
  plot_aci <- function(d) {
    min_d <- min(d$date)
    max_d <- max(d$date)

    min_year_5 <- (as.integer(format(min_d, "%Y")) %/% 5) * 5
    min_limit  <- as.Date(paste0(min_year_5, "-01-01"))

    ggplot2::ggplot(d, ggplot2::aes(.data$date, .data$value, colour = .data$type)) +
      ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
      ggplot2::geom_line() +
      ggplot2::scale_colour_manual(values = line_colours, labels = line_labels) +
      ggplot2::labs(title = d$title[1], x = "Year", y = d$ylab[1], colour = NULL) +
      ggplot2::scale_x_date(
        limits      = c(min_limit, max_d),
        breaks      = seq(min_limit, max_d, by = "5 years"),
        date_labels = "%Y") +
      theme_antarctic()
  }

  plots <- purrr::map(indicators$title, function(ttl) {
    plot_aci(dplyr::filter(aci, .data$title == ttl))
  })
  purrr::set_names(plots, indicators$title)
}