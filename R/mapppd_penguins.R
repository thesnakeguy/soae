###############################################################################
## PENGUINS: MAPPPD (MAPPING APPLICATION FOR PENGUIN POPULATIONS AND
##           PROJECTED DYNAMICS) ####
###############################################################################

# =============================================================================
# 1. DATA FETCHING
# =============================================================================

#' Download and prepare the MAPPPD penguin census data
#'
#' Downloads the full MAPPPD (Mapping Application for Penguin Populations and
#' Projected Dynamics) count database from \url{https://www.penguinmap.com},
#' keeps the sites that were monitored consistently since \code{year_start},
#' and aggregates the counts to one row per site x species x year x count
#' type. The result is the input for all other \code{penguins_*()} and
#' [penguin_nest_gam()] functions.
#'
#' @param coverage_threshold Numeric between 0 and 1. A site x species
#'   combination is retained when it has been surveyed in more than
#'   \code{(current year - year_start) * coverage_threshold} distinct years
#'   since \code{year_start}. Defaults to \code{0.5} (surveyed in more than
#'   half of the years).
#' @param year_start Integer. First year (inclusive) considered when judging
#'   how well a site has been monitored, and the first year kept in the
#'   output. Defaults to \code{2000}.
#'
#' @return A tibble, from \code{year_start} onwards, with one row per site x
#'   species x year x count type and
#'   the columns \code{cammlr_region}, \code{site_name}, \code{site_id},
#'   \code{species}, \code{year}, \code{count_type},
#'   \code{longitude_epsg_4326}, \code{latitude_epsg_4326},
#'   \code{mean_count} and \code{max_count} (mean and maximum count when a
#'   site was visited more than once in a year) and \code{n_obs} (number of
#'   counts that year).
#'
#' @details The MAPPPD file is downloaded on every call (it is not cached),
#'   so an internet connection is required. Species are derived from the
#'   \code{common_name} column; counts of species other than the three
#'   pygoscelid penguins (Adelie, Chinstrap, Gentoo) are kept when the site
#'   meets the coverage threshold.
#'
#'   Data source: Humphries et al. (2017). MAPPPD: data and tools for dynamic
#'   management and decision support. \emph{Polar Record}, 53(2), 160--166.
#'   \doi{10.1017/S0032247417000055}.
#'
#' @seealso [penguins_bubble_map()], [penguin_nest_gam()],
#'   [penguins_mixed_model_table()], [penguins_mixed_model_graph()]
#'
#' @examples
#' \dontrun{
#' annual_census <- penguins_get_mapppd_data()
#' annual_census <- penguins_get_mapppd_data(coverage_threshold = 0.7,
#'                                           year_start = 2010)
#' }
#'
#' @export
penguins_get_mapppd_data <- function(coverage_threshold = 0.5,
                                     year_start = 2000) {

  if (!is.numeric(coverage_threshold) || length(coverage_threshold) != 1 ||
      coverage_threshold < 0 || coverage_threshold > 1) {
    stop("`coverage_threshold` must be a single number between 0 and 1.", call. = FALSE)
  }
  current_year <- as.numeric(format(Sys.Date(), "%Y"))
  if (!is.numeric(year_start) || length(year_start) != 1 || year_start >= current_year) {
    stop("`year_start` must be a single year before ", current_year, ".", call. = FALSE)
  }

  # ── Download ───────────────────────────────────────────────────────────────
  csv_file <- tempfile(fileext = ".csv")
  on.exit(unlink(csv_file), add = TRUE)

  old_opts <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(old_opts), add = TRUE)

  message("  Downloading MAPPPD count data...")
  utils::download.file("https://www.penguinmap.com/mapppd/DownloadAll",
                       csv_file, mode = "wb", quiet = TRUE)
  pengs_raw <- readr::read_csv(csv_file, show_col_types = FALSE)

  # ── Filter and clean ───────────────────────────────────────────────────────
  pengs_clean <- pengs_raw |>
    dplyr::mutate(species = dplyr::case_when(
      stringr::str_detect(.data$common_name, "adelie")           ~ "Adelie",
      stringr::str_detect(.data$common_name, "chinstrap")        ~ "Chinstrap",
      stringr::str_detect(.data$common_name, "gentoo")           ~ "Gentoo",
      stringr::str_detect(.data$common_name, "macaroni penguin") ~ "Macaroni penguin",
      stringr::str_detect(.data$common_name, "king penguin")     ~ "King penguin",
      stringr::str_detect(.data$common_name, "emperor penguin")  ~ "Emperor penguin"
    ))

  # ── Focus on well-monitored sites since `year_start` ───────────────────────
  n_yrs_req <- (current_year - year_start) * coverage_threshold

  well_monitored_summary <- pengs_clean |>
    dplyr::filter(.data$year >= year_start) |>
    dplyr::group_by(.data$cammlr_region, .data$site_name, .data$species) |>
    dplyr::summarise(
      n_years    = dplyr::n_distinct(.data$year),
      first_year = min(.data$year),
      last_year  = max(.data$year),
      year_span  = .data$last_year - .data$first_year + 1,
      coverage   = .data$n_years / .data$year_span,   # proportion of years monitored
      .groups = "drop"
    ) |>
    dplyr::filter(.data$n_years > n_yrs_req) |>
    dplyr::arrange(dplyr::desc(.data$n_years))

  if (nrow(well_monitored_summary) == 0) {
    stop("No site meets the coverage criteria. Lower `coverage_threshold` ",
         "or move `year_start` closer to the present.", call. = FALSE)
  }

  # Join back to get the analysis dataset
  pengs_analysis <- pengs_clean |>
    dplyr::right_join(well_monitored_summary,
                      by = c("cammlr_region", "site_name", "species"))

  # ── Aggregate to site-year-species level (in case a site was visited twice
  #    in one year), from `year_start` onwards. A year with only missing
  #    counts gives NA rather than -Inf.
  pengs_yearly <- pengs_analysis |>
    dplyr::filter(.data$year >= year_start) |>
    dplyr::group_by(.data$cammlr_region, .data$site_name, .data$site_id,
                    .data$species, .data$year, .data$count_type,
                    .data$longitude_epsg_4326, .data$latitude_epsg_4326) |>
    dplyr::summarise(
      mean_count = mean(.data$penguin_count, na.rm = TRUE),
      max_count  = if (all(is.na(.data$penguin_count))) NA_real_
                   else max(.data$penguin_count, na.rm = TRUE),
      n_obs      = dplyr::n(),
      .groups = "drop"
    )

  message(glue::glue(
    "  {dplyr::n_distinct(pengs_yearly$site_id)} sites retained ",
    "({min(pengs_yearly$year)}\u2013{max(pengs_yearly$year)})."
  ))

  pengs_yearly
}


# =============================================================================
# 2. BUBBLE MAP
# =============================================================================

#' Bubble map of penguin population size and trend
#'
#' Maps every monitored site as a bubble on a South Polar Stereographic
#' (EPSG:3031) map of Antarctica. One column of panels is drawn per species
#' and one row per count type. Bubble area shows the latest population size
#' and bubble colour shows the trend (slope of a linear regression of the
#' count on year; red = decline, blue = increase).
#'
#' @param annual_census_data Data frame. Output of
#'   [penguins_get_mapppd_data()].
#' @param year_start Integer. Only census years from \code{year_start}
#'   onwards (inclusive) are used to estimate the trend and the latest count.
#'   Defaults to \code{2000}.
#'
#' @return A [patchwork::patchwork-package] object with one column per
#'   species and a shared legend. Print it or pass it to [ggplot2::ggsave()].
#'
#' @details Bubble size and trend colour are capped at the 95th percentile
#'   across all sites so that a few very large colonies do not dominate the
#'   scales. The map extent of each species is set from the sites of that
#'   species. Years without a count (\code{NaN}) are ignored.
#'
#' @seealso [penguins_get_mapppd_data()]
#'
#' @examples
#' \dontrun{
#' annual_census <- penguins_get_mapppd_data()
#' final_plot <- penguins_bubble_map(annual_census, year_start = 2000)
#' print(final_plot)
#' ggplot2::ggsave("Penguin_bubble_map.svg", final_plot,
#'                 width = 20, height = 12, dpi = 300)
#' }
#'
#' @export
penguins_bubble_map <- function(annual_census_data, year_start = 2000) {

  bubble_data <- annual_census_data |>
    dplyr::filter(.data$year >= year_start, !is.na(.data$mean_count))

  if (nrow(bubble_data) == 0) {
    stop("No census data from ", year_start, " onwards.", call. = FALSE)
  }

  # ── Trends + latest population size ────────────────────────────────────────
  trend_data <- bubble_data |>
    dplyr::group_by(.data$site_id, .data$site_name,
                    .data$longitude_epsg_4326, .data$latitude_epsg_4326,
                    .data$species, .data$count_type) |>
    dplyr::summarise(
      slope        = stats::coef(stats::lm(mean_count ~ year))[[2]],
      intercept    = stats::coef(stats::lm(mean_count ~ year))[[1]],
      latest_count = .data$mean_count[which.max(.data$year)],
      .groups = "drop"
    ) |>
    dplyr::mutate(
      longitude_epsg_4326 = as.numeric(.data$longitude_epsg_4326),
      latitude_epsg_4326  = as.numeric(.data$latitude_epsg_4326)
    )

  last_year <- max(bubble_data$year)

  trend_data_sf <- sf::st_as_sf(
    trend_data,
    coords = c("longitude_epsg_4326", "latitude_epsg_4326"),
    crs    = 4326
  ) |>
    sf::st_transform(crs = 3031)

  antarctica <- rnaturalearth::ne_countries(
    continent   = "Antarctica",
    returnclass = "sf",
    scale       = "medium"
  ) |>
    sf::st_transform(crs = 3031)

  # ── Scale limits (capped at the 95th percentile) ───────────────────────────
  size_cap    <- stats::quantile(trend_data_sf$latest_count, 0.95, na.rm = TRUE)
  size_limits <- c(0, size_cap)

  slope_cap    <- stats::quantile(abs(trend_data_sf$slope), 0.95, na.rm = TRUE)
  slope_limits <- c(-slope_cap, slope_cap)   # symmetric around 0

  species_list <- sort(unique(trend_data_sf$species))

  # ── Square map extent around the sites of one species ──────────────────────
  get_species_extent <- function(sp, pad_frac = 0.35, min_half_extent = 400000) {
    sub <- dplyr::filter(trend_data_sf, .data$species == sp)
    bb  <- sf::st_bbox(sub)

    half_x <- max((bb["xmax"] - bb["xmin"]) / 2, min_half_extent)
    half_y <- max((bb["ymax"] - bb["ymin"]) / 2, min_half_extent)
    cx <- mean(c(bb["xmin"], bb["xmax"]))
    cy <- mean(c(bb["ymin"], bb["ymax"]))

    # Make it square (so coord_sf doesn't distort) using the larger half-extent,
    # then pad by pad_frac for breathing room around the outermost points.
    half <- max(half_x, half_y) * (1 + pad_frac)

    list(
      xlim = c(cx - half, cx + half),
      ylim = c(cy - half, cy + half)
    )
  }

  # ── One column (a stack of count_type panels) per species ──────────────────
  make_species_column <- function(sp) {
    ext <- get_species_extent(sp)
    sub <- dplyr::filter(trend_data_sf, .data$species == sp)

    ggplot2::ggplot() +
      ggplot2::geom_sf(data = antarctica, fill = "grey88", colour = "grey50",
                       linewidth = 0.2) +
      ggplot2::geom_sf(
        data = sub,
        ggplot2::aes(size = .data$latest_count, fill = .data$slope),
        shape = 21, colour = "black", stroke = 0.3, alpha = 0.85
      ) +
      ggplot2::scale_size_area(
        max_size = 14,
        limits   = size_limits,
        oob      = scales::squish,
        labels   = function(x) ifelse(x >= size_cap,
                                      paste0(scales::comma(x), "+"),
                                      scales::comma(x)),
        name     = "Population size\n(latest count, capped at 95th pct)"
      ) +
      ggplot2::scale_fill_gradient2(
        low = "red", mid = "grey90", high = "blue",
        midpoint = 0, limits = slope_limits,
        oob  = scales::squish,
        name = "Trend (slope,\ncapped at 95th pct)"
      ) +
      ggplot2::coord_sf(crs = sf::st_crs(3031), xlim = ext$xlim, ylim = ext$ylim) +
      ggplot2::facet_wrap(~count_type, ncol = 1, strip.position = "right") +
      ggrepel::geom_text_repel(
        data = sub,
        ggplot2::aes(label = .data$site_name, geometry = .data$geometry),
        stat = "sf_coordinates",
        segment.color      = "grey60",
        min.segment.length = 1,
        max.overlaps       = 15,
        show.legend        = FALSE
      ) +
      ggplot2::labs(title = sp) +
      theme_antarctic() +
      ggplot2::theme(
        axis.title       = ggplot2::element_blank(),
        axis.text        = ggplot2::element_blank(),
        axis.ticks       = ggplot2::element_blank(),
        panel.grid       = ggplot2::element_line(colour = "grey93"),
        plot.title       = ggplot2::element_text(face = "bold", hjust = 0.5, size = 15),
        strip.text       = ggplot2::element_text(face = "bold")
      )
  }

  species_plots <- lapply(species_list, make_species_column)

  # ── Assemble with patchwork ────────────────────────────────────────────────
  patchwork::wrap_plots(species_plots, nrow = 1) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title = paste0("Penguin count bubble map - trend ", year_start,
                     " until ", last_year),
      theme = ggplot2::theme(
        plot.title      = ggplot2::element_text(size = 20, face = "bold"),
        legend.position = "right"
      )
    )
}


# =============================================================================
# 3. SITE-LEVEL TRAJECTORIES (GAM)
# =============================================================================

#' Site-level nest-count trajectories fitted with GAMs
#'
#' Fits one generalised additive model (GAM) per site and species to the nest
#' counts and plots the raw counts together with the fitted smooth and its 95%
#' band, one panel per site and one block of panels per species. Each panel
#' label carries the average compound % change per year implied by the smooth,
#' and the colour shows whether that change is clearly positive, clearly
#' negative or neither.
#'
#' @param annual_census_data Data frame. Output of
#'   [penguins_get_mapppd_data()]. All years in this data frame are used.
#' @param min_years Integer. Sites surveyed in fewer distinct years than this
#'   are not modelled. Must be at least 4. Defaults to \code{6}.
#' @param k_max Integer. Upper limit of the basis dimension of the smooth.
#'   The basis dimension used for a site is \code{min(k_max, n_years - 1)};
#'   a low cap keeps curves sensible for short series. Must be at least 3.
#'   Defaults to \code{6}.
#' @param n_sim Integer. Number of posterior draws used to compute the 95%
#'   interval. Defaults to \code{2000}.
#'
#' @return A [patchwork::patchwork-package] object. Print it or pass it to
#'   [ggplot2::ggsave()].
#'
#' @details Only nest counts (\code{count_type == "nests"}) with a positive
#'   mean count are used. For each site the model is
#'   \code{log(mean_count) ~ s(year, k)} fitted with REML: the smooth lets the
#'   trajectory bend (crash/recovery, plateau, ...) while the log scale keeps
#'   it multiplicative. The % change per year is the average compound annual
#'   rate implied by the smooth between the first and last survey year. Its
#'   95% interval is obtained by posterior simulation of the GAM coefficients
#'   (including smoothing-parameter uncertainty), so it describes the smooth
#'   and not just a straight line. A trend is called \dQuote{Increasing} or
#'   \dQuote{Decreasing} when this interval excludes zero. Simulations use a
#'   fixed seed (\code{1}) per site for reproducible intervals; the random
#'   seed of your session is restored afterwards.
#'
#' @seealso [penguins_get_mapppd_data()], [penguins_mixed_model_table()]
#'
#' @importFrom mgcv s
#'
#' @examples
#' \dontrun{
#' annual_census <- penguins_get_mapppd_data()
#' site_plot <- penguin_nest_gam(annual_census)
#' print(site_plot)
#' ggplot2::ggsave("site_level_trends.png", site_plot,
#'                 width = 12, height = 14, dpi = 300)
#' }
#'
#' @export
penguin_nest_gam <- function(annual_census_data,
                             min_years = 6,
                             k_max     = 6,
                             n_sim     = 2000) {

  if (!is.numeric(min_years) || min_years < 4) {
    stop("`min_years` must be a number >= 4.", call. = FALSE)
  }
  if (!is.numeric(k_max) || k_max < 3) {
    stop("`k_max` must be a number >= 3.", call. = FALSE)
  }

  # The GAM simulations call set.seed(); leave the user's RNG state untouched.
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  } else {
    on.exit(
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
        rm(".Random.seed", envir = globalenv())
      },
      add = TRUE
    )
  }

  line_data <- annual_census_data |>
    dplyr::filter(!is.na(.data$mean_count), .data$mean_count > 0,
                  .data$count_type == "nests") |>
    dplyr::arrange(.data$species, .data$site_id, .data$year)

  # ── One GAM per site -> smooth trajectory + average % change per year ──────
  # Model: log(mean_count) ~ s(year, k), fitted with REML. The headline number
  # is the average compound annual rate implied by the smooth between the first
  # and last survey year: (exp((f(end) - f(start)) / n_years) - 1) * 100. Its
  # 95% interval comes from posterior simulation of the GAM coefficients.
  fit_site_gam <- function(d) {
    d <- dplyr::arrange(d, .data$year)
    k <- min(k_max, dplyr::n_distinct(d$year) - 1)
    m <- mgcv::gam(log(mean_count) ~ s(year, k = k), data = d, method = "REML")

    # predict on a complete yearly grid (interpolates across survey gaps)
    yrs     <- seq(min(d$year), max(d$year))
    Xp      <- stats::predict(m, data.frame(year = yrs), type = "lpmatrix")
    eta_hat <- as.numeric(Xp %*% stats::coef(m))          # smooth on log scale

    set.seed(1)
    beta <- MASS::mvrnorm(n_sim, stats::coef(m), stats::vcov(m, unconditional = TRUE))
    eta  <- Xp %*% t(beta)                                # years x draws (log scale)

    span       <- max(yrs) - min(yrs)
    rate_draws <- (exp((eta[length(yrs), ] - eta[1, ]) / span) - 1) * 100
    ci         <- stats::quantile(rate_draws, c(0.025, 0.975), names = FALSE)

    list(
      trend = tibble::tibble(
        pct_per_yr = (exp((eta_hat[length(yrs)] - eta_hat[1]) / span) - 1) * 100,
        lo         = ci[1],
        hi         = ci[2],
        edf        = summary(m)$edf   # ~1 = essentially linear; larger = more wiggly
      ),
      curve = tibble::tibble(
        year = yrs,
        fit  = exp(eta_hat),
        lo   = exp(apply(eta, 1, stats::quantile, 0.025)),
        hi   = exp(apply(eta, 1, stats::quantile, 0.975))
      )
    )
  }

  fits <- line_data |>
    dplyr::group_by(.data$species, .data$site_id, .data$site_name) |>
    dplyr::filter(dplyr::n_distinct(.data$year) >= min_years) |>
    tidyr::nest() |>
    dplyr::ungroup()

  if (nrow(fits) == 0) {
    stop("No site has nest counts in at least ", min_years, " years.", call. = FALSE)
  }

  fits <- dplyr::mutate(
    fits,
    fit = purrr::map(.data$data, fit_site_gam)
  )

  trend_tbl <- fits |>
    dplyr::mutate(trend = purrr::map(.data$fit, "trend")) |>
    dplyr::select(dplyr::all_of(c("species", "site_id", "site_name", "trend"))) |>
    tidyr::unnest(cols = "trend") |>
    dplyr::mutate(
      direction = dplyr::case_when(.data$lo > 0 ~ "Increasing",
                                   .data$hi < 0 ~ "Decreasing",
                                   TRUE         ~ "No clear trend"),
      direction = factor(.data$direction, c("Increasing", "No clear trend", "Decreasing")),
      panel     = paste0(.data$site_name, "\n", sprintf("%+.1f%%/yr", .data$pct_per_yr))
    )

  curve_tbl <- fits |>
    dplyr::mutate(curve = purrr::map(.data$fit, "curve")) |>
    dplyr::select(dplyr::all_of(c("species", "site_id", "site_name", "curve"))) |>
    tidyr::unnest(cols = "curve") |>
    dplyr::left_join(
      dplyr::select(trend_tbl, dplyr::all_of(c("species", "site_id", "direction", "panel"))),
      by = c("species", "site_id")
    )

  plot_data <- line_data |>
    dplyr::inner_join(
      dplyr::select(trend_tbl,
                    dplyr::all_of(c("species", "site_id", "direction", "panel", "pct_per_yr"))),
      by = c("species", "site_id")
    )

  dir_cols <- c("Increasing"     = "#1b9e77",
                "No clear trend" = "grey55",
                "Decreasing"     = "#d95f02")

  # ── One panel per site, own log y-axis, GAM smooth + 95% band ──────────────
  plot_species <- function(pts, crv, ncol = 4) {
    ggplot2::ggplot() +
      ggplot2::geom_line(data = pts, ggplot2::aes(.data$year, .data$mean_count),
                         colour = "grey75", linewidth = 0.4) +
      ggplot2::geom_ribbon(data = crv,
                           ggplot2::aes(.data$year, ymin = .data$lo, ymax = .data$hi,
                                        fill = .data$direction),
                           alpha = 0.18) +
      ggplot2::geom_line(data = crv,
                         ggplot2::aes(.data$year, .data$fit, colour = .data$direction),
                         linewidth = 0.9) +
      ggplot2::geom_point(data = pts, ggplot2::aes(.data$year, .data$mean_count),
                          colour = "grey25", size = 0.9) +
      ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = ncol, scales = "free_y") +
      ggplot2::scale_y_log10(
        labels = scales::label_number(scale_cut = scales::cut_short_scale()),
        breaks = scales::log_breaks(n = 3)
      ) +
      ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
      ggplot2::scale_colour_manual(values = dir_cols, drop = FALSE) +
      ggplot2::scale_fill_manual(values = dir_cols, drop = FALSE) +
      ggplot2::labs(title = unique(pts$species), x = NULL, y = NULL) +
      ggplot2::theme_minimal(base_size = 10) +
      ggplot2::theme(
        plot.title       = ggplot2::element_text(face = "bold", size = 12),
        strip.text       = ggplot2::element_text(hjust = 0, size = 8.5, lineheight = 1),
        panel.grid.minor = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_line(colour = "grey92"),
        legend.position  = "none"
      )
  }

  species_names <- unique(plot_data$species)
  ncol_panels   <- 4

  plots <- purrr::map(species_names, function(sp) {
    plot_species(dplyr::filter(plot_data, .data$species == sp),
                 dplyr::filter(curve_tbl, .data$species == sp),
                 ncol = ncol_panels)
  })
  heights <- purrr::map_dbl(species_names, function(sp) {
    ceiling(dplyr::n_distinct(dplyr::filter(plot_data, .data$species == sp)$site_id) /
              ncol_panels)
  })

  # ── Assemble with patchwork ────────────────────────────────────────────────
  patchwork::wrap_plots(plots, ncol = 1, heights = heights) +
    patchwork::plot_annotation(
      title    = "Nest-count trajectories by site",
      subtitle = paste0("Log-scaled y-axis (free per site); line = site-level GAM ",
                        "smooth with 95% band; panel label = average % change per year"),
      caption  = "Green = significant increase, orange = significant decrease, grey = no clear trend",
      theme    = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14))
    )
}


# =============================================================================
# 4. RECENT TRENDS: MIXED MODEL
# =============================================================================

#' Recent penguin population change: mixed-model table
#'
#' Compares the most recent \code{window_size} years of census data with the
#' \code{window_size} years before that, using a negative binomial mixed model
#' (\code{lme4::glmer.nb}) with site as a random intercept. One model is
#' fitted per CCAMLR region x species x count type, and the effect of the
#' recent period is summarised as a % change with a 95% confidence interval.
#'
#' @param annual_census_data Data frame. Output of
#'   [penguins_get_mapppd_data()].
#' @param window_size Integer. Number of years in each of the two compared
#'   windows. The recent window ends at the latest year with data; the
#'   historical window is the \code{window_size} years immediately before it.
#'   Defaults to \code{5}.
#'
#' @return A tibble with one row per fitted model and the columns
#'   \code{cammlr_region}, \code{species}, \code{count_type},
#'   \code{n_sites}, \code{n_obs_historical}, \code{n_obs_recent},
#'   \code{model} (the fitted \code{glmerMod}, as a list-column),
#'   \code{singular} (\code{TRUE} when a random-effect variance collapsed to
#'   ~0), \code{estimate}, \code{conf.low}, \code{conf.high}, \code{p.value}
#'   (log scale, recent vs historical), \code{pct_change}, \code{pct_lo},
#'   \code{pct_hi} (% change of a typical site), \code{pct_per_yr_equiv}
#'   (the same effect as a compound % per year, comparable with
#'   [penguin_nest_gam()]), \code{significant} (\code{p.value < 0.05}) and
#'   \code{direction} (\dQuote{Increasing}, \dQuote{No clear trend} or
#'   \dQuote{Decreasing}, from the 95% interval).
#'
#' @details The model is
#'   \code{max_count ~ period + (1 | site_id) + (1 | year_f)}, where
#'   \code{period} is \dQuote{historical} (reference) or \dQuote{recent}. The
#'   random year effect captures shared good and bad years and prevents
#'   over-narrow intervals. Only sites with data in both windows are used, and
#'   a region x species x count type needs at least 5 such sites to be
#'   modelled. Combinations whose model fails to converge are reported with a
#'   message and left out of the table. Confidence intervals are Wald
#'   intervals. Fitting can take a few minutes.
#'
#' @seealso [penguins_mixed_model_graph()], [penguins_get_mapppd_data()]
#'
#' @examples
#' \dontrun{
#' annual_census <- penguins_get_mapppd_data()
#' mm_tbl <- penguins_mixed_model_table(annual_census, window_size = 5)
#' print(dplyr::select(mm_tbl, -model), n = Inf)
#' }
#'
#' @export
penguins_mixed_model_table <- function(annual_census_data, window_size = 5) {

  if (!is.numeric(window_size) || length(window_size) != 1 ||
      window_size < 1 || window_size != round(window_size)) {
    stop("`window_size` must be a single positive whole number.", call. = FALSE)
  }

  # ── a. Parameterisation ────────────────────────────────────────────────────
  # Statistical test: the `window_size` most recent years vs the `window_size`
  # years before that (window midpoints are exactly `window_size` years apart)
  latest           <- max(annual_census_data$year[!is.na(annual_census_data$max_count)])
  recent_years     <- (latest - (window_size - 1)):latest
  historical_years <- (latest - (2 * window_size - 1)):(latest - window_size)

  # Options
  min_sites         <- 5     # random-effect variance is unreliable with very few sites
  paired_sites_only <- TRUE  # only sites with data in BOTH windows -> a true "change" estimate
  use_year_re       <- TRUE  # (1 | year): shared good/bad years; stops CIs being too narrow

  mm_data <- annual_census_data |>
    dplyr::filter(!is.na(.data$max_count),
                  .data$year %in% c(historical_years, recent_years)) |>
    dplyr::mutate(
      period = factor(dplyr::if_else(.data$year %in% recent_years, "recent", "historical"),
                      levels = c("historical", "recent")),   # explicit reference level
      year_f = factor(.data$year)
    )

  if (paired_sites_only) {
    mm_data <- mm_data |>
      dplyr::group_by(.data$cammlr_region, .data$species, .data$count_type, .data$site_id) |>
      dplyr::filter(dplyr::n_distinct(.data$period) == 2) |>
      dplyr::ungroup()
  }

  # ── b. Negative binomial mixed model per region x species x count_type ─────
  ctrl <- lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

  # a failed fit returns NULL instead of killing the whole pipeline
  fit_nb <- purrr::possibly(function(d) {
    if (use_year_re) {
      lme4::glmer.nb(max_count ~ period + (1 | site_id) + (1 | year_f),
                     data = d, control = ctrl)
    } else {
      lme4::glmer.nb(max_count ~ period + (1 | site_id), data = d, control = ctrl)
    }
  }, otherwise = NULL)

  mm_fits <- mm_data |>
    dplyr::group_by(.data$cammlr_region, .data$species, .data$count_type) |>
    tidyr::nest() |>
    dplyr::ungroup() |>
    dplyr::mutate(
      n_sites          = purrr::map_int(.data$data, \(d) dplyr::n_distinct(d$site_id)),
      n_obs_historical = purrr::map_int(.data$data, \(d) sum(d$period == "historical")),
      n_obs_recent     = purrr::map_int(.data$data, \(d) sum(d$period == "recent"))
    ) |>
    dplyr::filter(.data$n_sites >= min_sites)

  if (nrow(mm_fits) == 0) {
    stop("No region x species x count type has at least ", min_sites,
         " sites with data in both windows (", min(historical_years), "\u2013",
         max(historical_years), " and ", min(recent_years), "\u2013",
         max(recent_years), "). Try a different `window_size`.", call. = FALSE)
  }

  mm_fits <- dplyr::mutate(mm_fits, model = purrr::map(.data$data, fit_nb))

  failed <- dplyr::filter(mm_fits, purrr::map_lgl(.data$model, is.null))
  if (nrow(failed) > 0) {
    message("Models that failed to fit: ",
            paste0(failed$cammlr_region, " / ", failed$species, " / ",
                   failed$count_type, collapse = "; "))
  }

  # ── c. Summaries: % change + 95% CI, and the same effect as an annual rate ─
  mm_tbl <- mm_fits |>
    dplyr::filter(!purrr::map_lgl(.data$model, is.null)) |>
    dplyr::mutate(
      singular = purrr::map_lgl(.data$model, lme4::isSingular),  # TRUE = a random-effect variance collapsed to ~0
      est = purrr::map(.data$model, \(m) {
        broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE, conf.method = "Wald") |>
          dplyr::filter(.data$term == "periodrecent") |>
          dplyr::select(dplyr::all_of(c("estimate", "conf.low", "conf.high", "p.value")))
      })
    ) |>
    dplyr::select(-dplyr::all_of("data")) |>
    tidyr::unnest(cols = "est") |>
    dplyr::mutate(
      pct_change = (exp(.data$estimate)  - 1) * 100,   # recent vs historical, typical site
      pct_lo     = (exp(.data$conf.low)  - 1) * 100,
      pct_hi     = (exp(.data$conf.high) - 1) * 100,
      # same scale as the GAM figure (compound % per year)
      pct_per_yr_equiv = (exp(.data$estimate / window_size) - 1) * 100,
      significant = .data$p.value < 0.05,
      direction = dplyr::case_when(.data$pct_lo > 0 ~ "Increasing",
                                   .data$pct_hi < 0 ~ "Decreasing",
                                   TRUE             ~ "No clear trend"),
      direction = factor(.data$direction, c("Increasing", "No clear trend", "Decreasing"))
    )

  if (nrow(mm_tbl) == 0) {
    stop("All mixed models failed to fit.", call. = FALSE)
  }

  mm_tbl
}


#' Recent penguin population change: mixed-model figures
#'
#' Draws, for each CCAMLR region, the model-adjusted count of a typical site
#' in the historical and the recent window (with 95% confidence intervals),
#' faceted by species and count type. The % change is annotated next to the
#' recent estimate and flagged with \code{**} when significant (p < 0.05).
#'
#' @param annual_census_data Data frame. Output of
#'   [penguins_get_mapppd_data()].
#' @param window_size Integer. Number of years in each of the two compared
#'   windows. Defaults to \code{5}. See [penguins_mixed_model_table()].
#'
#' @return A named list of [ggplot2::ggplot] objects, one per CCAMLR region
#'   (the names are the region codes, e.g. \code{"48.1"}).
#'
#' @details The models are the same as in [penguins_mixed_model_table()] and
#'   are refitted by this function, so it takes as long as that function.
#'   Line and point colours show the direction of the change.
#'
#' @seealso [penguins_mixed_model_table()], [penguins_get_mapppd_data()]
#'
#' @examples
#' \dontrun{
#' annual_census <- penguins_get_mapppd_data()
#' all_plots <- penguins_mixed_model_graph(annual_census, window_size = 5)
#' all_plots[["48.1"]]
#'
#' for (region in names(all_plots)) {
#'   ggplot2::ggsave(paste0("penguins_recent_change_", region, ".svg"),
#'                   all_plots[[region]], width = 14, height = 10, dpi = 300)
#' }
#' }
#'
#' @export
penguins_mixed_model_graph <- function(annual_census_data, window_size = 5) {

  # ── Fit the models (same as penguins_mixed_model_table()) ──────────────────
  mm_tbl <- penguins_mixed_model_table(annual_census_data, window_size)

  latest           <- max(annual_census_data$year[!is.na(annual_census_data$max_count)])
  recent_years     <- (latest - (window_size - 1)):latest
  historical_years <- (latest - (2 * window_size - 1)):(latest - window_size)

  dir_cols <- c("Increasing"     = "#1b9e77",
                "No clear trend" = "grey55",
                "Decreasing"     = "#d95f02")

  # ── Model-adjusted (marginal) means per period ─────────────────────────────
  plot_trends <- mm_tbl |>
    dplyr::mutate(
      em_df = purrr::map(.data$model, \(m) {
        as.data.frame(emmeans::emmeans(m, "period", type = "response"))
      })
    ) |>
    dplyr::select(-dplyr::all_of("model")) |>
    tidyr::unnest(cols = "em_df") |>
    dplyr::mutate(
      period    = factor(.data$period, levels = c("historical", "recent")),
      sig_label = paste0(sprintf("%+.1f%%", .data$pct_change),
                         dplyr::if_else(.data$significant, " **", ""))
    )

  x_labels <- c(
    historical = paste(range(historical_years), collapse = "\u2013"),
    recent     = paste(range(recent_years),     collapse = "\u2013")
  )

  # ── One figure per CCAMLR region ───────────────────────────────────────────
  plot_region <- function(region) {
    d <- dplyr::filter(plot_trends, .data$cammlr_region == region)

    ggplot2::ggplot(
      d,
      ggplot2::aes(x = .data$period, y = .data$response,
                   group  = interaction(.data$species, .data$count_type),
                   colour = .data$direction)
    ) +
      ggplot2::geom_line(linewidth = 2, alpha = 0.8) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$asymp.LCL, ymax = .data$asymp.UCL),
                             width = 0.1, colour = "grey30") +
      ggplot2::geom_point(size = 5) +
      ggplot2::geom_text(data = dplyr::filter(d, .data$period == "recent"),
                         ggplot2::aes(label = .data$sig_label),
                         hjust = -0.2, vjust = 0.5, size = 5, fontface = "bold",
                         show.legend = FALSE) +
      ggplot2::scale_x_discrete(labels = x_labels) +
      ggplot2::scale_y_continuous(labels = scales::label_comma()) +
      ggplot2::scale_colour_manual(values = dir_cols, drop = FALSE) +
      ggplot2::facet_grid(count_type ~ species, scales = "free_y") +
      theme_antarctic() +
      ggplot2::theme(
        strip.text      = ggplot2::element_text(face = "bold", size = 18),
        axis.title      = ggplot2::element_text(face = "bold"),
        panel.spacing   = ggplot2::unit(2, "lines"),
        legend.position = "none",
        plot.title      = ggplot2::element_text(size = 22, face = "bold"),
        plot.subtitle   = ggplot2::element_text(size = 14, colour = "gray40")
      ) +
      ggplot2::labs(
        title    = paste0("Penguin population trends: region ", region),
        subtitle = paste0("Model-adjusted counts for a typical site, ",
                          x_labels[["recent"]], " vs ", x_labels[["historical"]],
                          " (", window_size, " vs ", window_size,
                          " years). '**' denotes p < 0.05"),
        y = "Estimated count per site (NB mixed model)",
        x = ""
      ) +
      ggplot2::expand_limits(x = 2.6)
  }

  purrr::map(purrr::set_names(unique(plot_trends$cammlr_region)), plot_region)
}