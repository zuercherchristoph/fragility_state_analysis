# =============================================================================
# PCA standardization, cut-off type, map classes and yearly income groups
# =============================================================================
# Pure functions used by fragility_exit_ui.R. Kept outside the reactives so the
# same code can be run and checked from a plain R session.
#
# PCA standardization (input$PCA_standardization):
#   - "annual"     : one PCA per year (the original method). Each year's PC1 is
#                    min-max rescaled to [-2.5, 2.5] within that year, so scores
#                    are relative to the year and not comparable across years.
#   - "pooled2025" : one PCA over all country-years 1971-2025, one
#                    standardization and one min-max rescale to [-2.5, 2.5].
#   - "pooled2022" : the same over 1971-2022; years after 2022 are not shown.
#
# Cut-off type (input$Cutoff_type):
#   - "relative" : percentile cut-offs computed separately for each year.
#   - "absolute" : one percentile cut-off computed over all country-years in
#                  the window and applied to every year.
# =============================================================================

standardization_choices <- c(
  "Pooled 1971–2025" = "pooled2025",
  "Pooled 1971–2022" = "pooled2022",
  "Annual (one PCA per year)" = "annual"
)
default_standardization <- "pooled2025"

cutoff_choices <- c(
  "Relative (percentiles of each year)" = "relative",
  "Absolute (same threshold for all years)" = "absolute"
)
default_cutoff <- "relative"

#' Years shown for a given standardization mode
window_years <- function(years, mode) {
  years <- sort(unique(years))
  if (identical(mode, "pooled2025")) return(years[years >= 1971 & years <= 2025])
  if (identical(mode, "pooled2022")) return(years[years >= 1971 & years <= 2022])
  years
}

#' One PCA over all country-years in `Yearrange`
#'
#' Returns the same structure as PCA_pooled_func() (list of var, ind, eig),
#' with the single set of loadings and eigenvalues repeated for every year so
#' the PCA graph can show them for whichever year is selected.
#'
#' PC1 is oriented so that it correlates positively with the sum of the
#' standardized inputs (reverse-coded inputs counted negatively), i.e. higher
#' = less fragile, as in the annual scores.
PCA_pooled_all_func <- function(data, Yearrange, pcavar,
                                countryvar = "Country.Territory",
                                reverse_vars = character(0)) {
  temp <- data |>
    dplyr::filter(Year %in% Yearrange) |>
    as.data.frame()
  temp <- temp[stats::complete.cases(temp[, pcavar, drop = FALSE]), , drop = FALSE]
  if (nrow(temp) < 2) stop("Not enough complete country-years for a pooled PCA.")

  mat <- as.matrix(temp[, pcavar, drop = FALSE])
  rownames(mat) <- paste(temp[[countryvar]], temp$Year, sep = "__")

  res <- FactoMineR::PCA(mat, ncp = 2, graph = FALSE)

  # Orientation of PC1 (and PC2) so that higher = less fragile
  z <- scale(mat) * sqrt(nrow(mat) / (nrow(mat) - 1))
  sgn_var <- ifelse(pcavar %in% reverse_vars, -1, 1)
  ref <- as.vector(z %*% sgn_var)
  f1 <- res$ind$coord[, 1]
  flip1 <- if (stats::cor(f1, ref) < 0) -1 else 1
  f2 <- res$ind$coord[, 2]

  varcoord <- res$var$coord[, 1:2, drop = FALSE] * rep(c(flip1, 1), each = length(pcavar))
  varctr <- res$var$contrib[, 1:2, drop = FALSE]

  var_one <- tibble::tibble(
    PCAVAR = rownames(varctr),
    Factor1 = varcoord[, 1], Factor2 = varcoord[, 2],
    CFactor1 = varctr[, 1], CFactor2 = varctr[, 2]
  )
  years <- sort(unique(temp$Year))
  var_tbl <- dplyr::bind_rows(lapply(years, function(y) dplyr::mutate(var_one, Year = y)))
  eig_tbl <- tibble::tibble(Year = years, eig1 = res$eig[1, 2], eig2 = res$eig[2, 2])

  ind_tbl <- tibble::as_tibble(temp[, pcavar, drop = FALSE]) |>
    dplyr::mutate(
      `Country.Territory` = temp[[countryvar]],
      Year = temp$Year,
      Factor1 = as.vector(f1) * flip1,
      Factor2 = as.vector(f2),
      NFactor1 = translateFunc(Factor1),
      NFactor2 = translateFunc(Factor2),
      CFactor1 = as.vector(res$ind$contrib[, 1]),
      CFactor2 = as.vector(res$ind$contrib[, 2])
    ) |>
    dplyr::relocate(`Country.Territory`, Year)

  list(var = var_tbl, ind = ind_tbl, eig = eig_tbl)
}

#' PCA for the chosen standardization mode
run_pca <- function(data, years, pcavar, mode, reverse_vars = character(0)) {
  yrs <- window_years(years, mode)
  if (identical(mode, "annual")) {
    PCA_pooled_func(data = data, Yearrange = yrs, pcavar = pcavar,
                    countryvar = "Country.Territory")
  } else {
    PCA_pooled_all_func(data = data, Yearrange = yrs, pcavar = pcavar,
                        countryvar = "Country.Territory",
                        reverse_vars = reverse_vars)
  }
}

#' Fragile / non-fragile flags used by the exit/entry rule
#'
#' @param temp tibble with Country, Year, key
#' @param probs c(lower, upper) as proportions, e.g. c(.30, .35)
#' @param absolute TRUE = one cut-off over all country-years
flag_fragility <- function(temp, probs, absolute = FALSE) {
  if (!absolute) temp <- temp |> dplyr::group_by(Year)
  temp |>
    dplyr::mutate(
      Lower = stats::quantile(key, probs = probs[1], na.rm = TRUE),
      Upper = stats::quantile(key, probs = probs[2], na.rm = TRUE),
      below_start_p = ifelse(key <= Lower, 1, 0),
      below_exit_p = ifelse(key < Upper, 1, 0),
      above_exit_p = ifelse(key > Upper, 1, 0)
    ) |>
    dplyr::group_by(Country) |>
    dplyr::arrange(Year, .by_group = TRUE) |>
    dplyr::mutate(period = 1:dplyr::n()) |>
    dplyr::ungroup()
}

#' Cut-off lines for the trend graph (Year, Percent_value, Percentile, ...)
cutoff_lines <- function(temp, probs, absolute = FALSE, years = sort(unique(temp$Year))) {
  if (absolute) {
    one <- quantile_func(temp$value, probs = probs)
    tidyr::crossing(tibble::tibble(Year = years), one)
  } else {
    temp |>
      dplyr::group_by(Year) |>
      dplyr::reframe(quantile_func(value, probs = probs))
  }
}

#' Percentile table (P5..P95) per year
percentile_table <- function(temp, var, absolute = FALSE) {
  years <- tibble::tibble(Year = seq(min(temp$Year), max(temp$Year), by = 1))
  if (absolute) {
    one <- Perfunc(temp[[var]])
    res <- tidyr::crossing(years, one)
  } else {
    res <- temp |> dplyr::group_by(Year) |> dplyr::summarise(Perfunc(.data[[var]]), .groups = "drop")
  }
  res |> dplyr::mutate(Indicator = var) |> dplyr::relocate(Indicator, Year)
}

#' Map classes for one year: 1 = Very high ... 4 = Low fragility
#'
#' A country is "Very high" if its score is at or below the first slider
#' percentile, "High" if at or below the second, "Medium" if at or below the
#' third, and "Low" above it. The percentiles are those of the selected year
#' (relative) or of all country-years in the window (absolute).
map_classes <- function(temp, year, pcts, absolute = FALSE) {
  probs <- sort(as.numeric(pcts)) / 100
  base <- if (absolute) temp else dplyr::filter(temp, Year == year)
  q <- stats::quantile(base$value, probs = probs, na.rm = TRUE, names = FALSE)
  temp |>
    dplyr::filter(Year == year) |>
    dplyr::group_by(`Country.Territory`) |>
    dplyr::summarise(Indicator = mean(value, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(Success_group = dplyr::case_when(
      Indicator <= q[1] ~ 1,
      Indicator <= q[2] ~ 2,
      Indicator <= q[3] ~ 3,
      TRUE ~ 4
    )) |>
    dplyr::select(`Country.Territory`, Success_group, Indicator)
}

#' Country mapping with the World Bank income group of a given year
map_for_year <- function(mapdf, income_yearly, year) {
  inc <- income_yearly |>
    dplyr::filter(Year == as.numeric(year)) |>
    dplyr::select(Code, Income.group)
  mapdf |>
    dplyr::select(-dplyr::any_of("Income.group")) |>
    dplyr::left_join(inc, by = "Code") |>
    dplyr::mutate(Income.group = dplyr::coalesce(Income.group, "Not classified"))
}

income_note <- paste(
  "Income group: World Bank classification for each year, based on that year's",
  "GNI per capita (published in the following July). The World Bank's",
  "historical classification starts with 1987 income, so 1971–1986 use the",
  "1987 group; countries first classified later (e.g. former Soviet and",
  "Yugoslav states) use their first classification for earlier years, and",
  "years in which a country was not classified (e.g. Venezuela 2020–2024)",
  "keep its last group."
)
