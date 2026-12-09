library(shiny)

apply_filters <- function(df, countries, sectors, year_range) {
  mask <- rep(TRUE, nrow(df))
  if (length(countries) > 0) mask <- mask & df$Country %in% countries
  if (length(sectors) > 0) mask <- mask & df$Sector %in% sectors
  mask <- mask & df$Year >= year_range[1] & df$Year <= year_range[2]
  df[mask, , drop = FALSE]
}

# Per-chart dropdown for narrowing one chart to some of the sectors (or countries)
# it already contains. Empty selection means "all". `current` is the previous
# selection, so re-rendering after a filter change keeps whatever is still valid.
chart_pick_ui <- function(input_id, label, choices, current = NULL, all_label = "All sectors", width = "320px") {
  selectizeInput(input_id, label, choices = choices, selected = intersect(current, choices), multiple = TRUE,
                 options = list(plugins = list("remove_button"), placeholder = all_label), width = width)
}

# Keeps only the rows whose `col` is in `picks`; no picks means no narrowing.
narrow_to_picks <- function(df, col, picks) {
  if (length(picks) == 0) df else df[df[[col]] %in% picks, , drop = FALSE]
}

currency_col <- function(currency) if (identical(currency, "usd")) "rev_usd" else "rev_local"
currency_label <- function(currency) if (identical(currency, "usd")) "Revenue (US$ millions)" else "Revenue (local currency, millions)"

# "Worldwide" is a synthetic choice in the Countries page's single-country picker
# (see mod_countries.R) meaning "no country filter" -- every country aggregated
# together. These two helpers translate that sentinel into what apply_filters()
# (an empty vector) and direct `df$Country == country` row-masking actually need.
is_worldwide <- function(country) identical(country, "Worldwide")
country_mask <- function(col, country) if (is_worldwide(country)) rep(TRUE, length(col)) else col == country
