
prepare_analysis_panel <- function(panel, exclude = character()) {
  
  # Exclude recalls without a public announcement
  excluded_events <- c(
    "celestial_2016",
    "zoloft_2017",
    exclude
  )
  
  panel <- panel |>
    dplyr::filter(!event_id %in% excluded_events) |>
    dplyr::mutate(
      python_unit = interaction(
        event_id,
        role,
        canonical_article,
        sep = " | ",
        drop = TRUE
      )
    )
  
  # Match Python's exclusion of units with zero pre-period traffic
  dead_units <- panel |>
    dplyr::filter(rel_day < 0) |>
    dplyr::group_by(python_unit) |>
    dplyr::summarise(
      pre_mean = mean(views),
      .groups = "drop"
    ) |>
    dplyr::filter(pre_mean == 0) |>
    dplyr::pull(python_unit)
  
  panel <- panel |>
    dplyr::filter(!python_unit %in% dead_units) |>
    dplyr::mutate(
      dow = lubridate::wday(date, week_start = 1)
    )
  
  panel
}
