#' Load Player Game Statistics
#'
#' Downloads and filters match-by-match player statistics for a given cricket competition.
#'
#' @param comp_code Character string specifying the competition code (e.g., `"IPL"`, `"BBL"`). Run [competition_codes()] for valid codes.
#' @param team Optional character string to filter by team name.
#' @param season Optional numeric or integer value to filter by season year.
#' @param cricinfo_id Optional integer or numeric ID to filter by a specific player's ESPNcricinfo ID.
#' @param ... Additional arguments (currently unused).
#'
#' @return A data frame of match-level player statistics matching the filter criteria.
#' @export
load_player_game_stats <- function(
  comp_code = NULL,
  team = NULL,
  season = NULL,
  cricinfo_id = NULL,
  ...
) {
  # Check if at least one argument is provided
  if (is.null(comp_code)) {
    stop(
      "At least the argument (comp_code) must be provided. Please run the function cricreadR::competition_codes() for valid competition codes"
    )
  }

  details_comp <- read.csv(
    "https://github.com/albtree/cricreadR/raw/main/data/comp_codes.csv"
  ) |>
    dplyr::filter(competition_code == comp_code) |>
    dplyr::slice_head(n = 1)

  file_url <- glue::glue(
    "https://github.com/albtree/cricreadR/raw/main/data/{details_comp$competition_code}_{details_comp$gender}_player_game_stats.rds"
  )
  con <- url(file_url)
  on.exit(close(con), add = TRUE)
  data <- readRDS(con)

  # Create a logical condition based on provided arguments
  condition <- TRUE
  if (!is.null(cricinfo_id)) {
    condition <- condition & (data$cricinfo_id == cricinfo_id)
  }
  if (!is.null(team)) {
    condition <- condition & (data$team == team)
  }
  if (!is.null(season)) {
    condition <- condition & (data$season == season)
  }

  # Apply the filter condition
  filtered_data <- data |>
    dplyr::filter(condition)

  return(filtered_data)
}
