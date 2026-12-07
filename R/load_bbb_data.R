#' Load Ball-by-Ball Cricket Data
#'
#' Downloads and filters ball-by-ball match data for a given cricket competition and optional season.
#'
#' @param comp_code Character string specifying the competition code (e.g., `"IPL"`, `"BBL"`). Run [competition_codes()] for valid codes.
#' @param season Optional numeric or integer value to filter by season year.
#' @param ... Additional arguments (currently unused).
#'
#' @return A data frame of ball-by-ball match data matching the filter criteria.
#' @export
#' @examples
#' load_bbb_data(comp_code = "WBBL", season = 2023)
load_bbb_data <- function(comp_code = NULL, season = NULL, ...) {
  # Check if at least one argument is provided
  if (is.null(comp_code)) {
    stop(
      "At least the argument (competition_code) must be provided. Please run the function cricreadR::competition_codes() for valid competition_codes"
    )
  }

  details <- read.csv(
    "https://github.com/albtree/cricreadR/raw/main/data/comp_codes.csv"
  ) |>
    dplyr::filter(competition_code == comp_code) |>
    dplyr::slice_head(n = 1)

  file_url <- glue::glue(
    "https://github.com/albtree/cricreadR/raw/main/data/{details$competition_code}_{details$gender}_ball_by_ball.rds"
  )
  con <- url(file_url)
  on.exit(close(con), add = TRUE)
  data <- readRDS(con)

  # Create a logical condition based on provided arguments
  condition <- TRUE
  if (!is.null(season)) {
    condition <- condition & (data$season == season)
  }

  # Apply the filter condition
  filtered_data <- data |>
    dplyr::filter(condition)

  return(filtered_data)
}
