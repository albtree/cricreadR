#' Load Available Cricket Competition Codes
#'
#' Downloads a table of supported cricket competition codes, seasons, genders, and competition names.
#'
#' @return A data frame with columns `competition_code`, `season`, `gender`, and `competition`.
#' @export
#' @examples
#' competition_codes()
competition_codes <- function() {
  competition_codes_df <- read.csv(
    "https://github.com/albtree/cricreadR/raw/main/data/comp_codes.csv"
  ) |>
    dplyr::arrange(competition_code, -season)
  return(competition_codes_df)
}
