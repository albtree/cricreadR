#' Load Cricket Player Headshots
#'
#' Downloads Player Headshots
#'
#' @return A data frame containing Player Headshot logos.
#' @export
load_player_headshots <- function() {
  player_headshots <- readRDS(url(
    "https://github.com/albtree/cricket-headshots/raw/main/headshot_url_data_cleaned.rda"
  ))
  return(player_headshots)
}
