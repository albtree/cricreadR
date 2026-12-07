#' Load Cricket Team Logos and Colours
#'
#' Downloads team abbreviations, logo URLs, and primary hex colours across competitions.
#'
#' @return A data frame containing team names, abbreviations, logo URLs, primary colours, and leagues.
#' @export
load_team_logos <- function() {
  team_logos <- read.csv(
    "https://raw.githubusercontent.com/albtree/cricket-headshots/main/team_info.csv"
  )
  return(team_logos)
}
