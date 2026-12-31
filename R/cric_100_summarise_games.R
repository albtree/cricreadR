#' Summarise Ball-by-Ball Data by Game
#'
#' @param x A data frame of ball-by-ball cricket data.
#' @export
cric_100_summarise_games <- function(x) {
  bbb_df <- x |>
    dplyr::group_by(match_id, custom_match_id, inning_number) |>
    dplyr::mutate(impact_prev = dplyr::lag(exp_innings)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      bat_impact = exp_innings - impact_prev,
      bat_impact = dplyr::coalesce(bat_impact, total_runs)
    ) |>
    dplyr::mutate(bowl_impact = -bat_impact)

  batters_nbsr <- bbb_df |>
    dplyr::filter(boundary == 0) |>
    dplyr::group_by(
      batter,
      batter_cricinfo_id,
      bat_team,
      competition,
      match_id,
      custom_match_id,
      season
    ) |>
    dplyr::summarise(
      non_boundary_balls_faced = dplyr::n(),
      non_boundary_runs_gained = sum(runs_off_bat, na.rm = TRUE),
      .groups = "drop"
    )

  batters_wickets <- bbb_df |>
    dplyr::group_by(
      out_player,
      out_player_cricinfo_id,
      bat_team,
      competition,
      match_id,
      custom_match_id,
      season
    ) |>
    dplyr::summarise(
      wickets_lost = sum(is_wicket, na.rm = TRUE),
      .groups = "drop"
    )

  batters_df <- bbb_df |>
    dplyr::group_by(
      batter,
      batter_cricinfo_id,
      bat_team,
      competition,
      match_id,
      custom_match_id,
      season
    ) |>
    dplyr::summarise(
      runs_for = sum(runs_off_bat, na.rm = TRUE),
      balls_faced = sum(is_real_ball),
      boundaries = sum(boundary),
      dots_against = sum(dot),
      sixes = sum(six),
      total_bat_impact = sum(bat_impact, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      batters_nbsr,
      by = c(
        "batter",
        "batter_cricinfo_id",
        "bat_team",
        "competition",
        "match_id",
        "custom_match_id",
        "season"
      ),
      na_matches = "never"
    ) |>
    dplyr::left_join(
      batters_wickets,
      by = c(
        "batter" = "out_player",
        "batter_cricinfo_id" = "out_player_cricinfo_id",
        "bat_team",
        "match_id",
        "custom_match_id",
        "competition",
        "season"
      ),
      na_matches = "never"
    )

  bowlers_df <- bbb_df |>
    dplyr::group_by(
      bowler,
      bowler_cricinfo_id,
      bowl_team,
      competition,
      match_id,
      custom_match_id,
      season
    ) |>
    dplyr::summarise(
      wickets_taken = sum(is_wicket, na.rm = TRUE),
      runs_against = sum(total_runs, na.rm = TRUE),
      balls_bowled = dplyr::n(),
      boundaries_against = sum(boundary),
      dots_bowled = sum(dot),
      total_bowl_impact = sum(bowl_impact, na.rm = TRUE),
      .groups = "drop"
    )

  bat_only <- batters_df |>
    dplyr::rename(
      player = batter,
      cricinfo_id = batter_cricinfo_id,
      team = bat_team
    )

  bowl_only <- bowlers_df |>
    dplyr::rename(
      player = bowler,
      cricinfo_id = bowler_cricinfo_id,
      team = bowl_team
    )

  logos_and_colours <- read.csv(
    "https://raw.githubusercontent.com/albtree/cricket-headshots/main/team_info.csv"
  )
  competitions <- read.csv(
    "https://raw.githubusercontent.com/albtree/cricket-headshots/main/cricket_competitions.csv"
  )
  headshots <- read.csv(
    "https://raw.githubusercontent.com/albtree/cricket-headshots/main/headshot_url_data_cleaned.csv"
  ) |>
    dplyr::mutate(cricinfo_id = as.integer(cricinfo_id))

  df_both <- bat_only |>
    dplyr::full_join(
      bowl_only,
      by = c(
        "player",
        "cricinfo_id",
        "team",
        "competition",
        "match_id",
        "custom_match_id",
        "season"
      ),
      na_matches = "never"
    ) |>
    dplyr::mutate(
      total_bat_impact = tidyr::replace_na(total_bat_impact, 0),
      total_bowl_impact = tidyr::replace_na(total_bowl_impact, 0),
      balls_bowled = tidyr::replace_na(balls_bowled, 0),
      balls_faced = tidyr::replace_na(balls_faced, 0)
    ) |>
    dplyr::mutate_if(is.integer, as.numeric) |>
    dplyr::group_by(
      player,
      cricinfo_id,
      team,
      competition,
      match_id,
      custom_match_id,
      season
    ) |>
    dplyr::summarise(dplyr::across(c(1:15), sum), .groups = "drop") |>
    dplyr::mutate(
      bowl_impact_per_ball = tidyr::replace_na(
        total_bowl_impact / balls_bowled,
        0
      ),
      bat_impact_per_ball = tidyr::replace_na(
        total_bat_impact / balls_faced,
        0
      ),
      bowl_economy = runs_against / balls_bowled,
      bowl_average = runs_against / wickets_taken,
      strike_rate = runs_for / balls_faced,
      average = runs_for / wickets_lost,
      total_impact = total_bat_impact + total_bowl_impact,
      balls_total = balls_bowled + balls_faced,
      total_impact_per_ball = total_impact / balls_total,
      boundary_perc_against = boundaries_against / balls_bowled,
      boundary_percentage = boundaries / balls_faced,
      six_percentage = sixes / balls_faced,
      dots_bowled_percentage = dots_bowled / balls_bowled,
      dots_batted_percentage = dots_against / balls_faced,
      non_boundary_strike_rate = non_boundary_runs_gained /
        non_boundary_balls_faced
    ) |>
    dplyr::mutate_if(is.numeric, round, 3) |>
    dplyr::left_join(
      logos_and_colours,
      by = c("team" = "team", "competition" = "league"),
      na_matches = "never"
    ) |>
    dplyr::left_join(competitions, by = "competition", na_matches = "never") |>
    dplyr::left_join(headshots, by = "cricinfo_id", na_matches = "never") |>
    dplyr::distinct(cricinfo_id, team, match_id, .keep_all = TRUE) |>
    dplyr::select(
      player,
      cricinfo_id,
      team,
      season,
      competition,
      match_id,
      custom_match_id,
      total_impact,
      total_impact_per_ball,
      total_bat_impact,
      bat_impact_per_ball,
      total_bowl_impact,
      bowl_impact_per_ball,
      dplyr::everything()
    )

  return(df_both)
}
