# The venue, date, season type, teams and ratings of each play's game.
#
# The plays cover every division, so `games` must too. Until 2027 they were joined to
# cfbd_game_info()'s default list, which holds only games with an FBS team: every other
# game of 2022 on (724 of 1,658 in 2025) was published with these columns empty.
add_game_details <- function(plays, games) {
  games <- dplyr::select(games, dplyr::any_of(c(
    "game_id",
    "season",
    "week",
    "venue_id",
    "venue",
    "neutral_site",
    "conference_game",
    "season_type",
    "start_date",
    "completed",
    "home_team_id" = "home_id",
    "home_team",
    "home_team_division" = "home_division",
    "home_team_conference" = "home_conference",
    "home_team_pregame_elo" = "home_pregame_elo",
    "away_team_id" = "away_id",
    "away_team",
    "away_team_division" = "away_division",
    "away_team_conference" = "away_conference",
    "away_team_pregame_elo" = "away_pregame_elo"
  )))
  plays <- dplyr::left_join(
    plays, games,
    by = c("game_id", "season", "wk" = "week"), suffix = c("", "_y")
  )
  bare <- unique(plays$game_id[is.na(plays$season_type)])
  if (length(bare)) {
    message(sprintf(
      "No game details for %d of %d games: %s", length(bare), length(unique(plays$game_id)),
      paste(utils::head(bare, 10), collapse = ", ")
    ))
  }
  plays
}
