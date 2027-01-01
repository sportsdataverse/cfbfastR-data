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

# Every division's games of a season: `all`, asked for up to three times, and from `fbs` (the list
# with an FBS team, which week.R has already) whatever `all` lacks. So a failed or short answer
# costs the details of the other games until the next run, as it did before, not the build.
all_division_games <- function(season, fbs, fetch = cfbfastR::cfbd_game_info, attempts = 3L, pause = 30) {
  games <- NULL
  for (i in seq_len(attempts)) {
    games <- tryCatch(
      as.data.frame(fetch(season, season_type = "both", division = NULL)),
      error = function(e) {
        message("Every division's games of ", season, " failed (try ", i, " of ", attempts, "): ", conditionMessage(e))
        NULL
      }
    )
    if (NROW(games) >= max(1L, NROW(fbs))) return(dplyr::bind_rows(games, missing_games(fbs, games)))
    if (i < attempts) Sys.sleep(pause)
  }
  message("::warning ::CFBD's list of every division's games of ", season, " has ", NROW(games), " rows, the FBS list ", NROW(fbs))
  dplyr::bind_rows(games, missing_games(fbs, games))
}

missing_games <- function(fbs, games) {
  fbs <- as.data.frame(fbs)
  if (NROW(games)) fbs[!(fbs$game_id %in% games$game_id), , drop = FALSE] else fbs
}
