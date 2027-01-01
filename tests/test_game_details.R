# Run from the repository root: Rscript tests/test_game_details.R [season ...]
#
# Real games: the published plays, this repository's list of games with an FBS team (CFBD's),
# and the `cfb_schedules` release, which lists every division's games and comes from ESPN.
library(testthat)
source("R/game_details.R")

seasons <- as.integer(commandArgs(trailingOnly = TRUE))
if (!length(seasons)) seasons <- 2022L
release <- "https://github.com/sportsdataverse/sportsdataverse-data/releases/download"
read_release <- function(tag, file, ...) {
  path <- withr::local_tempfile(fileext = ".parquet")
  utils::download.file(file.path(release, tag, file), path, mode = "wb", quiet = TRUE)
  as.data.frame(arrow::read_parquet(path, ...))
}
options(timeout = 600)

for (season in seasons) {
  published <- unique(read_release(
    "cfbfastR_cfb_pbp", sprintf("play_by_play_%d.parquet", season),
    col_select = c("game_id", "year", "week", "season_type", "home", "away")
  ))
  plays <- dplyr::transmute(published, game_id, season = year, wk = week, home, away)
  fbs <- as.data.frame(arrow::read_parquet(sprintf("schedules/parquet/cfb_schedules_%d.parquet", season)))
  every <- read_release("cfb_schedules", sprintf("cfb_schedules_%d.parquet", season))

  test_that(paste(season, "the FBS list leaves the other games empty, and says so"), {
    expect_message(out <- add_game_details(plays, fbs), "No game details for")
    bare <- out$game_id[is.na(out$season_type)]
    expect_gt(length(bare), 0)
    teams <- every[every$game_id %in% bare, ]
    expect_false(any(c(teams$home_division, teams$away_division) %in% "fbs"))
  })

  test_that(paste(season, "every game gets its details from the full list"), {
    expect_no_message(out <- add_game_details(plays, every))
    expect_identical(nrow(out), nrow(plays))
    expect_identical(out$game_id, plays$game_id)
    for (col in c("season_type", "start_date", "neutral_site", "home_team", "away_team")) {
      expect_false(anyNA(out[[col]]), info = col)
    }
    # what the FBS list already filled stays as it was
    old <- suppressMessages(add_game_details(plays, fbs))
    had <- !is.na(old$season_type)
    expect_identical(out$season_type[had], old$season_type[had])
  })

  test_that(paste(season, "a failed or short answer leaves the FBS games their details"), {
    tries <- 0
    down <- function(...) {
      tries <<- tries + 1
      stop("HTTP 503")
    }
    said <- capture_messages(got <- all_division_games(season, fbs, fetch = down, pause = 0))
    expect_match(said[1:3], "HTTP 503", all = TRUE)
    expect_match(said[4], "^::warning ::")
    expect_identical(tries, 3)
    expect_identical(got$game_id, fbs$game_id)

    short <- function(...) every[every$game_id %in% fbs$game_id, ][1:5, ]
    suppressMessages(got <- all_division_games(season, fbs, fetch = short, pause = 0))
    expect_setequal(got$game_id, fbs$game_id)
    expect_false(anyDuplicated(got$game_id) > 0)

    # a full answer is used as it is, the season and both season types asked for
    asked <- NULL
    full <- function(...) {
      asked <<- list(...)
      every
    }
    expect_no_message(got <- all_division_games(season, fbs, fetch = full, pause = 0))
    expect_identical(asked, list(season, season_type = "both", division = NULL))
    expect_true(all(every$game_id %in% got$game_id) && all(fbs$game_id %in% got$game_id))
    expect_false(anyDuplicated(got$game_id) > 0)
  })
}
