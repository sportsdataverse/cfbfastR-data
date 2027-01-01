# Current expected points, field goal and win probability models, or no build -----
#
# cfbfastR scores plays with the boosters in the cfb_model_artifacts release. If
# it can't download or read one, it scores with the retired model and only warns.
# The build then published those values: the 2020 season of 2026-12-31 had weeks
# scored by the retired expected points model. Two parallel sessions had
# downloaded ep_model.ubj into the same temporary file, and one read a damaged
# copy.
#
# week.R calls fetch_cfb_models() before it starts parallel sessions, so they all
# read one finished download, and check_cfb_models() inside each session before
# it scores a week. Either one stops the build, before anything is uploaded.
# Tests: tests/test_cfb_models_guard.R

cfb_model_assets <- c(
  ep_model = "ep_model.ubj",
  fg_model = "fg_model.ubj",
  wp_model = "wp_naive.ubj"
)

# Download the three models to cfbfastR's cache and read each one. A failed try is
# repeated after `pause` seconds, from a new download.
fetch_cfb_models <- function(attempts = 3L, pause = 30) {
  for (asset in cfb_model_assets) {
    for (i in seq_len(attempts)) {
      model <- cfbfastR:::.cfb_bundle_booster(asset)
      if (inherits(model, "xgb.Booster")) break
      why <- paste(c(model, cfbfastR:::.cfb_model_env$fetch_error[[asset]]), collapse = ": ")
      if (i == attempts) {
        stop(
          "Play-by-play build stopped: the current model ", asset, " could not be loaded after ",
          attempts, " tries (", why, "). Nothing was built with the retired model.",
          call. = FALSE
        )
      }
      message("Model ", asset, " could not be loaded (", why, "), try ", i, " of ", attempts)
      # A cached copy that can't be read would be read again for a day.
      if (identical(model, "load_failed")) {
        unlink(file.path(cfbfastR:::.cfb_model_dir(), asset))
      }
      Sys.sleep(pause)
    }
  }
  invisible(TRUE)
}

# Stop unless this R session scores with the current models. cfbfastR keeps the
# model it loads first for the whole session, so what is checked here is what
# cfbd_pbp_data() uses.
check_cfb_models <- function() {
  for (name in names(cfb_model_assets)) {
    if (!inherits(suppressWarnings(cfbfastR:::.cfb_model(name)), "xgb.Booster")) {
      stop(
        "Play-by-play build stopped: this R session would score with the retired model instead of ",
        cfb_model_assets[[name]], ".",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}
