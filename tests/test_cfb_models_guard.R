# Run from the repository root: Rscript tests/test_cfb_models_guard.R
#
# The downloads are real (GitHub releases), and the failed ones really fail: they
# go to a proxy port nothing listens on. No play-by-play is requested or uploaded.
library(testthat)
source("R/cfb_models_guard.R")

reset_session <- function() {
  rm(list = ls(cfbfastR:::.cfb_models), envir = cfbfastR:::.cfb_models)
  rm(list = ls(cfbfastR:::.cfb_fallback_warned), envir = cfbfastR:::.cfb_fallback_warned)
}
local_cache <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_CACHE_DIR = dir, .local_envir = env)
  reset_session()
  withr::defer(reset_session(), envir = env)
  models <- cfbfastR:::.cfb_model_dir()
  dir.create(models, recursive = TRUE)
  models
}
local_no_network <- function(env = parent.frame()) {
  dead <- "http://127.0.0.1:9"
  withr::local_envvar(
    https_proxy = dead, HTTPS_PROXY = dead, http_proxy = dead, HTTP_PROXY = dead,
    no_proxy = "", NO_PROXY = "", .local_envir = env
  )
}
# What the 2020 build read: a model file with a block of zero bytes in it.
damage <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  bytes[seq_len(1e6) + 20000] <- as.raw(0)
  writeBin(bytes, path)
}

good <- file.path(tempdir(), "good-models")
dir.create(good)

test_that("the current models download and pass the check", {
  models <- local_cache()
  expect_true(fetch_cfb_models(attempts = 2, pause = 1))
  expect_setequal(list.files(models), cfb_model_assets)
  expect_true(check_cfb_models())
  file.copy(list.files(models, full.names = TRUE), good)
})

test_that("a failed download stops the build and names the model", {
  models <- local_cache()
  local_no_network()
  said <- capture_messages(
    expect_error(
      fetch_cfb_models(attempts = 2, pause = 0),
      "Play-by-play build stopped: the current model ep_model.ubj could not be loaded after 2 tries \\(download_failed"
    )
  )
  expect_length(said, 1)
  expect_length(list.files(models), 0)
})

test_that("a damaged cached model is downloaded again", {
  models <- local_cache()
  file.copy(list.files(good, full.names = TRUE), models)
  damage(file.path(models, "ep_model.ubj"))
  expect_message(fetch_cfb_models(attempts = 2, pause = 0), "load_failed")
  expect_identical(
    unname(tools::md5sum(file.path(models, "ep_model.ubj"))),
    unname(tools::md5sum(file.path(good, "ep_model.ubj")))
  )
})

test_that("a session on the retired model stops before it scores, in parallel too", {
  models <- local_cache()
  file.copy(list.files(good, full.names = TRUE), models)
  damage(file.path(models, "ep_model.ubj"))
  # cfbfastR itself carries on with the retired model here
  expect_warning(
    retired <- cfbfastR:::.cfb_model("ep_model"),
    class = "cfbfastR_legacy_model"
  )
  expect_s3_class(retired, "nnet")
  expect_error(check_cfb_models(), "retired model instead of ep_model.ubj")

  future::plan("multisession", workers = 2)
  withr::defer(future::plan("sequential"))
  scored <- file.path(models, "scored")
  expect_error(
    furrr::future_map2_dfr(2020, 1:4, function(.x, .y) {
      check_cfb_models()
      file.create(scored)
      data.frame(year = .x, week = .y)
    }),
    "retired model instead of ep_model.ubj"
  )
  expect_false(file.exists(scored))
})

test_that("parallel sessions pass once the models are in the cache", {
  models <- local_cache()
  file.copy(list.files(good, full.names = TRUE), models)
  local_no_network()
  future::plan("multisession", workers = 2)
  withr::defer(future::plan("sequential"))
  weeks <- furrr::future_map2_dfr(2020, 1:4, function(.x, .y) {
    check_cfb_models()
    data.frame(year = .x, week = .y)
  })
  expect_identical(weeks$week, 1:4)
})

test_that("week.R fetches the models before its parallel sessions and checks them in each week", {
  week <- parse("week.R", keep.source = FALSE)
  text <- vapply(week, function(e) paste(deparse(e), collapse = "\n"), "")
  fetch <- which(text == "fetch_cfb_models()")
  build <- grep("cfbd_pbp_week(year", text, fixed = TRUE)
  expect_length(fetch, 1)
  expect_length(build, 1)
  expect_lt(fetch, build)
  # Each function that scores a week, interactive or not, checks first.
  scorers <- function(e) {
    if (is.call(e) && identical(e[[1]], quote(`function`))) {
      return(if ("cfbd_pbp_week" %in% all.names(e)) list(e))
    }
    if (is.call(e)) unlist(lapply(as.list(e), scorers), recursive = FALSE)
  }
  found <- scorers(week[[build]])
  expect_length(found, 2)
  for (f in found) expect_identical(f[[3]][[2]], quote(check_cfb_models()))
})
