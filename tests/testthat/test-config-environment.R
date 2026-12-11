# Settings from content environment variables (R/config-environment.R), for a
# host that publishes from git and so has no config.yml: Posit Connect Cloud.

# Every variable the settings could read is cleared, those given are set, and
# the environment is put back afterwards.
withConfigEnv <- function(vars, code) {
  all <- vapply(names(CONFIG_ENV_SETTINGS), configEnvName, "", USE.NAMES = FALSE)
  old <- Sys.getenv(all, unset = NA, names = TRUE)
  on.exit({
    Sys.unsetenv(all)
    kept <- old[!is.na(old)]
    if (length(kept)) do.call(Sys.setenv, as.list(kept))
  }, add = TRUE)
  Sys.unsetenv(all)
  if (length(vars))
    do.call(Sys.setenv,
            stats::setNames(as.list(unname(unlist(vars))),
                            vapply(names(vars), configEnvName, "", USE.NAMES = FALSE)))
  force(code)
}

test_that("with nothing in the environment the configuration is what it was", {
  withConfigEnv(list(), {
    expect_equal(configFromEnvironment(), list())
    # what shinyapps.io and a local run get: config.yml, then the defaults
    expect_equal(configWithEnvironment(list()), DEFAULT_CONFIG)
    expect_equal(configWithEnvironment(list(title = "from file"))$title, "from file")
  })
})

test_that("a variable is the prefix and the setting's name in capitals", {
  expect_equal(configEnvName("email_username"), "STANPUMPR_EMAIL_USERNAME")
  expect_equal(configEnvName("commit"), "STANPUMPR_COMMIT")
})

test_that("each type is read from its text", {
  withConfigEnv(list(title = "stanpumpR on Connect Cloud",
                     session_idle_seconds = "3600",
                     long_title = "true"), {
    got <- configFromEnvironment()
    expect_identical(got$title, "stanpumpR on Connect Cloud")
    expect_identical(got$session_idle_seconds, 3600)
    expect_identical(got$long_title, TRUE)
  })
  for (yes in c("true", "TRUE", "True", "yes", "y", "1", "t"))
    withConfigEnv(list(long_title = yes),
                  expect_identical(configFromEnvironment()$long_title, TRUE))
  for (no in c("false", "FALSE", "no", "n", "0", "f"))
    withConfigEnv(list(long_title = no),
                  expect_identical(configFromEnvironment()$long_title, FALSE))
})

test_that("config.yml wins, the environment fills what it does not name", {
  withConfigEnv(list(title = "from env", commit = "abc1234"), {
    got <- configWithEnvironment(list(title = "from file"))
    expect_equal(got$title, "from file")   # config.yml wins
    expect_equal(got$commit, "abc1234")    # the environment fills the gap
    expect_equal(got$source_link, DEFAULT_CONFIG$source_link)  # then the default
  })
})

test_that("a value that cannot be read is left out and said, never NA", {
  withConfigEnv(list(session_idle_seconds = "soon"), {
    expect_message(got <- configFromEnvironment(), "STANPUMPR_SESSION_IDLE_SECONDS")
    expect_false("session_idle_seconds" %in% names(got))
    # and the setting still falls through to the package's own
    expect_message(full <- configWithEnvironment(list()))
    expect_false("session_idle_seconds" %in% names(full))
  })
  withConfigEnv(list(paper_review_shared_key = "perhaps"), {
    expect_message(got <- configFromEnvironment(), "STANPUMPR_PAPER_REVIEW_SHARED_KEY")
    expect_false("paper_review_shared_key" %in% names(got))
  })
})

test_that("an empty variable is not a setting, and a value is trimmed", {
  withConfigEnv(list(title = ""),
                expect_false("title" %in% names(configFromEnvironment())))
  withConfigEnv(list(email_password = "  not-a-real-password\n"),
                expect_identical(configFromEnvironment()$email_password,
                                 "not-a-real-password"))
})

test_that("every setting the defaults name can come from the environment", {
  expect_true(all(names(DEFAULT_CONFIG) %in% names(CONFIG_ENV_SETTINGS)))
})

test_that("the operator's Anthropic key keeps its one path", {
  # paperReviewApiKey() reads PAPER_REVIEW_KEY_ENV ahead of config.yml; a
  # second path through these settings would disagree with it.
  expect_false("anthropic_api_key" %in% names(CONFIG_ENV_SETTINGS))
  expect_true("STANPUMPR_ANTHROPIC_API_KEY" %in% PAPER_REVIEW_KEY_ENV)
})

# Devin on PR 1261: the first list was built from config.yml.sample, which
# does not name paper_review_inference_geo or paper_review_download, so both
# were missed.  They are read through paperReviewConfig("<name>"), which a
# search for config$<name> does not find.  This reads the settings out of the
# code itself, so a new one cannot be forgotten.
configSettingsInCode <- function() {
  dir <- testthat::test_path("..", "..", "R")
  if (!dir.exists(dir)) testthat::skip("no R/ (not a source checkout)")
  code <- unlist(lapply(list.files(dir, pattern = "\\.R$", full.names = TRUE),
                        readLines, warn = FALSE))
  code <- code[!grepl("^\\s*#", code)]
  take <- function(pattern, strip) {
    hits <- unlist(regmatches(code, gregexpr(pattern, code)))
    unique(gsub(strip, "", hits))
  }
  sort(unique(c(
    take("config\\$[a-zA-Z_][a-zA-Z0-9_]*", "^config\\$"),
    take("config\\[\\[\"[a-zA-Z_][a-zA-Z0-9_]*\"\\]\\]", "^config\\[\\[\"|\"\\]\\]$"),
    take("paperReviewConfig\\(\"[a-zA-Z_][a-zA-Z0-9_]*\"", "^paperReviewConfig\\(\"|\"$")
  )))
}

test_that("every setting the code reads can come from the environment", {
  found <- configSettingsInCode()
  expect_true(length(found) > 10)   # the search itself still works
  known <- c(names(CONFIG_ENV_SETTINGS), CONFIG_ENV_ELSEWHERE)
  expect_equal(setdiff(found, known), character(0))
  # and the two Devin found are there by name
  expect_true(all(c("paper_review_inference_geo", "paper_review_download")
                  %in% names(CONFIG_ENV_SETTINGS)))
})

test_that("no setting is listed that nothing reads", {
  found <- configSettingsInCode()
  expect_equal(setdiff(names(CONFIG_ENV_SETTINGS), found), character(0))
})

test_that("a variable's name is ASCII, whatever the locale", {
  # toupper() in a Turkish locale turns i into the dotted capital, which would
  # look for a variable nobody set (Devin on PR 1261).
  for (setting in names(CONFIG_ENV_SETTINGS)) {
    name <- configEnvName(setting)
    expect_match(name, "^[A-Z0-9_]+$")
    expect_identical(name, paste0(CONFIG_ENV_PREFIX,
                                  chartr("abcdefghijklmnopqrstuvwxyz",
                                         "ABCDEFGHIJKLMNOPQRSTUVWXYZ", setting)))
  }
})
