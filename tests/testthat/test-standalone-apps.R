# Which of the package's apps a deployment runs (R/standalone-apps.R).
#
# Connect Cloud runs the repository's root app.R whatever primary file the
# content names, so every app but stanpumpR is selected by the content
# environment variable STANPUMPR_APP.  These hold the selection itself; the
# apps' own behaviour is tested by test-gas-engine-live.R,
# test-tdm-engine-app.R and test-amiodarone-app.R.

test_that("a deployment that sets nothing runs stanpumpR", {
  expect_identical(selectedApp(""), "run_app")
  expect_identical(selectedApp(NA_character_), "run_app")
  expect_identical(selectedApp(character(0)), "run_app")
  withr::with_envvar(c(STANPUMPR_APP = NA), expect_identical(selectedApp(), "run_app"))
})

test_that("each app's name selects it", {
  expect_message(expect_identical(selectedApp("gasengine"), "run_gas_app"))
  expect_message(expect_identical(selectedApp("tdmengine"), "run_tdm_app"))
  expect_message(expect_identical(selectedApp("amiodarone"), "run_amiodarone_app"))
  expect_silent(expect_identical(selectedApp("stanpumpr"), "run_app"))
  # Every name selects a different app
  expect_identical(anyDuplicated(unname(STANPUMPR_APPS)), 0L)
})

test_that("a deployment that selected another app says so as it starts", {
  # Which app a host runs is a runtime decision now, and HTTP 200 does not
  # say which app answered: a Connect Cloud content item pointed at
  # inst/gasengine/app.R returned 200 and served stanpumpR.  So the log says
  # it, and the default -- every deployment that existed before -- stays
  # silent.
  expect_message(selectedApp("gasengine"), "running run_gas_app")
  expect_message(selectedApp("tdmengine"), "running run_tdm_app")
  expect_silent(selectedApp(""))
  expect_silent(selectedApp("stanpumpr"))
  withr::with_envvar(c(STANPUMPR_APP = NA), expect_silent(selectedApp()))
})

test_that("the name is read as a deployment would paste it", {
  # A content environment variable arrives with whatever the operator typed
  # into the dashboard, and configEnvValue() trims its settings for the same
  # reason (a secret pasted with a trailing line break).
  expect_message(expect_identical(selectedApp("  gasengine  "), "run_gas_app"))
  expect_message(expect_identical(selectedApp("GASENGINE"), "run_gas_app"))
  expect_message(expect_identical(selectedApp("TdmEngine"), "run_tdm_app"))
  # "GasEngineR" is the app's name but not the variable's value: lower-cased
  # it keeps the trailing R of the brand, and of gasenginer.io, so it is a
  # typo the operator is told about rather than a second spelling.
  expect_message(expect_identical(selectedApp("GasEngineR"), "run_app"))
})

test_that("a name nothing selects is said and runs stanpumpR", {
  # An app that will not start at all is a worse answer to a typo than the
  # main app with a line in the log.
  expect_message(got <- selectedApp("gasenginer"), "STANPUMPR_APP")
  expect_identical(got, "run_app")
  expect_message(selectedApp("tdm"), "gasengine, tdmengine, amiodarone")
})

test_that("the variable is read from the environment", {
  withr::with_envvar(c(STANPUMPR_APP = "tdmengine"),
                     expect_message(expect_identical(selectedApp(), "run_tdm_app")))
  withr::with_envvar(c(STANPUMPR_APP = "gasengine"),
                     expect_message(expect_identical(selectedApp(), "run_gas_app")))
})

test_that("every app named is a function this package exports", {
  exported <- getNamespaceExports("stanpumpR")
  for (fn in STANPUMPR_APPS) {
    expect_true(fn %in% exported, info = fn)
    expect_true(is.function(get(fn, envir = asNamespace("stanpumpR"))), info = fn)
  }
  expect_true(STANPUMPR_APP_DEFAULT %in% names(STANPUMPR_APPS))
  expect_identical(STANPUMPR_APPS[[STANPUMPR_APP_DEFAULT]], "run_app")
})

test_that("run_selected_app() calls the app the variable selects", {
  called <- NULL
  local_mocked_bindings(
    run_app     = function(...) { called <<- "run_app";     invisible(TRUE) },
    run_gas_app = function(...) { called <<- "run_gas_app"; invisible(TRUE) },
    run_tdm_app = function(...) { called <<- "run_tdm_app"; invisible(TRUE) },
    run_amiodarone_app = function(...) { called <<- "run_amiodarone_app"; invisible(TRUE) }
  )
  withr::with_envvar(c(STANPUMPR_APP = NA), run_selected_app())
  expect_identical(called, "run_app")
  withr::with_envvar(c(STANPUMPR_APP = "gasengine"),
                     expect_message(run_selected_app()))
  expect_identical(called, "run_gas_app")
  withr::with_envvar(c(STANPUMPR_APP = "tdmengine"),
                     expect_message(run_selected_app()))
  expect_identical(called, "run_tdm_app")
  withr::with_envvar(c(STANPUMPR_APP = "amiodarone"),
                     expect_message(run_selected_app()))
  expect_identical(called, "run_amiodarone_app")
})

test_that("STANPUMPR_APP is not a config.yml setting", {
  # It chooses which app runs, before any config is read, so it must pass
  # configFromEnvironment() by untouched rather than reaching the app as a
  # setting nothing reads (R/config-environment.R).
  expect_false("app" %in% names(CONFIG_ENV_SETTINGS))
  expect_false(STANPUMPR_APP_ENV %in%
                 vapply(names(CONFIG_ENV_SETTINGS), configEnvName, "",
                        USE.NAMES = FALSE))
  withr::with_envvar(c(STANPUMPR_APP = "gasengine"), {
    expect_false("app" %in% names(configFromEnvironment()))
  })
  expect_false(STANPUMPR_APP_ENV %in% CONFIG_ENV_ELSEWHERE)
})

test_that("the root entry point dispatches, and the apps' own files do not", {
  # A tripwire: Connect Cloud runs app.R, so the dispatch has to be IN it.
  root <- testthat::test_path("..", "..", "app.R")
  skip_if_not(file.exists(root), "app.R is not in the built package")
  text <- paste(readLines(root, warn = FALSE), collapse = "\n")
  expect_true(grepl("run_selected_app()", text, fixed = TRUE))
  expect_false(grepl("stanpumpR::run_app()", text, fixed = TRUE))
})
