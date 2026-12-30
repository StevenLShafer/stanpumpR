# Which of the package's apps a deployment runs
#
# stanpumpR, GasEngineR (R/gasEngineApp.R), TDMEngineR (R/tdmEngineApp.R) and
# AmiodaroneR (R/amiodaroneApp.R) are four apps of ONE package, and each has
# an entry point file of its own: app.R at the root, inst/gasengine/app.R,
# inst/tdmengine/app.R and inst/amiodarone/app.R.  On shinyapps.io the
# production deploy copies the file the app needs and deploys it, so the
# file IS the selection.
#
# Posit Connect Cloud does not work that way.  It publishes from git and runs
# the REPOSITORY'S ROOT app.R whatever primary file the content names: a
# content whose primary file was inst/gasengine/app.R, published 2026-12-17,
# recorded that file in its source settings and served stanpumpR.  So a
# second app there cannot be selected by pointing at a second file, and is
# selected by a content environment variable instead.
#
# STANPUMPR_APP is deliberately NOT a config.yml setting
# (R/config-environment.R): it chooses WHICH APP runs, before any config is
# read, and the config belongs to the app it selects rather than the other
# way round.  configFromEnvironment() reads only the names
# CONFIG_ENV_SETTINGS lists, so this variable passes it by untouched.
#
# A deployment that sets nothing runs stanpumpR, which is every deployment
# that existed before this file, shinyapps.io's included.

# The app a name selects, or stanpumpR's for a name nothing selects.  A name
# that is not one of STANPUMPR_APPS is said on the log and falls back rather
# than stopping the deployment: an app that will not start at all is a worse
# answer to a typo than the main app with a line in the log.
selectedApp <- function(value = Sys.getenv(STANPUMPR_APP_ENV, ""))
{
  name <- tolower(trimws(if (length(value) == 1 && !is.na(value)) value else ""))
  if (!nzchar(name)) return(STANPUMPR_APPS[[STANPUMPR_APP_DEFAULT]])
  if (!name %in% names(STANPUMPR_APPS)) {
    message(STANPUMPR_APP_ENV, " is \"", name, "\", which is not one of ",
            paste(names(STANPUMPR_APPS), collapse = ", "),
            ".  Running stanpumpR.")
    return(STANPUMPR_APPS[[STANPUMPR_APP_DEFAULT]])
  }
  # A deployment that selected something other than the main app says so as
  # it starts.  Which app a host runs is a runtime decision now, and a page
  # that answers at all does not say which app answered: a content item
  # pointed at inst/gasengine/app.R returned HTTP 200 and served stanpumpR
  # (2026-12-17, the measurement this file exists for).  The default stays
  # silent, so every deployment that existed before this line logs what it
  # logged.
  if (name != STANPUMPR_APP_DEFAULT)
    message(STANPUMPR_APP_ENV, " is \"", name, "\": running ",
            STANPUMPR_APPS[[name]], "().")
  STANPUMPR_APPS[[name]]
}

#' Run the app this deployment selects
#'
#' stanpumpR, GasEngineR, TDMEngineR and AmiodaroneR are four apps of one
#' package.  A host that runs the repository's root `app.R` whatever entry
#' point it is pointed at -- Posit Connect Cloud does -- selects among them
#' with the content environment variable `STANPUMPR_APP`: `gasengine`,
#' `tdmengine`, `amiodarone`, or unset for stanpumpR.  An unknown value is
#' said on the log and runs stanpumpR.
#'
#' @param ... Passed to the app selected (`run_app()`, `run_gas_app()`,
#'   `run_tdm_app()` or `run_amiodarone_app()`).
#'
#' @return Whatever the selected app returns; it does not return while the app
#'   is running.
#' @export
run_selected_app <- function(...)
{
  switch(selectedApp(),
         run_gas_app = run_gas_app(...),
         run_tdm_app = run_tdm_app(...),
         run_amiodarone_app = run_amiodarone_app(...),
         run_app(...))
}
