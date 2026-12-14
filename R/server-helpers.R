# The welcome dialog on its own, for a session restored from a bookmark.  A
# fresh session shows the same text inside the startup drug menu instead
# (R/startup-drugs.R).
showIntroModal <- function() {
  shiny::showModal(
    shiny::modalDialog(
      title = "Welcome to stanpumpR",
      welcomeText(),
      shiny::tags$button(
        type = "button",
        class = "btn btn-warning",
        `data-bs-dismiss` = "modal",
        "OK"
      ),
      # Opens the Help tab at the tour (the click is handled in app.js)
      shiny::tags$a(
        href = "#",
        class = "btn btn-outline-primary ms-2",
        `data-bs-dismiss` = "modal",
        `data-help-page` = "quick-start",
        shiny::icon("circle-question"),
        "Take the tour"
      ),
      footer = NULL,
      easyClose = TRUE,
      size = "m"
    )
  )
}

# A covariate's range, in the unit its box is showing, with the unit named.
#
# The bounds are kept in the app's own units -- years, kilograms,
# centimetres -- and the box may be showing another, so the message
# converts them.  A converted bound is rounded INWARD (the low one up, the
# high one down), so that every value the message admits is one the check
# admits: 250 cm is 98.4 in, and 98.5 in would be refused by a message
# that had rounded outward to 98.5.
#
# `labels` maps each unit's factor to its name, as the box's own selector
# spells it.
covariateRangeMessage <- function(what, low, high, factor, labels)
{
  f <- if (is.numeric(factor) && length(factor) == 1L && is.finite(factor) && factor > 0) factor else 1
  unit <- labels[[as.character(f)]]
  if (is.null(unit)) {
    unit <- labels[[1]]
    f <- 1
  }
  shown <- function(x, up) {
    v <- x / f
    if (!is.finite(v)) return(as.character(x))
    # Whole numbers stay whole: "between 0 and 90 yr", not "0.0 and 90.0"
    r <- if (up) ceiling(v * 10) / 10 else floor(v * 10) / 10
    format(r, trim = TRUE, scientific = FALSE)
  }
  glue::glue("{what} must be between {shown(low, TRUE)} and {shown(high, FALSE)} {unit}")
}

checkNumericCovariates <- function(age, weight, height, errorFx = NULL,
                                   osmolality = OSMOLALITY_DEFAULT,
                                   creatinine = NULL,
                                   gestationalAge = NULL,
                                   albumin = NULL,
                                   ast = NULL,
                                   factorBaselines = NULL,
                                   ageUnit = UNIT_YEAR,
                                   weightUnit = UNIT_KG,
                                   heightUnit = UNIT_CM) {
  msg <- ""
  success <- TRUE
  # Each bound in the unit the box is showing, and named.  "Height must be
  # between 10 and 200" named no unit at all, so with inches selected it
  # refused 79 in while saying the range was 10 to 200 -- numbers in a unit
  # the user was not using (Shafer, 2026-12-13).  The same was true of age
  # in months and weight in pounds.
  if (!is_valid_number(age, MIN_AGE, MAX_AGE)) {
    msg <- covariateRangeMessage("Age", MIN_AGE, MAX_AGE, ageUnit, AGE_UNIT_LABELS)
    success <- FALSE
  }
  if (!is_valid_number(weight, MIN_WEIGHT, MAX_WEIGHT)) {
    msg <- covariateRangeMessage("Weight", MIN_WEIGHT, MAX_WEIGHT, weightUnit, WEIGHT_UNIT_LABELS)
    success <- FALSE
  }
  if (!is_valid_number(height, MIN_HEIGHT, MAX_HEIGHT)) {
    msg <- covariateRangeMessage("Height", MIN_HEIGHT, MAX_HEIGHT, heightUnit, HEIGHT_UNIT_LABELS)
    success <- FALSE
  }
  if (!is_valid_number(osmolality, MIN_OSMOLALITY, MAX_OSMOLALITY)) {
    msg <- glue::glue("Serum osmolality must be between {MIN_OSMOLALITY} and {MAX_OSMOLALITY} mOsm/kg")
    success <- FALSE
  }
  # Optional: blank (NA or NULL) means the assumed normal value.  NaN is not
  # blank and is rejected.
  if (!is.null(creatinine) &&
      !(length(creatinine) == 1 && is.na(creatinine) &&
        !(is.numeric(creatinine) && is.nan(creatinine))) &&
      !is_valid_number(creatinine, MIN_CREATININE, MAX_CREATININE)) {
    msg <- glue::glue("Serum creatinine must be between {MIN_CREATININE} and {MAX_CREATININE} mg/dL, or left blank")
    success <- FALSE
  }
  # Optional in the same way: blank means a term birth.
  if (!is.null(gestationalAge) &&
      !(length(gestationalAge) == 1 && is.na(gestationalAge) &&
        !(is.numeric(gestationalAge) && is.nan(gestationalAge))) &&
      !is_valid_number(gestationalAge, MIN_GESTATIONAL_AGE, MAX_GESTATIONAL_AGE)) {
    msg <- glue::glue("Gestational age at birth must be between {MIN_GESTATIONAL_AGE} and {MAX_GESTATIONAL_AGE} weeks, or left blank")
    success <- FALSE
  }
  # Optional in the same way: blank means each model's reference albumin.
  if (!is.null(albumin) &&
      !(length(albumin) == 1 && is.na(albumin) &&
        !(is.numeric(albumin) && is.nan(albumin))) &&
      !is_valid_number(albumin, MIN_ALBUMIN, MAX_ALBUMIN)) {
    msg <- glue::glue("Serum albumin must be between {MIN_ALBUMIN} and {MAX_ALBUMIN} g/dL, or left blank")
    success <- FALSE
  }
  # And the AST: blank means each model's reference.
  if (!is.null(ast) &&
      !(length(ast) == 1 && is.na(ast) && !(is.numeric(ast) && is.nan(ast))) &&
      !is_valid_number(ast, MIN_AST, MAX_AST)) {
    msg <- glue::glue("Serum AST must be between {MIN_AST} and {MAX_AST} U/L, or left blank")
    success <- FALSE
  }

  # And the clotting-factor baselines: blank means the model's source
  # population's (R/factorBaselines.R).
  for (name in intersect(names(factorBaselines), names(FACTOR_BASELINE_FIELDS))) {
    field <- FACTOR_BASELINE_FIELDS[[name]]
    value <- factorBaselines[[name]]
    if (!is.null(value) && !(length(value) == 1 && is.na(value) && !is.nan(value)) &&
        !is_valid_number(value, field$min, field$max)) {
      msg <- sprintf("%s must be between %s and %s %s, or left blank",
                     field$label, field$min, field$max, field$units)
      success <- FALSE
    }
  }

  if (nzchar(msg) && is.function(errorFx)) {
    errorFx(msg)
  }
  success
}

# The bookmark URL for the address bar, with the session's debug level kept
#
# The URL is rewritten as a bookmark on every change, and the bookmark has no
# debug parameter, so a reload used to lose ?debug=1 and the debug panel with
# it.  The level is put back when it differs from the configured one, in front
# of `_inputs_`, where Shiny's restore ignores it (after `_values_` it would be
# read as a bookmarked value).  Only the address bar gets it: the URL emailed
# with a slide, or copied from elsewhere, does not switch debugging on for
# whoever opens it.
#
# @param url the bookmark URL from onBookmarked()
# @param level the session's debug level (session$userData$debug(): a number
#   from the URL or config, a string from the debug menu)
# @param default the configured level (config$debug)
# The link the address bar is given for a bookmark, with the message to show
# if it is not the bookmark: a bookmark longer than the server accepts
# (MAX_BOOKMARK_URL_CHARS) cannot be reopened, so the address bar is left at
# the plain app address instead of a link that fails with 414.
bookmarkForAddressBar <- function(url) {
  if (nchar(url) <= MAX_BOOKMARK_URL_CHARS) return(list(url = url, problem = NULL))
  list(
    url = sub("\\?.*$", "", url),
    problem = paste0(
      "This session has too many settings to be saved in the address bar (",
      format(nchar(url), big.mark = ","), " characters; the limit is ",
      format(MAX_BOOKMARK_URL_CHARS, big.mark = ","),
      "). Simulate fewer drugs to get a link you can reopen or share."
    )
  )
}

withDebugQuery <- function(url, level, default = DEBUG_LEVEL_OFF) {
  if (is.null(default)) default <- DEBUG_LEVEL_OFF
  # The debug menu sends its level as a string
  level <- suppressWarnings(as.numeric(level))
  if (!is_valid_number(level) || isTRUE(level == default)) return(url)
  sep <- regexpr("?", url, fixed = TRUE)
  if (sep < 0) return(paste0(url, "?debug=", level))
  paste0(substr(url, 1, sep), "debug=", level, "&", substring(url, sep + 1))
}

# The debug level as one number from DEBUG_LEVEL_OFF to DEBUG_LEVEL_VERBOSE:
# from ?debug=, the Debug level menu (a string) or the config.  Anything that
# is not a number -- "?debug=abc", "?debug=" -- is `default`; a number past
# either end is that end.
debugLevel <- function(x, default = DEBUG_LEVEL_OFF) {
  level <- asScalarNumeric(x)
  if (length(level) != 1 || !is.finite(level)) return(default)
  min(max(round(level), DEBUG_LEVEL_OFF), DEBUG_LEVEL_VERBOSE)
}

# A plot click or hover as Shiny's plot sends it, reduced to what the app
# reads: one time `x` (minutes) and one panel `panelvar1`.  Anything else is
# no event, NULL: read as it came, a click with no panel ("if (yaxis ==
# ...)" on character(0)) ended the session (Carbon's UI audit, 2026-11-14,
# F6A).
plotEvent <- function(e) {
  if (!is.list(e)) return(NULL)
  x <- asScalarNumeric(e$x)
  panel <- asScalarString(e$panelvar1)
  if (!is.finite(x) || !nzchar(panel)) return(NULL)
  list(x = x, panelvar1 = panel)
}

# Is `x` what imgDrugTime() returns for a click on a panel: a list naming one
# drug (or added plot) and one time?  Before any click, and for a click that
# was no click (plotEvent()), it is not.  DrugTimeUnits() holds the last one,
# and the Edit doses dialog's buttons read its drug: from the "" it starts as,
# "$drug" ended the session (Carbon's UI audit, 2026-11-14, F6B).
isPlotTarget <- function(x) {
  is.list(x) && is.character(x$drug) && length(x$drug) == 1 && !is.na(x$drug) &&
    nzchar(x$drug) && is_valid_number(x$time)
}
