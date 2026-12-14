# A covariate's range is reported in the unit its box is showing, and the
# bounds are ones a person can have (Steven L. Shafer, 2026-12-13: "The
# height message needs units ... Let's pick reasonable units in
# centimeters, and give the unit. If the person chooses inches, let's
# convert the message to the equivalent inches").

test_that("the height bounds are heights a person can have", {
  # 10 cm is not a person; 200 cm refuses real adults -- 79 in among them,
  # which the old message refused while saying the range was 10 to 200
  # (ChatGPT's round-3 soak audit, finding 3).
  expect_equal(MIN_HEIGHT, 20)
  expect_equal(MAX_HEIGHT, 250)
  expect_true(is_valid_number(79 * UNIT_INCH, MIN_HEIGHT, MAX_HEIGHT))
  expect_true(is_valid_number(25, MIN_HEIGHT, MAX_HEIGHT))   # a premature infant
  expect_true(is_valid_number(251 - 1, MIN_HEIGHT, MAX_HEIGHT))
  expect_false(is_valid_number(10, MIN_HEIGHT, MAX_HEIGHT))
  expect_false(is_valid_number(251, MIN_HEIGHT, MAX_HEIGHT))
})

test_that("the message names the unit and converts the bounds", {
  expect_equal(covariateRangeMessage("Height", MIN_HEIGHT, MAX_HEIGHT, UNIT_CM, HEIGHT_UNIT_LABELS),
               "Height must be between 20 and 250 cm")
  expect_equal(covariateRangeMessage("Height", MIN_HEIGHT, MAX_HEIGHT, UNIT_INCH, HEIGHT_UNIT_LABELS),
               "Height must be between 7.9 and 98.4 in")
  expect_equal(covariateRangeMessage("Age", MIN_AGE, MAX_AGE, UNIT_YEAR, AGE_UNIT_LABELS),
               "Age must be between 0 and 90 yr")
  expect_match(covariateRangeMessage("Weight", MIN_WEIGHT, MAX_WEIGHT, UNIT_LB, WEIGHT_UNIT_LABELS),
               "^Weight must be between [0-9.]+ and [0-9.]+ lb$")
})

test_that("a converted bound is rounded inward, so the message admits nothing the check refuses", {
  for (spec in list(list(MIN_HEIGHT, MAX_HEIGHT, UNIT_INCH, HEIGHT_UNIT_LABELS),
                    list(MIN_WEIGHT, MAX_WEIGHT, UNIT_LB, WEIGHT_UNIT_LABELS),
                    list(MIN_AGE, MAX_AGE, UNIT_MONTH, AGE_UNIT_LABELS))) {
    m <- covariateRangeMessage("X", spec[[1]], spec[[2]], spec[[3]], spec[[4]])
    n <- as.numeric(regmatches(m, gregexpr("[0-9]+[.]?[0-9]*", m))[[1]])
    expect_length(n, 2)
    # Both ends of what the message says are inside what the check allows
    expect_true(is_valid_number(n[[1]] * spec[[3]], spec[[1]], spec[[2]]))
    expect_true(is_valid_number(n[[2]] * spec[[3]], spec[[1]], spec[[2]]))
  }
})

test_that("an unreadable unit falls back to the app's own, and still names it", {
  for (bad in list(NULL, NA, 0, -1, Inf, "in", c(1, 2), 1.7)) {
    m <- covariateRangeMessage("Height", MIN_HEIGHT, MAX_HEIGHT, bad, HEIGHT_UNIT_LABELS)
    expect_equal(m, "Height must be between 20 and 250 cm")
  }
})

test_that("the check reports the range in the unit it was given", {
  seen <- NULL
  # A height outside the range, with inches selected
  ok <- checkNumericCovariates(40, 70, 5 * UNIT_INCH, function(m) seen <<- m,
                               heightUnit = UNIT_INCH)
  expect_false(ok)
  expect_equal(seen, "Height must be between 7.9 and 98.4 in")
  # And in centimetres by default
  seen <- NULL
  expect_false(checkNumericCovariates(40, 70, 5, function(m) seen <<- m))
  expect_equal(seen, "Height must be between 20 and 250 cm")
  # A height that is fine in both
  expect_true(checkNumericCovariates(40, 70, 170, function(m) seen <<- m,
                                     heightUnit = UNIT_INCH))
})

# --- What the published contracts say must be what the server enforces ---
# The TCI API serves inst/api/openapi.json as its schema, and
# inst/apidocs/api.md is the Simulation API's reference; both named 10 to
# 200 cm while the code enforced the new range, so a client following
# either would refuse a patient the server accepts and send one it refuses
# (Devin's review of PR 1304).

test_that("the OpenAPI schema's covariate bounds are the ones the code enforces", {
  path <- system.file("api", "openapi.json", package = "stanpumpR")
  skip_if(!nzchar(path) || !file.exists(path))
  schema <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  bounds <- list(weight = c(MIN_WEIGHT, MAX_WEIGHT),
                 height = c(MIN_HEIGHT, MAX_HEIGHT),
                 age    = c(MIN_AGE, MAX_AGE))

  # Every query parameter of every path, by its own name
  seen <- character(0)
  for (p in schema$paths) for (op in p) for (par in op$parameters %or% list()) {
    want <- bounds[[par$name %or% ""]]
    if (is.null(want)) next
    seen <- c(seen, par$name)
    expect_equal(par$schema$minimum, want[[1]], label = paste("minimum of", par$name))
    expect_equal(par$schema$maximum, want[[2]], label = paste("maximum of", par$name))
  }
  expect_true(all(names(bounds) %in% seen))

  # And the same three wherever they are properties of a request body
  props <- function(x) {
    if (!is.list(x)) return(invisible(NULL))
    for (nm in names(x)) {
      want <- bounds[[nm %or% ""]]
      v <- x[[nm]]
      if (!is.null(want) && is.list(v) && !is.null(v$minimum)) {
        expect_equal(v$minimum, want[[1]], label = paste("body minimum of", nm))
        expect_equal(v$maximum, want[[2]], label = paste("body maximum of", nm))
      }
      props(v)
    }
  }
  props(schema)
})

test_that("the Simulation API's reference gives the same height range", {
  path <- system.file("apidocs", "api.md", package = "stanpumpR")
  skip_if(!nzchar(path) || !file.exists(path))
  md <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_true(grepl(sprintf("`height` | yes | %g\u2013%g cm", MIN_HEIGHT, MAX_HEIGHT), md, fixed = TRUE))
  expect_true(grepl(sprintf("`weight` | yes | %g\u2013%g kg", MIN_WEIGHT, MAX_WEIGHT), md, fixed = TRUE))
})

# ---------------------------------------------------------------------------
# The box's own limits do not fight the unit it is showing
# ---------------------------------------------------------------------------
# The browser reads min, max and an oninput clamp in whatever unit the box is
# SHOWING, and age, weight and height each have a unit selector beside them.
# Devin's review of PR 1304 found it on height; the same fault was on the
# other two, which Shafer ruled on, 2026-12-13: "Yes, fix age and weight
# message faults.  Those date back to when I was first starting on stanpumpR,
# nearly a decade ago.  We can be more careful now."

patientPageHtml <- function() {
  skip_if_not(utils::packageVersion("shiny") >= "1.10.0")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  as.character(htmltools::renderTags(app_ui()(list()))$html)
}

inputTag <- function(html, id) {
  tags <- regmatches(html, gregexpr("<input\\b[^>]*>", html, perl = TRUE))[[1]]
  hit <- grep(paste0("id=\"", id, "\""), tags, fixed = FALSE, value = TRUE)
  if (length(hit) == 0) "" else hit[[1]]
}

test_that("the three unit-bearing boxes carry no min or max of their own", {
  html <- patientPageHtml()
  for (id in c("age", "weight", "height")) {
    tag <- inputTag(html, id)
    expect_true(nzchar(tag), info = id)
    # A min or max here is read in the box's own unit, so it blocks or clamps
    # legal values whenever the selector is not the one the constant is in
    expect_false(grepl("\\bmin=", tag), info = id)
    expect_false(grepl("\\bmax=", tag), info = id)
  }
})

test_that("a box with ONE unit keeps its limits, the sweep not having gone too far", {
  html <- patientPageHtml()
  for (id in c("creatinine", "albumin", "ast", "osmolality", "gestationalAge")) {
    tag <- inputTag(html, id)
    if (!nzchar(tag)) next   # shown only for a drug that reads it
    expect_true(grepl("\\bmax=", tag), info = id)
  }
})

test_that("the PHI clamp is enforced, in the unit the box is showing", {
  html <- patientPageHtml()
  tag <- inputTag(html, "age")
  # It is still a clamp: MAX_AGE is the HIPAA threshold and the point is that
  # an identifying age is never typed at all
  expect_true(grepl("this.value", tag, fixed = TRUE))
  # ... but divided by the unit, 90 years being 1080 months.  Without this a
  # 100-month-old was silently rewritten to 90 months: 8 years 4 months
  # became 7 years 6 months, a change to the patient and not a refusal.
  expect_true(grepl("ageUnit", tag, fixed = TRUE))
  expect_true(grepl(paste0(MAX_AGE, " / f"), tag, fixed = TRUE))
})

test_that("the PHI note is about the age, not about the number in the box", {
  html <- patientPageHtml()
  # In months "input.age >= 90" fired at 90 MONTHS and told the user a
  # seven-year-old's age was identifiable.  The note now asks the clamp's own
  # question, so it appears exactly when the clamp bites: comparing the age in
  # years instead read 1080 months as 89.9999964 and hid the note at the cap.
  # (htmltools escapes >= to &gt;=, so the comparison is matched by its parts)
  expect_true(grepl(paste0("Math.floor(", MAX_AGE, " / input.ageUnit)"), html, fixed = TRUE))
  # The note's own old condition is gone.  Not the PATTERN: the pregnancy
  # panel beside it has always multiplied by the unit, which is right for a
  # band far from either cap -- it was the PHI note alone that read the box's
  # number as years.
  expect_false(grepl(paste0("input.age * input.ageUnit >= ", MAX_AGE), html, fixed = TRUE))
  expect_true(grepl("(input.age * input.ageUnit)", html, fixed = TRUE))
})
