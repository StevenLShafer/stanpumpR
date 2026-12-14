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
