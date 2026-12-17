# A paper that models more than one drug is refused (Steven L. Shafer,
# 2026-12-13: "A paper with 2 drugs needs to be rejected by single paper
# review, on the basis that only single drugs are validated ... rejected
# with a note requesting that the user send me the paper").

twoDrugs <- function(x = paperReviewExample(), drugs = list("sugammadex", "rocuronium")) {
  x$drug$drugs_modelled <- drugs
  x
}

test_that("the drugs a paper models are read from its own field", {
  expect_equal(paperReviewSeveralDrugs(twoDrugs()), c("sugammadex", "rocuronium"))
  # One drug, or none said, is a paper of one drug -- which is what every
  # reply said before the field existed, so an older extraction is reviewed
  # exactly as it was.
  expect_length(paperReviewSeveralDrugs(paperReviewExample()), 0L)
  expect_length(paperReviewSeveralDrugs(twoDrugs(drugs = list("propofol"))), 1L)
  expect_length(paperReviewSeveralDrugs(twoDrugs(drugs = list())), 0L)

  # Untrusted shape: the reply is checked, not trusted
  expect_length(paperReviewSeveralDrugs(twoDrugs(drugs = list("", "  ", NA))), 0L)
  expect_length(paperReviewSeveralDrugs(twoDrugs(drugs = "propofol")), 1L)
  expect_length(paperReviewSeveralDrugs(NULL), 0L)
  expect_length(paperReviewSeveralDrugs(list()), 0L)

  # The same drug written twice is one drug, not two, so a paper is not
  # refused for a difference of case or a trailing space
  expect_equal(paperReviewSeveralDrugs(twoDrugs(drugs = list("Propofol", "propofol "))),
               "Propofol")
})

test_that("such a paper is refused before a model is built from it", {
  r <- paperReviewRun(twoDrugs())
  expect_equal(r$severalDrugs, c("sugammadex", "rocuronium"))
  # None of the model's checks ran
  expect_null(r$identifiability)
  expect_null(r$models)
  expect_null(r$consistency)
  # A paper of one drug is reviewed as before
  ordinary <- paperReviewRun(paperReviewExample())
  expect_null(ordinary$severalDrugs)
  expect_false(is.null(ordinary$identifiability))
})

test_that("the report says which drugs, and where to send the paper", {
  html <- as.character(paperReviewReportTags(paperReviewRun(twoDrugs()), plots = FALSE))
  expect_true(grepl("more than one drug", html, fixed = TRUE))
  expect_true(grepl("sugammadex, rocuronium", html, fixed = TRUE))
  expect_true(grepl(PAPER_REVIEW_CONTACT_EMAIL, html, fixed = TRUE))
  expect_true(grepl(paste0("mailto:", PAPER_REVIEW_CONTACT_EMAIL), html, fixed = TRUE))
  # What Claude read is still shown, so the reviewer can see whether the
  # refusal was right; the model's own checks are not
  expect_true(grepl("What Claude extracted", html, fixed = TRUE))
  expect_false(grepl("Identifiability", html, fixed = TRUE))
})

test_that("the schema asks for the field, so a reply can fill it", {
  json <- jsonlite::toJSON(paperReviewSchema(), auto_unbox = TRUE, null = "null")
  expect_true(grepl("drugs_modelled", json, fixed = TRUE))
  # The distinction the field rests on: a substance only DOSED is not a
  # drug the paper models, and several populations are not several drugs
  expect_true(grepl("other_drug", json, fixed = TRUE))
  expect_true(grepl("several populations is still ONE drug", json, fixed = TRUE))
})

test_that("the message names the drugs and the address", {
  m <- paperReviewSeveralDrugsMessage(c("sugammadex", "rocuronium"))
  expect_true(grepl("sugammadex, rocuronium", m, fixed = TRUE))
  expect_true(grepl(PAPER_REVIEW_CONTACT_EMAIL, m, fixed = TRUE))
  expect_true(grepl("one drug at a time", m, fixed = TRUE))
})

test_that("the refusal shows what was read even when no parameter was", {
  # A paper whose parameters Claude could not read still has regimens, and
  # those are exactly what a reader checks the refusal against (Devin's
  # review of PR 1303).
  x <- twoDrugs()
  x$parameters <- list()
  x$covariate_effects <- list()
  html <- as.character(paperReviewReportTags(paperReviewRun(x), plots = FALSE))
  expect_true(grepl("What Claude extracted", html, fixed = TRUE))
  expect_true(grepl("Regimens", html, fixed = TRUE))

  # With nothing read at all, the refusal stands on its own
  y <- twoDrugs()
  y$parameters <- list(); y$covariate_effects <- list(); y$regimens <- list()
  bare <- as.character(paperReviewReportTags(paperReviewRun(y), plots = FALSE))
  expect_false(grepl("What Claude extracted", bare, fixed = TRUE))
  expect_true(grepl("more than one drug", bare, fixed = TRUE))
})

test_that("the simulator's note does not claim a model a refused paper has not got", {
  # The note read "the paper's model, built in this session's memory"
  # beside a simulator refusing to build one (CodeRabbit's review of PR
  # 1303).  r$drug is NULL for a refused paper, so the name was blank and
  # the sentence was still there.
  r <- paperReviewRun(twoDrugs())
  expect_null(r$drug)
  expect_true(length(r$severalDrugs) > 1)
})
