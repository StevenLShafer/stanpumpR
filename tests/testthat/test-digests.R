# The digest cards' index, search, help section and API (R/digests.R).
# The cards themselves are not in the built package, so every test writes its
# own small folder of cards.

digestFixture <- function(dir = withr::local_tempdir(.local_envir = parent.frame()))
{
  writeLines(c(
    "---", "file: PMID_111.pdf", "pmid: 111", "doi: 10.1000/one",
    'citation: "Alpha A. A study of propofol clearance. J Test 2001;1:1-2."',
    "kind: pk-model", "drugs: [propofol, remifentanil]", "verification: matches",
    'source_read: "all pages"', "digest_by: Claude, 2026-01-01",
    "checked_against: stanpumpR master abc", "open_questions:",
    '  - "[source] The dose basis is not stated."',
    '  - "[decision] Whether the venous samples',
    '    are used."',
    "---", "", "# Alpha 2001: propofol clearance in adults", "",
    "## Study", "Twelve volunteers. Clearance was 1.8 L/min, a number found nowhere else: zebrafish."),
    file.path(dir, "PMID_111.md"))
  writeLines(c(
    "---", "file: PMID_111_mmc1.pdf", "pmid: 111", "doi: 10.1000/one",
    'citation: "Alpha A. Supplement to a study of propofol clearance."',
    "kind: other", "drugs: [propofol]", "verification: not-applicable",
    "---", "# Alpha 2001, supplement"),
    file.path(dir, "PMID_111_mmc1.md"))
  writeLines(c(
    "---", "file: NJ_label-x.pdf", "pmid: none", "doi: none-found",
    'citation: "Example label, 2020."', "kind: label", "drugs: []",
    "verification: discrepancy", "---", "# A label", "Says \"propofol\" once."),
    file.path(dir, "NJ_label-x.md"))
  writeLines("# not a card", file.path(dir, "README.md"))
  dir
}

test_that("a card's header, open questions and text are read", {
  index <- digestIndexBuild(digestFixture())
  expect_equal(index$catalog$card, c("NJ_label-x", "PMID_111", "PMID_111_mmc1"))
  one <- index$catalog[index$catalog$card == "PMID_111", ]
  expect_equal(one$pmid, "111")
  expect_equal(one$citation, "Alpha A. A study of propofol clearance. J Test 2001;1:1-2.")
  expect_equal(one$title, "Alpha 2001: propofol clearance in adults")
  expect_equal(one$drugs, "propofol; remifentanil")
  expect_equal(one$openQuestions, 2L)
  details <- index$details[[2]]
  expect_equal(details$openQuestions,
               c("[source] The dose basis is not stated.",
                 "[decision] Whether the venous samples are used."))
  expect_match(details$text, "zebrafish", fixed = TRUE)
  # a pmid of "none" is no pmid, and an empty drug list is no drug
  label <- index$catalog[index$catalog$card == "NJ_label-x", ]
  expect_equal(label$pmid, "")
  expect_equal(label$drugs, "")
})

test_that("a search needs every word, filters, ranks the title first and pages", {
  index <- digestIndexPrepare(digestIndexBuild(digestFixture()))
  all <- digestSearch(index = index)
  expect_equal(all$total, 3)
  expect_true(all$fullText)
  expect_equal(all$notice, DIGEST_NOTICE)

  r <- digestSearch("PROPOFOL clearance", index = index)
  expect_equal(r$results$card, c("PMID_111", "PMID_111_mmc1"))   # the title match first
  expect_equal(digestSearch("propofol zebrafish", index = index)$results$card, "PMID_111")
  expect_match(digestSearch("zebrafish", index = index)$results$snippet, "zebrafish", fixed = TRUE)
  expect_equal(digestSearch("nosuchword", index = index)$total, 0)

  expect_equal(digestSearch(drug = "Remifentanil", index = index)$results$card, "PMID_111")
  expect_equal(digestSearch(kind = "label", index = index)$results$card, "NJ_label-x")
  expect_equal(digestSearch(verification = "discrepancy", index = index)$results$card, "NJ_label-x")
  expect_equal(digestSearch(pmid = "111", index = index)$total, 2)
  # the text says propofol in the label, but its header lists no drug
  expect_false("NJ_label-x" %in% digestSearch(drug = "propofol", index = index)$results$card)

  page <- digestSearch(limit = 1, offset = 1, index = index)
  expect_equal(nrow(page$results), 1)
  expect_equal(page$total, 3)
  expect_equal(nrow(digestSearch(offset = 10, index = index)$results), 0)
  expect_match(r$results$url[1], "papers/digests/PMID_111.md", fixed = TRUE)
})

test_that("the catalog alone finds a card by its header and not by its text", {
  dir <- digestFixture()
  csv <- withr::local_tempfile(fileext = ".csv")
  expect_equal(digestCatalogWrite(dir, csv), 3)
  index <- digestIndex(path = "", catalogPath = csv)
  expect_null(index$details)
  r <- digestSearch("propofol", index = index)
  expect_false(r$fullText)
  expect_equal(r$total, 2)
  expect_equal(digestSearch("zebrafish", index = index)$total, 0)
  card <- digestCard("PMID_111", index)
  expect_null(card$text)
  expect_equal(card$openQuestionCount, 2L)
})

test_that("the catalog keeps an accented letter in any locale", {
  dir <- withr::local_tempdir()
  writeLines(enc2utf8(c("---", "pmid: 5", 'citation: "Mu\u00f1oz-Garc\u00eda J. A \"quoted\" title."',
                        "kind: review", "drugs: [propofol]", "verification: not-applicable",
                        "---", "# Mu\u00f1oz 2020")),
             file.path(dir, "PMID_5.md"), useBytes = TRUE)
  csv <- withr::local_tempfile(fileext = ".csv")
  withr::with_locale(c(LC_CTYPE = "C"), digestCatalogWrite(dir, csv))
  raw <- readLines(csv, encoding = "UTF-8", warn = FALSE)
  expect_false(any(grepl("<U+", raw, fixed = TRUE)))
  index <- digestIndex(path = "", catalogPath = csv)
  expect_equal(index$catalog$citation, "Mu\u00f1oz-Garc\u00eda J. A \"quoted\" title.")
  expect_equal(index$catalog$title, "Mu\u00f1oz 2020")
})

test_that("a card is found by its name in any case or by its paper's PMID", {
  index <- digestIndexPrepare(digestIndexBuild(digestFixture()))
  expect_equal(digestCard("pmid_111_MMC1", index)$card, "PMID_111_mmc1")
  # a bare PMID names the paper's own card, not its supplement's
  card <- digestCard("111", index)
  expect_equal(card$card, "PMID_111")
  expect_equal(as.character(card$drugs), c("propofol", "remifentanil"))
  expect_length(card$openQuestions, 2)
  expect_equal(card$notice, DIGEST_NOTICE)
  expect_null(digestCard("999", index))
})

test_that("a plain value ends at a YAML comment, and a quoted one keeps its #", {
  dir <- withr::local_tempdir()
  writeLines(c("---", "pmid: 7   # checked", 'citation: "Trial #2 of a drug."',
               "kind: other                 # clinical practice guideline",
               "drugs: [nitrousOxide]", "verification: matches # all of it",
               "---", "# A title"), file.path(dir, "PMID_7.md"))
  index <- digestIndexPrepare(digestIndexBuild(dir))
  expect_equal(index$catalog$kind, "other")
  expect_equal(index$catalog$verification, "matches")
  expect_equal(index$catalog$pmid, "7")
  expect_equal(index$catalog$citation, "Trial #2 of a drug.")
  expect_equal(digestSearch(kind = "other", index = index)$total, 1)
  # a card gives its drugs as the card spells them, as a search result does
  expect_equal(as.character(digestCard("7", index)$drugs), "nitrousOxide")
  expect_equal(digestSearch(drug = "nitrousoxide", index = index)$results$drugs, "nitrousOxide")
  # and a drug is matched whether or not its name is written with a space
  expect_equal(digestSearch(drug = "nitrous oxide", index = index)$total, 1)
  expect_match(helpDrugDigestsHTML("Nitrous Oxide", index), "Papers read", fixed = TRUE)
})

test_that("the notice says what Shafer asked it to say", {
  expect_match(DIGEST_NOTICE, "Claude", fixed = TRUE)
  expect_match(DIGEST_NOTICE, "endeavored to be careful", fixed = TRUE)
  expect_match(DIGEST_NOTICE, "have not been reviewed", fixed = TRUE)
  expect_match(DIGEST_NOTICE, "cannot guarantee the accuracy of the data extracted", fixed = TRUE)
  expect_match(DIGEST_NOTICE, "original papers", fixed = TRUE)
})

test_that("a drug's help page lists its cards under the notice, and nothing without any", {
  index <- digestIndexPrepare(digestIndexBuild(digestFixture()))
  html <- helpDrugDigestsHTML("propofol", index)
  expect_match(html, "Papers read for this drug", fixed = TRUE)
  expect_match(html, "2 digest cards name", fixed = TRUE)
  expect_match(html, "Pharmacokinetic models (1)", fixed = TRUE)
  expect_match(html, "Other (1)", fixed = TRUE)
  expect_match(html, "papers/digests/PMID_111.md", fixed = TRUE)
  expect_match(html, "(matches)", fixed = TRUE)
  expect_match(html, "have not been reviewed", fixed = TRUE)
  expect_equal(helpDrugDigestsHTML("ketamine", index), "")
  expect_equal(helpDrugDigestsHTML("propofol", NULL), "")
})

test_that("the shipped catalog reads, and names drugs the library has", {
  path <- digestCatalogPath()
  skip_if(!nzchar(path), "no digest catalog is installed")
  index <- digestIndex(path = "", catalogPath = path)
  expect_gt(nrow(index$catalog), 1000)
  expect_equal(names(index$catalog), DIGEST_CATALOG_COLUMNS)
  expect_gt(digestSearch(drug = "propofol", index = index)$total, 50)
  expect_match(helpDrugDigestsHTML("propofol", index), "Papers read for this drug", fixed = TRUE)
  # no kind carries a comment, and an inhaled agent's page lists its cards too
  expect_false(any(grepl("#", index$catalog$kind, fixed = TRUE)))
  skip_if(digestSearch(drug = "sevoflurane", index = index)$total == 0)
  expect_match(helpDrugPageHTML("sevoflurane"), "Papers read for this drug", fixed = TRUE)
})

test_that("the API serves the search, a card and the lists, each with the notice", {
  skip_if_not_installed("plumber")
  rds <- withr::local_tempfile(fileext = ".rds")
  digestIndexWrite(digestFixture(), rds)
  withr::local_envvar(STANPUMPR_DIGEST_INDEX = rds)
  pr <- apiRouter()
  get <- function(path, query = "") {
    res <- pr$call(rookRequest("GET", path, query = query))
    list(status = res$status, body = jsonlite::fromJSON(res$body, simplifyVector = FALSE))
  }
  health <- get("/digests/v1/health")
  expect_equal(health$status, 200)
  expect_equal(health$body$cards, 3)
  expect_equal(health$body$notice, DIGEST_NOTICE)
  expect_true(health$body$fullText)

  s <- get("/digests/v1/search", "?q=propofol+zebrafish")
  expect_equal(s$status, 200)
  expect_equal(s$body$total, 1)
  expect_equal(s$body$results[[1]]$card, "PMID_111")
  expect_equal(unlist(s$body$results[[1]]$drugs), c("propofol", "remifentanil"))
  expect_equal(s$body$notice, DIGEST_NOTICE)
  expect_equal(get("/digests/v1/search", "?drug=propofol&kind=other")$body$total, 1)
  # one result is still an array, and so is one drug
  one <- get("/digests/v1/search", "?kind=other")$body
  expect_length(one$results, 1)
  expect_equal(one$results[[1]]$drugs, list("propofol"))

  odd <- get("/digests/v1/search", "?q=propofol&colour=red")
  expect_match(unlist(odd$body$warnings), "colour", fixed = TRUE)
  expect_equal(get("/digests/v1/search", "?limit=0")$status, 400)
  expect_equal(get("/digests/v1/search", "?limit=1000")$status, 400)
  expect_equal(get("/digests/v1/search", "?pmid=abc")$status, 400)

  card <- get("/digests/v1/cards/111")
  expect_equal(card$status, 200)
  expect_equal(card$body$card, "PMID_111")
  expect_length(card$body$openQuestions, 2)
  expect_match(card$body$text, "zebrafish", fixed = TRUE)
  expect_equal(card$body$notice, DIGEST_NOTICE)
  missing <- get("/digests/v1/cards/PMID_999")
  expect_equal(missing$status, 404)
  expect_match(missing$body$error, "PMID_999", fixed = TRUE)
  expect_equal(missing$body$notice, DIGEST_NOTICE)
  expect_equal(get("/digests/v1/search", "?limit=0")$body$notice, DIGEST_NOTICE)

  # an answer past the host's response limit is a 413 that still has the notice
  withr::with_envvar(c(STANPUMPR_API_MAX_RESPONSE_BYTES = "600"), {
    large <- get("/digests/v1/cards/111")
    expect_equal(large$status, 413)
    expect_match(large$body$error, "delivers at most", fixed = TRUE)
    expect_equal(large$body$notice, DIGEST_NOTICE)
    expect_equal(get("/digests/v1/search", "?q=propofol")$status, 413)
  })

  drugs <- get("/digests/v1/drugs")$body
  expect_equal(drugs$drugs[[1]], list(drug = "propofol", cards = 2L))
  kinds <- get("/digests/v1/kinds")$body
  expect_setequal(vapply(kinds$kinds, function(k) k$kind, ""), c("pk-model", "other", "label"))
  expect_equal(get("/digests/v1/nothing")$status, 404)
  # the other APIs are still where they were
  expect_equal(get("/gas/v1/health")$status, 200)
})

test_that("a server with no index says so", {
  skip_if_not_installed("plumber")
  withr::local_envvar(STANPUMPR_DIGEST_INDEX = "")
  local_mocked_bindings(digestCatalogPath = function() "")
  pr <- apiRouter()
  res <- pr$call(rookRequest("GET", "/digests/v1/search", query = "?q=x"))
  expect_equal(res$status, 503)
  health <- pr$call(rookRequest("GET", "/digests/v1/health"))
  expect_equal(health$status, 200)
  expect_equal(jsonlite::fromJSON(health$body)$cards, 0)
})

# ChatGPT's audit of the live API at 90c8d70 (2026-12-26), each reproduced on
# the two real cards before it was fixed.

test_that("a header whose closing mark is on its last line is still a header (D1)", {
  card <- digestParseCard(c(
    "---", "pmid: 25162818", "kind: clinical-trial", "drugs: [raltegravir]",
    "verification: matches", "open_questions:", '  - "[decision] Keep?"---', "",
    "# Watts 2014", "Text."), "PMID_25162818")
  expect_equal(card$pmid, "25162818")
  expect_equal(card$kind, "clinical-trial")
  expect_equal(card$drugs, "raltegravir")
  expect_equal(card$verification, "matches")
  expect_equal(card$openQuestions, "[decision] Keep?")
  expect_equal(card$title, "Watts 2014")
  # a file that is no card is still none: a rule in its text is not a header's end
  none <- digestParseCard(c("---", "", "Some text", "more ---", "# T"), "X")
  expect_equal(none$kind, "")
})

test_that("a comment on a line of its own belongs to no field (D2)", {
  dir <- withr::local_tempdir()
  writeLines(c("---", "pmid: 1642341", "# doi: unknown", "#   a second note",
               "kind: pd-study", "drugs: [thiopental]", "---", "# Hung 1992"),
             file.path(dir, "PMID_1642341.md"))
  index <- digestIndexPrepare(digestIndexBuild(dir))
  expect_equal(index$catalog$pmid, "1642341")
  expect_equal(digestSearch(pmid = "1642341", index = index)$total, 1)
  expect_equal(digestCard("1642341", index = index)$card, "PMID_1642341")
  expect_equal(digestCard("PMID_1642341", index = index)$kind, "pd-study")
})

test_that("a quoted item of a one-line list keeps its comma (D4)", {
  card <- digestParseCard(c(
    "---", "pmid: 7", 'citation: "Smith: study #2"', "drugs: [propofol, nitrousOxide]",
    "kind: review", "open_questions: [\"[source] Dose, route?\", 'a, b', plain]", "---", "# Smith"),
    "PMID_7")
  expect_equal(card$citation, "Smith: study #2")
  expect_equal(card$drugs, c("propofol", "nitrousOxide"))
  expect_equal(card$openQuestions, c("[source] Dose, route?", "a, b", "plain"))
  # an apostrophe inside a plain item is a letter, not a quote (CodeRabbit on PR 1435)
  plain <- digestParseCard(c("---", "pmid: 8", "open_questions: [What's uncertain?, Is follow-up needed?]",
                             "doi: null", "---", "# T"), "PMID_8")
  expect_equal(plain$openQuestions, c("What's uncertain?", "Is follow-up needed?"))
  # and `doi: null` is no DOI, not one spelled "null"
  expect_equal(plain$doi, "")
})

test_that("a drug the cards spell two ways is counted as it is found (D3)", {
  dir <- withr::local_tempdir()
  one <- function(name, drugs) writeLines(
    c("---", "pmid: none", "kind: other", paste0("drugs: [", drugs, "]"), "---", paste("#", name)),
    file.path(dir, paste0(name, ".md")))
  one("A", "nitrousOxide"); one("B", "nitrous oxide"); one("C", "nitrousOxide, propofol")
  one("D", "nitrousOxide, nitrous oxide")   # both spellings in one card: one card
  index <- digestIndexPrepare(digestIndexBuild(dir))
  counts <- digestDrugCounts(index)
  expect_equal(counts$drug, c("nitrousoxide", "propofol"))
  expect_equal(counts$cards, c(4L, 1L))
  # each count is what a search for the drug finds
  for (i in seq_len(nrow(counts)))
    expect_equal(digestSearch(drug = counts$drug[i], index = index)$total, counts$cards[i])
  expect_equal(digestSearch(drug = "Nitrous Oxide", index = index)$total, 4)
})

# ---- Gemini's API audit of 2026-12-26 (build a7ac4eb), A4 --------------------

test_that("a comment after a list, a list on the next line and a quoted value on two lines are read", {
  card <- function(...) digestParseCard(c("---", "file: a.pdf", ..., "---", "# T", "text"), "PMID_1")
  # 81 cards on master wrote `drugs: [x]   # a note`, were read as having no
  # drug, and so were on no drug's page and under no `drug=` filter
  expect_equal(card("drugs: [propofol, fentanyl]   # main agents")$drugs, c("propofol", "fentanyl"))
  expect_length(card("drugs: []   # no drug")$drugs, 0)
  expect_equal(card("drugs:", "  [propofol, fentanyl]")$drugs, c("propofol", "fentanyl"))
  expect_equal(card("drugs:", "  - propofol # main", "  - fentanyl")$drugs, c("propofol", "fentanyl"))
  expect_equal(card('drugs: ["a, b", c] # two')$drugs, c("a, b", "c"))
  expect_equal(card('doi: ""   # not printed')$doi, "")
  # a quoted value keeps its own "#", on its first line or a later one
  expect_equal(card('citation: "Smith J. Trial', '  #2 of propofol."')$citation,
               "Smith J. Trial #2 of propofol.")
  expect_equal(card('citation: "Smith J. Trial', '  two of propofol."   # checked')$citation,
               "Smith J. Trial two of propofol.")
  expect_equal(card('citation: "Trial #2"', "kind: pk # a note", "# a comment", "pmid: 12")[c("citation", "kind", "pmid")],
               list(citation = "Trial #2", kind = "pk", pmid = "12"))
  expect_equal(card("open_questions:", '  - "[decision] is C# 5 right', '    on page 2?"', "  - plain # note")$openQuestions,
               c("[decision] is C# 5 right on page 2?", "plain"))
})

# ---- Devin's API audit of 2026-12-26 (build e59fe92), B2 and B3 --------------

test_that("more words than are searched for is refused, not cut (B3)", {
  index <- digestIndexPrepare(digestIndexBuild(digestFixture()))
  ten <- paste(letters[1:10], collapse = " ")
  expect_no_error(digestSearch(ten, index = index))
  # a word repeated, in any case, is one word
  expect_no_error(digestSearch(paste(ten, "A j"), index = index))
  # the eleventh was dropped, so a card without it was returned
  expect_error(digestSearch(paste(ten, "zzzznonexistentword999"), index = index),
               "more than 10 different words", class = "stanpumpr_api_error")
  # nor is a long `q` cut before its words are counted (Devin on PR 1444)
  long <- paste(c(sprintf("w%02d%s", 1:10, strrep("x", 16)), "zzzznonexistent"), collapse = " ")
  expect_gt(nchar(long), 200)
  expect_error(digestSearch(long, index = index), "longer than 200 characters",
               class = "stanpumpr_api_error")
})

test_that("a name or a query string that cannot be decoded is a 400 with the notice (B2)", {
  skip_if_not_installed("plumber")
  rds <- withr::local_tempfile(fileext = ".rds")
  digestIndexWrite(digestFixture(), rds)
  withr::local_envvar(STANPUMPR_DIGEST_INDEX = rds)
  pr <- apiRouter()
  for (request in list(c("/digests/v1/search", "?q=foo%00bar"),
                       c("/digests/v1/search", "?drug=foo%00bar"),
                       c("/digests/v1/cards/foo%00bar", ""),
                       c("/digests/v1/cards/foo%ZZbar", ""))) {
    res <- suppressMessages(pr$call(rookRequest("GET", request[1], query = request[2])))
    body <- jsonlite::fromJSON(res$body)
    expect_equal(res$status, 400L, info = paste(request, collapse = ""))
    expect_equal(body$notice, DIGEST_NOTICE)
    expect_false(grepl("Internal", body$error))
  }
  # a prefix without its slash is answered as its API answers (Devin on PR
  # 1444 expected otherwise; it did not reproduce, and this holds it)
  bare <- pr$call(rookRequest("GET", "/digests/v1", query = "?x=%00"))
  expect_equal(bare$status, 400L)
  expect_equal(jsonlite::fromJSON(bare$body)$notice, DIGEST_NOTICE)
  tci <- suppressMessages(pr$call(rookRequest("GET", "/tci/v1", query = "?x=%00")))
  expect_equal(jsonlite::fromJSON(tci$body, simplifyVector = FALSE)$errors[[1]]$code, "INTERNAL")
  # a percent sign that is itself encoded is an ordinary word
  expect_equal(pr$call(rookRequest("GET", "/digests/v1/search", query = "?q=100%25"))$status, 200L)
})

# ---- ChatGPT's second security audit, 2026-12-27 (build e5e23ac), F7 ---------

test_that("a query that is not UTF-8 is a 400 with the notice, not a 500", {
  skip_if_not_installed("plumber")
  rds <- withr::local_tempfile(fileext = ".rds")
  digestIndexWrite(digestFixture(), rds)
  withr::local_envvar(STANPUMPR_DIGEST_INDEX = rds)
  pr <- apiRouter()
  for (query in c("?q=%FF", "?drug=%FF", "?q=propofol%C3")) {
    res <- suppressMessages(pr$call(rookRequest("GET", "/digests/v1/search", query = query)))
    body <- jsonlite::fromJSON(res$body)
    expect_equal(res$status, 400L, info = query)
    expect_equal(body$notice, DIGEST_NOTICE)
    expect_false(grepl("Internal", body$error))
  }
})
