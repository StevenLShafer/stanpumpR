# The digest cards, made searchable.
#
# papers/digests/ holds one Markdown card per paper stanpumpR's models were
# built from or checked against: facts and paraphrase, never a copy of the
# paper.  They are public, and were reachable only by browsing the repository.
# Steven L. Shafer, 2026-12-25: "Those are a unique resource, and I think
# burying them in the GitHub repository loses a small aliquot of their value
# to the clinical and research communities that I'm writing this for."
#
# Two indexes, because the cards are not in the built package (papers/ is in
# .Rbuildignore):
#
#   the catalog   inst/extdata/digestIndex.csv, one row per card: what its
#                 header says, and its title.  It ships with the package, so
#                 the Help tab's drug pages and a server without the cards
#                 can list and find cards by citation, title and drug.  It is
#                 rebuilt WEEKLY (data-raw/digestIndex.R, the workflow
#                 digest-index.yaml), not with every pull request that adds a
#                 card (Shafer, the same day: "Perhaps the indexing should be
#                 done only once a week, not on every PR"), so it may be up
#                 to a week behind the cards.  No test holds it to the cards
#                 for that reason.
#
#   the full index  an .rds of the catalog plus every card's open questions
#                 and whole text, built where the cards are (the API's
#                 container, at image build) and named to the running
#                 service by the environment variable DIGEST_INDEX_ENV.  It
#                 is what makes the text searchable and a card readable
#                 through the API.
#
# Everything is exposed, open questions included (Shafer: "Yes, expose the
# open questions and everything else. Transparency is a critical component of
# science and clinical medicine"), and every response carries DIGEST_NOTICE.

DIGEST_NOTICE <- paste(
  "These digests were written by Claude, an AI model made by Anthropic, for the stanpumpR project.",
  "We have endeavored to be careful in creating them, but most have not been reviewed by",
  "Steven L. Shafer or by another large language model.",
  "We cannot guarantee the accuracy of the data extracted from the papers,",
  "and we cannot guarantee the accuracy of the original papers either.",
  "A digest points to its paper; it does not replace reading it.")

DIGEST_INDEX_ENV <- "STANPUMPR_DIGEST_INDEX"
DIGEST_API_VERSION <- "1"
DIGEST_SEARCH_LIMIT_DEFAULT <- 20L
DIGEST_SEARCH_LIMIT_MAX <- 100L
DIGEST_SEARCH_MAX_TERMS <- 10L
DIGEST_SEARCH_MAX_CHARS <- 200L
DIGEST_SNIPPET_CHARS <- 120L
DIGEST_CATALOG_COLUMNS <- c("card", "pmid", "doi", "citation", "title", "kind", "drugs",
                            "verification", "openQuestions")

# One card's header and body.  The header is the YAML between the first two
# lines of "---"; it is read here line by line, not with a YAML parser, so
# that one card with an unusual line costs that line and not the card.
digestParseCard <- function(lines, card)
{
  marks <- which(lines == "---")
  # A header whose closing "---" was written onto the end of its last line
  # (PMID_25162818: `  - "[decision] ..."---`) had one mark, so the card had
  # no header at all: no PubMed identifier, kind, drugs or open questions,
  # and no filter found it (ChatGPT's API audit, 2026-12-26, D1).  The mark
  # is taken off that line and put on a line of its own.
  if (length(marks) < 2 && length(lines) > 1 && lines[1] == "---") {
    blank <- which(!nzchar(trimws(lines)))
    blank <- blank[blank > 1]
    attached <- grep("---\\s*$", lines)
    attached <- attached[attached > 1 & (if (length(blank)) attached < blank[1] else TRUE)]
    if (length(attached)) {
      at <- attached[1]
      lines <- c(lines[seq_len(at - 1)], sub("---\\s*$", "", lines[at]), "---", lines[-seq_len(at)])
      marks <- which(lines == "---")
    }
  }
  header <- if (length(marks) >= 2 && marks[1] == 1) lines[seq_len(marks[2] - 1)[-1]] else character(0)
  body <- if (length(marks) >= 2 && marks[1] == 1) lines[-seq_len(marks[2])] else lines
  # a line that is only a YAML comment belongs to no field: after
  # `pmid: 1642341` one was read as the rest of the identifier, which then
  # was not a number, and the card could not be found by its PubMed
  # identifier (the same audit, D2)
  # (but not a line of a quoted value that is still open, where "#" is the
  # value's own text; Gemini's API audit, 2026-12-26, A4)
  closes <- function(text, q) grepl(paste0("(^|[^\\\\])", q, "(\\s+#.*)?$"), text)
  open <- ""
  comment <- logical(length(header))
  for (i in seq_along(header)) {
    line <- trimws(header[i])
    if (nzchar(open)) {
      if (closes(line, open)) open <- ""
      next
    }
    if (startsWith(line, "#")) { comment[i] <- TRUE; next }
    start <- sub("^([A-Za-z_]+:|-)\\s*", "", line)
    q <- substr(start, 1, 1)
    if (q %in% c("\"", "'") && !closes(substring(start, 2), q)) open <- q
  }
  header <- header[!comment]
  starts <- grep("^[A-Za-z_]+:", header)
  fields <- list()
  for (i in seq_along(starts)) {
    last <- if (i < length(starts)) starts[i + 1] - 1 else length(header)
    key <- sub(":.*$", "", header[starts[i]])
    first <- trimws(sub("^[A-Za-z_]+:", "", header[starts[i]]))
    rest <- if (last > starts[i]) header[(starts[i] + 1):last] else character(0)
    fields[[key]] <- c(if (nzchar(first)) first, rest)
  }
  unquote <- function(x) {
    x <- trimws(x)
    quoted <- grepl('^".*"$', x) | grepl("^'.*'$", x)
    x[quoted] <- substr(x[quoted], 2, nchar(x[quoted]) - 1)
    gsub('\\\\"', '"', x)
  }
  # a plain (unquoted) value ends at a YAML comment, " #": two cards wrote
  # `kind: other   # clinical practice guideline`, which a filter on "other"
  # missed and /kinds listed as a kind of its own (Devin on PR 1430)
  uncomment <- function(x) {
    plain <- !grepl("^\\s*[\"']", x)
    x[plain] <- sub("\\s+#.*$", "", x[plain])
    x
  }
  # One value from the lines it was written on.  A quoted value is put on
  # one line before its quotes are read: taken line by line, the first line
  # of a quoted citation kept its opening quote and a later line starting
  # with "#" was dropped as a comment (Gemini's API audit, 2026-12-26, A4).
  # A comment may follow the closing quote.
  value <- function(v) {
    v <- trimws(v)
    if (!length(v)) return("")
    if (!grepl("^[\"']", v[1])) return(paste(unquote(uncomment(v)), collapse = " "))
    x <- paste(v, collapse = " ")
    q <- substr(x, 1, 1)
    if (substr(x, nchar(x), nchar(x)) != q) x <- sub(paste0("(", q, ")\\s+#.*$"), "\\1", x)
    unquote(x)
  }
  one <- function(key) {
    v <- fields[[key]]
    if (is.null(v)) "" else value(v)
  }
  many <- function(key) {
    v <- fields[[key]]
    if (is.null(v)) return(character(0))
    if (length(v) && startsWith(trimws(v[1]), "[")) {
      # a list in brackets, split at the commas that are outside quotes (a
      # quoted question with a comma in it is one question; ChatGPT's API
      # audit, 2026-12-26, D4).  It ends at its closing bracket, not at the
      # end of the line: `drugs: [ramipril]   # catalogue row only` was read
      # as no list at all, so 81 cards had no drug and were on no drug's
      # page; and it may start on the line after its key (Gemini's API
      # audit, 2026-12-26, A4).
      # (a quote opens only at the start of an item: the apostrophe of
      # `What's uncertain?` is a letter of a plain item; CodeRabbit on PR 1435)
      whole <- strsplit(paste(trimws(v), collapse = " "), "", fixed = TRUE)[[1]]
      quote <- ""
      atStart <- TRUE
      close <- length(whole) + 1L
      for (i in seq_along(whole)[-1]) {
        ch <- whole[i]
        if (nzchar(quote)) { if (ch == quote && whole[i - 1] != "\\") quote <- "" }
        else if (atStart && ch %in% c("\"", "'")) quote <- ch
        else if (ch == "]") { close <- i; break }
        else if (ch == ",") { atStart <- TRUE; next }
        if (!grepl("\\s", ch)) atStart <- FALSE
      }
      inner <- whole[seq_len(close - 1L)[-1]]
      quote <- ""
      atStart <- TRUE
      piece <- integer(length(inner))
      n <- 1L
      for (i in seq_along(inner)) {
        ch <- inner[i]
        if (nzchar(quote)) { if (ch == quote && inner[i - 1] != "\\") quote <- "" }
        else if (atStart && ch %in% c("\"", "'")) quote <- ch
        else if (ch == ",") { n <- n + 1L; piece[i] <- 0L; atStart <- TRUE; next }
        if (!grepl("\\s", ch)) atStart <- FALSE
        piece[i] <- n
      }
      v <- vapply(split(inner[piece > 0], piece[piece > 0]), paste, character(1), collapse = "",
                  USE.NAMES = FALSE)
    } else {
      # a block list: each item starts with "- ", and a line that does not
      # continues the item before it
      item <- cumsum(grepl("^\\s*-\\s+", v))
      v <- vapply(split(sub("^\\s*-\\s+", "", v)[item > 0], item[item > 0]),
                  value, character(1), USE.NAMES = FALSE)
      return(v[nzchar(v)])
    }
    v <- unquote(v)
    v[nzchar(v)]
  }
  title <- grep("^#\\s+", body, value = TRUE)
  pmid <- one("pmid")
  list(card = card,
       pmid = if (grepl("^[0-9]+$", pmid)) pmid else "",
       # `doi: null` is YAML for no value, not a DOI spelled "null"
       doi = if (tolower(one("doi")) %in% c("null", "~")) "" else one("doi"),
       citation = one("citation"),
       title = if (length(title)) trimws(sub("^#\\s+", "", title[1])) else "",
       kind = one("kind"),
       drugs = many("drugs"),
       verification = one("verification"),
       sourceRead = one("source_read"),
       digestBy = one("digest_by"),
       checkedAgainst = one("checked_against"),
       openQuestions = many("open_questions"),
       text = paste(body, collapse = "\n"))
}

#' Build the index of the digest cards
#'
#' Reads every card in a folder of digest cards (`papers/digests` of a
#' checkout of the repository) into the index the digest search works on.
#'
#' @param dir the folder holding the cards, one Markdown file each
#' @returns a list: `catalog`, a data frame with one row per card (`card`,
#'   `pmid`, `doi`, `citation`, `title`, `kind`, `drugs` joined by "; ",
#'   `verification`, `openQuestions`, their number); `details`, a list per
#'   card of the header's other fields, its open questions and its text; and
#'   `built`, the time it was built
#' @noRd
digestIndexBuild <- function(dir)
{
  files <- sort(list.files(dir, pattern = "\\.md$", full.names = TRUE))
  files <- files[basename(files) != "README.md"]
  cards <- lapply(files, function(f)
    digestParseCard(readLines(f, warn = FALSE, encoding = "UTF-8"), sub("\\.md$", "", basename(f))))
  field <- function(name) vapply(cards, function(c) c[[name]], character(1))
  catalog <- data.frame(
    card = field("card"), pmid = field("pmid"), doi = field("doi"),
    citation = field("citation"), title = field("title"), kind = field("kind"),
    drugs = vapply(cards, function(c) paste(c$drugs, collapse = "; "), character(1)),
    verification = field("verification"),
    openQuestions = vapply(cards, function(c) length(c$openQuestions), integer(1)),
    stringsAsFactors = FALSE)
  list(catalog = catalog,
       details = lapply(cards, function(c)
         c[c("sourceRead", "digestBy", "checkedAgainst", "openQuestions", "text")]),
       built = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
}

# Write the full index (for the API's container) or the catalog alone (the
# file the package ships).
digestIndexWrite <- function(dir, path)
{
  index <- digestIndexBuild(dir)
  saveRDS(index, path)
  invisible(nrow(index$catalog))
}

digestCatalogWrite <- function(dir, path)
{
  catalog <- digestIndexBuild(dir)$catalog
  # written as UTF-8 bytes whatever the locale: write.csv() in a C locale (a
  # CI runner, Rscript --vanilla in a container) writes an accented letter
  # as "<U+00ED>", which the help page then showed in authors' names
  quote <- function(x) paste0('"', gsub('"', '""', enc2utf8(as.character(x)), fixed = TRUE), '"')
  lines <- c(paste(quote(names(catalog)), collapse = ","),
             do.call(paste, c(lapply(catalog, quote), sep = ",")))
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  invisible(nrow(catalog))
}

digestCatalogPath <- function() system.file("extdata", "digestIndex.csv", package = "stanpumpR")

.digestCache <- new.env(parent = emptyenv())

# The index in force: the full one the environment names, else the catalog
# the package ships (details NULL), else NULL.  Read once per process.
digestIndex <- function(path = Sys.getenv(DIGEST_INDEX_ENV, ""), catalogPath = digestCatalogPath())
{
  key <- paste(path, catalogPath, sep = "|")
  if (identical(.digestCache$key, key)) return(.digestCache$index)
  index <- NULL
  if (nzchar(path) && file.exists(path))
    index <- tryCatch(readRDS(path), error = function(e) {
      message("The digest index at ", path, " could not be read: ", conditionMessage(e))
      NULL
    })
  if (is.null(index) && nzchar(catalogPath) && file.exists(catalogPath)) {
    catalog <- utils::read.csv(catalogPath, stringsAsFactors = FALSE, encoding = "UTF-8",
                               colClasses = "character", na.strings = character(0))
    catalog$openQuestions <- suppressWarnings(as.integer(catalog$openQuestions))
    index <- list(catalog = catalog, details = NULL,
                  built = format(file.mtime(catalogPath), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  }
  if (!is.null(index)) index <- digestIndexPrepare(index)
  .digestCache$key <- key
  .digestCache$index <- index
  index
}

# What a search reads, worked out once: each card's drugs as a list, and the
# text lower-cased
digestIndexPrepare <- function(index)
{
  c <- index$catalog
  index$drugList <- lapply(strsplit(tolower(c$drugs), ";", fixed = TRUE), trimws)
  # what a drug is matched on: a card may write "nitrous oxide" where the
  # library's name is nitrousOxide (CodeRabbit on PR 1432)
  index$drugKeys <- lapply(index$drugList, digestDrugKey)
  index$headLower <- tolower(paste(c$citation, c$title, c$drugs, c$pmid, c$doi, c$card, sep = "\n"))
  index$titleLower <- tolower(c$title)
  if (!is.null(index$details))
    index$textLower <- tolower(vapply(index$details, function(d) d$text, character(1)))
  index
}

# A drug's name as cards are matched on it: lower case, no spaces
digestDrugKey <- function(x) gsub("\\s+", "", tolower(x))

digestCardUrl <- function(card) paste0(DIGESTS_URL, utils::URLencode(card, reserved = TRUE), ".md")

digestSnippet <- function(text, lower, term)
{
  at <- regexpr(term, lower, fixed = TRUE)
  if (at < 0) return("")
  from <- max(1L, at - DIGEST_SNIPPET_CHARS)
  to <- min(nchar(text), at + nchar(term) + DIGEST_SNIPPET_CHARS)
  out <- gsub("\\s+", " ", substr(text, from, to))
  paste0(if (from > 1) "..." else "", trimws(out), if (to < nchar(text)) "..." else "")
}

#' Search the digest cards
#'
#' Finds the digest cards (`papers/digests` in the repository: one card per
#' paper stanpumpR's models were built from or checked against) that match
#' every word of a query and every filter given.  The words are looked for in
#' each card's citation, title, drugs and identifiers, and, where the full
#' index is installed, in its whole text.  The cards were written by Claude
#' and most have not been reviewed: the result carries that notice.
#'
#' @param q words to look for; a card must contain every one (case is
#'   ignored).  Empty for every card the filters keep; more than 10
#'   different words, or more than 200 characters, is an error
#' @param drug a drug's name as the library spells it (`propofol`); only
#'   cards that list it
#' @param kind the card's kind (`pk-model`, `clinical-trial`, `label`, ...)
#' @param verification the card's verification status (`matches`,
#'   `discrepancy`, `partly-verified`, `not-applicable`, `verified`)
#' @param pmid a PubMed identifier; only that paper's cards
#' @param limit,offset how many results to return, and how many to pass over
#' @param index the index searched (by default the one the process holds)
#' @returns a list: `notice`, `total` (cards matched), `offset`, `limit`,
#'   `fullText` (whether the cards' text was searched), `indexBuilt`, and
#'   `results`, a data frame of the cards returned, best match first
#' @export
digestSearch <- function(q = "", drug = "", kind = "", verification = "", pmid = "",
                         limit = DIGEST_SEARCH_LIMIT_DEFAULT, offset = 0L, index = digestIndex())
{
  if (is.null(index)) stop("No digest index is installed.")
  c <- index$catalog
  full <- !is.null(index$details)
  keep <- rep(TRUE, nrow(c))
  given <- function(x) length(x) == 1 && !is.na(x) && nzchar(trimws(x))
  if (given(drug)) {
    d <- digestDrugKey(drug)
    keep <- keep & vapply(index$drugKeys, function(l) d %in% l, logical(1))
  }
  if (given(kind)) keep <- keep & tolower(c$kind) == tolower(trimws(kind))
  if (given(verification)) keep <- keep & tolower(c$verification) == tolower(trimws(verification))
  if (given(pmid)) keep <- keep & c$pmid == trimws(pmid)
  terms <- character(0)
  if (given(q)) {
    # a longer `q` is refused too, never cut: the HTTP entry refuses it
    # before this, and an R caller's would have lost its last words (Devin's
    # review of PR 1444)
    q <- trimws(as.character(q)[1])
    if (nchar(q) > DIGEST_SEARCH_MAX_CHARS)
      apiError("`q` is longer than ", DIGEST_SEARCH_MAX_CHARS, " characters.")
    terms <- unique(strsplit(tolower(q), "\\s+")[[1]])
    terms <- terms[nzchar(terms)]
    # more words than are searched for is refused, not cut: every word is
    # required, so a dropped one returned cards that do not hold it (Devin's
    # API audit, 2026-12-26, B3)
    if (length(terms) > DIGEST_SEARCH_MAX_TERMS)
      apiError("`q` has more than ", DIGEST_SEARCH_MAX_TERMS, " different words.")
  }
  score <- numeric(nrow(c))
  for (term in terms) {
    inTitle <- grepl(term, index$titleLower, fixed = TRUE)
    inHead <- grepl(term, index$headLower, fixed = TRUE)
    inText <- if (full) grepl(term, index$textLower, fixed = TRUE) else rep(FALSE, nrow(c))
    keep <- keep & (inHead | inText)
    score <- score + 5 * inTitle + 3 * inHead + inText
  }
  hit <- which(keep)
  hit <- hit[order(-score[hit], c$citation[hit], c$card[hit])]
  total <- length(hit)
  limit <- max(1L, min(as.integer(limit), DIGEST_SEARCH_LIMIT_MAX))
  offset <- max(0L, as.integer(offset))
  page <- if (offset < total) hit[seq.int(offset + 1L, min(total, offset + limit))] else integer(0)
  results <- c[page, DIGEST_CATALOG_COLUMNS, drop = FALSE]
  results$snippet <- vapply(page, function(i) {
    if (!full || !length(terms)) return("")
    for (term in terms) {
      s <- digestSnippet(index$details[[i]]$text, index$textLower[i], term)
      if (nzchar(s)) return(s)
    }
    ""
  }, character(1))
  results$url <- vapply(results$card, digestCardUrl, character(1), USE.NAMES = FALSE)
  rownames(results) <- NULL
  list(notice = DIGEST_NOTICE, total = total, offset = offset, limit = limit,
       fullText = full, indexBuilt = index$built, results = results)
}

# The row of the card an id names: the card's own name (`PMID_1001354`), in
# any case, or a bare PubMed identifier, which names the paper's own card
# ahead of its supplements'.  0 for none.
digestCardRow <- function(id, index)
{
  c <- index$catalog
  row <- which(tolower(c$card) == tolower(id))
  if (length(row)) return(row[1])
  if (grepl("^[0-9]+$", id)) {
    row <- which(c$pmid == id)
    own <- row[tolower(c$card[row]) == paste0("pmid_", id)]
    if (length(own)) return(own[1])
    if (length(row)) return(row[1])
  }
  0L
}

#' One digest card
#'
#' @param id the card's name (`PMID_1001354`) or a PubMed identifier
#' @param index the index read (by default the one the process holds)
#' @returns a list of the card's header fields, its open questions and, where
#'   the full index is installed, its text in Markdown (`text` is NULL where
#'   only the catalog is); NULL for no such card
#' @export
digestCard <- function(id, index = digestIndex())
{
  if (is.null(index)) stop("No digest index is installed.")
  row <- digestCardRow(as.character(id)[1], index)
  if (row == 0L) return(NULL)
  c <- index$catalog[row, ]
  d <- index$details[[row]]
  list(notice = DIGEST_NOTICE, card = c$card, pmid = c$pmid, doi = c$doi, citation = c$citation,
       title = c$title, kind = c$kind,
       # as the card spells them, which is what a search result gives; the
       # lower-case list is for matching alone (Devin on PR 1430)
       drugs = I(strsplit(c$drugs, "; ", fixed = TRUE)[[1]]),
       verification = c$verification,
       sourceRead = d$sourceRead, digestBy = d$digestBy, checkedAgainst = d$checkedAgainst,
       openQuestions = if (is.null(d)) NULL else I(d$openQuestions),
       openQuestionCount = c$openQuestions,
       text = d$text, url = digestCardUrl(c$card), indexBuilt = index$built)
}

# ---- the Help tab -----------------------------------------------------------

DIGEST_KIND_TITLES <- c("pk-model" = "Pharmacokinetic models", "pkpd-model" = "PK/PD models",
                        "pd-study" = "Pharmacodynamic studies", "meac/analgesia" = "MEAC and analgesia",
                        "clinical-trial" = "Clinical trials", "guideline" = "Guidelines",
                        "review" = "Reviews", "label" = "Labels", "methods" = "Methods")

#' The digest cards about a drug, for its help page
#'
#' Every card whose header lists the drug, grouped by kind inside a collapsed
#' section, each a link to the card on GitHub, under the notice.  Read from
#' the catalog the package ships, which is rebuilt weekly.
#'
#' @param drug the drug's name
#' @param index the digest index
#' @returns HTML, or "" where there is no index or no card
#' @noRd
helpDrugDigestsHTML <- function(drug, index = digestIndex())
{
  if (is.null(index)) return("")
  key <- digestDrugKey(drug)
  rows <- which(vapply(index$drugKeys, function(l) key %in% l, logical(1)))
  if (!length(rows)) return("")
  esc <- htmltools::htmlEscape
  c <- index$catalog[rows, , drop = FALSE]
  c <- c[order(c$citation, c$card), , drop = FALSE]
  group <- ifelse(c$kind %in% names(DIGEST_KIND_TITLES), DIGEST_KIND_TITLES[c$kind], "Other")
  order <- c(unname(DIGEST_KIND_TITLES), "Other")
  sections <- vapply(order[order %in% group], function(g) {
    r <- c[group == g, , drop = FALSE]
    items <- sprintf(
      '<li><a href="%s" target="_blank" rel="noreferrer">%s</a>%s</li>',
      esc(vapply(r$card, digestCardUrl, character(1)), attribute = TRUE),
      esc(ifelse(nzchar(r$citation), r$citation, ifelse(nzchar(r$title), r$title, r$card))),
      ifelse(r$verification %in% c("", "not-applicable"), "",
             sprintf(" (%s)", esc(r$verification))))
    sprintf("<details><summary>%s (%d)</summary><ul>%s</ul></details>",
            esc(g), nrow(r), paste(items, collapse = ""))
  }, character(1))
  paste0(
    helpH2("Papers read for this drug"),
    sprintf("<p>%d digest %s this drug. A digest is a short evidence card for one paper: what was studied, the parameters as printed, and how they compare with stanpumpR&rsquo;s model. The word in parentheses is that comparison&rsquo;s outcome. This list is rebuilt weekly.</p>",
            nrow(c), if (nrow(c) == 1) "card names" else "cards name"),
    "<p><em>", esc(DIGEST_NOTICE), "</em></p>",
    paste(sections, collapse = ""))
}

# ---- the API ----------------------------------------------------------------

digestApiIndex <- function()
{
  index <- digestIndex()
  if (is.null(index))
    apiError("No digest index is installed on this server.", status = 503L)
  index
}

digestApiArg <- function(req, name, pattern = NULL, maxChars = DIGEST_SEARCH_MAX_CHARS)
{
  v <- req$argsQuery[[name]]
  if (is.null(v)) return("")
  if (length(v) != 1) apiError("'", name, "' is given more than once.")
  v <- as.character(v)
  # bytes that are not UTF-8 (`?q=%FF`) failed further on as a 500
  if (is.na(v) || !validUTF8(v)) apiError("'", name, "' is not readable text (UTF-8).")
  v <- trimws(v)
  if (nchar(v) > maxChars) apiError("'", name, "' is longer than ", maxChars, " characters.")
  if (!is.null(pattern) && nzchar(v) && !grepl(pattern, v))
    apiError("'", name, "' cannot be read: ", v)
  v
}

digestApiWhole <- function(req, name, default, minimum, maximum)
{
  v <- digestApiArg(req, name, "^[0-9]{1,9}$")
  if (!nzchar(v)) return(default)
  v <- as.integer(v)
  if (v < minimum || v > maximum)
    apiError("'", name, "' must be from ", minimum, " to ", maximum, ".")
  v
}

DIGEST_API_SEARCH_ARGS <- c("q", "drug", "kind", "verification", "pmid", "limit", "offset")

digestApiSearch <- function(req)
{
  index <- digestApiIndex()
  unknown <- setdiff(names(req$argsQuery), DIGEST_API_SEARCH_ARGS)
  result <- digestSearch(
    q = digestApiArg(req, "q"),
    drug = digestApiArg(req, "drug"),
    kind = digestApiArg(req, "kind"),
    verification = digestApiArg(req, "verification"),
    pmid = digestApiArg(req, "pmid", "^[0-9]{1,12}$"),
    limit = digestApiWhole(req, "limit", DIGEST_SEARCH_LIMIT_DEFAULT, 1L, DIGEST_SEARCH_LIMIT_MAX),
    offset = digestApiWhole(req, "offset", 0L, 0L, 1e6L),
    index = index)
  result$results$drugs <- lapply(strsplit(result$results$drugs, "; ", fixed = TRUE), I)
  result$warnings <- if (length(unknown))
    paste0("Unknown parameter ignored: ", unknown) else character(0)
  result
}

digestApiCard <- function(req, id)
{
  index <- digestApiIndex()
  # a name that cannot be decoded (%00, %ZZ) is not a card's name
  id <- tryCatch(utils::URLdecode(as.character(id)[1]),
                 error = function(e) "", warning = function(w) "")
  if (!grepl("^[A-Za-z0-9._-]{1,150}$", id)) apiError("That is not a card's name.")
  card <- digestCard(id, index)
  if (is.null(card)) apiError("No digest card is named '", id, "'.", status = 404L)
  card
}

digestApiCount <- function(values)
{
  n <- sort(table(values[nzchar(values)]), decreasing = TRUE)
  data.frame(name = names(n), cards = as.integer(n), stringsAsFactors = FALSE)
}

# The drugs the cards name, each with the number of cards a search for it
# finds.  A drug is counted as it is matched (digestDrugKey(): case and
# spaces ignored), a card once however it spells the drug, under the spelling
# most cards use: counted by spelling, `nitrousoxide` had 17 cards and
# `nitrous oxide` 6 where a search for either finds 23 (ChatGPT's API audit,
# 2026-12-26, D3).
digestDrugCounts <- function(index)
{
  card <- rep(seq_along(index$drugKeys), lengths(index$drugKeys))
  key <- unlist(index$drugKeys)
  name <- unlist(index$drugList)
  keep <- nzchar(key)
  if (!any(keep)) return(data.frame(drug = character(0), cards = integer(0), stringsAsFactors = FALSE))
  card <- card[keep]; key <- key[keep]; name <- name[keep]
  cards <- tapply(card, key, function(x) length(unique(x)))
  spelling <- tapply(name, key, function(x) names(sort(table(x), decreasing = TRUE))[1])
  out <- data.frame(drug = unname(spelling[names(cards)]), cards = as.integer(cards),
                    stringsAsFactors = FALSE)
  out <- out[order(-out$cards, out$drug), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# An error from a digest endpoint carries the notice too, as every answer
# about the cards does
digestApiFail <- function(res, e)
{
  res <- apiEngineFail(res, e)
  body <- jsonlite::fromJSON(res$body, simplifyVector = FALSE)
  res$body <- apiEngineJson(list(error = body$error, notice = DIGEST_NOTICE))
  res
}

# A digest answer on its way out.  The shared sender answers 413 itself, in
# place of a result past the host's response limit, without raising an error,
# so that answer is given the notice here (Devin on PR 1432).
digestApiSend <- function(res, value)
{
  res <- apiEngineSend(res, apiEngineJson(value))
  if (!identical(as.integer(res$status), 200L)) {
    body <- jsonlite::fromJSON(res$body, simplifyVector = FALSE)
    res$body <- apiEngineJson(list(error = body$error, notice = DIGEST_NOTICE))
  }
  res
}

digestApiRouter <- function()
{
  # no `...` in a handler: plumber would hand it every query parameter
  handle <- function(work) function(req, res)
    tryCatch(digestApiSend(res, work(req)),
             error = function(e) digestApiFail(res, e))
  api <- apiEngineRouter(gets = list(), posts = list(), notice = DIGEST_NOTICE)
  api <- plumber::pr_get(api, "/health", handle(function(req) {
    index <- digestIndex()
    c(apiHealth(DIGEST_API_VERSION)(),
      list(notice = DIGEST_NOTICE,
           cards = if (is.null(index)) 0L else nrow(index$catalog),
           fullText = !is.null(index$details),
           indexBuilt = index$built))
  }))
  api <- plumber::pr_get(api, "/search", handle(digestApiSearch))
  api <- plumber::pr_get(api, "/cards/<id>", function(req, res, id)
    tryCatch(digestApiSend(res, digestApiCard(req, id)),
             error = function(e) digestApiFail(res, e)))
  api <- plumber::pr_get(api, "/drugs", handle(function(req) {
    index <- digestApiIndex()
    out <- digestDrugCounts(index)
    list(notice = DIGEST_NOTICE, drugs = out)
  }))
  plumber::pr_get(api, "/kinds", handle(function(req) {
    index <- digestApiIndex()
    kinds <- digestApiCount(index$catalog$kind)
    names(kinds)[1] <- "kind"
    verification <- digestApiCount(index$catalog$verification)
    names(verification)[1] <- "verification"
    list(notice = DIGEST_NOTICE, kinds = kinds, verification = verification)
  }))
}
