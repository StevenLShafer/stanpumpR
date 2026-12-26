# -----------------------------------------------------------------------------
# The help system: page registry, Markdown rendering and search
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Fable 5.1), 2026-10-06, at the request of
# Steven L. Shafer.  Verified by tests/testthat/test-help-content.R.
#
# How it fits together
# --------------------
# The help is a "Help" tab in the app (R/help-ui.R, R/help-server.R).  Its
# pages come from two places:
#
#   * Hand-written Markdown in inst/app-help/, one file per page, named by page id
#     (inst/app-help/dose-table.md is the page "dose-table"; inst/app-help/models/
#     effect-site.md is "models/effect-site").  Files start at "##": the page
#     title comes from the registry below and is added as the <h1>.
#
#   * Pages generated from the code so they cannot drift from it: one page per
#     drug in drugDefaults_global.csv (R/help-drugs.R), one per teaching
#     scenario (R/help-scenarios.R), the drug index, the scenario index and the
#     bibliography.  A generated drug or scenario page also appends the
#     narrative Markdown of the same id, if there is one, so a drug page is
#     "what the code computes" followed by "what a person wants to say about
#     it".
#
#   * Blocks generated from the code inside a hand-written page: a line
#     "<!-- generated: NAME -->" in the Markdown is replaced by the block
#     R/help-generated.R builds (the route table on models/absorption).
#
# Links between pages are written in Markdown as [text](help:page-id); a link
# that loads a teaching scenario into the simulator is [text](scenario:id).
# helpRewriteLinks() turns these into data attributes that inst/www/app.js
# forwards to Shiny as input$help_goto and input$help_scenario_load.  The
# names of the investigators in inst/app-help/investigators.md are linked on every
# page to a pop-up about them by helpLinkInvestigators()
# (R/help-investigators.R), which also links "GasMan" to its website.
#
# Adding a page: add a row to helpStaticPages() and create the .md file.
# Adding a drug: the page exists as soon as the drug is in the defaults CSV;
# add inst/app-help/drugs/<drug>.md for the narrative, which the tests require.
# -----------------------------------------------------------------------------

HELP_SECTIONS <- c(
  start     = "Getting started",
  simulator = "Using the simulator",
  drugs     = "Drug library",
  models    = "Models and methods",
  scenarios = "Teaching scenarios",
  people    = "People and history",
  project   = "The project",
  reference = "Reference"
)

# The hand-written pages, in the order they appear in the sidebar.  Generated
# pages (drugs, scenarios) are inserted after the index page of their section.
helpStaticPages <- function() {
  spec <- c(
    # id, title, section
    "home",                     "Welcome to stanpumpR",            "start",
    "quick-start",              "The five-minute tour",            "start",
    "cautions",                 "Cautions: what the curves mean",  "start",
    "faq",                      "Frequently asked questions",      "start",

    "patient-profile",          "Patient profile",                 "simulator",
    "dose-table",               "The dose table",                  "simulator",
    "reading-the-plot",         "Reading the plot",                "simulator",
    "graph-options",            "Graph options",                   "simulator",
    "additional-plots",         "Additional plots",                "simulator",
    "inhaled-agents",           "Inhaled anesthetics",             "simulator",
    "gas-engine-r",             "GasEngineR: the anesthesia machine in real time", "simulator",
    "tci",                      "Target-controlled infusion",      "simulator",
    "suggest-dosing",           "Suggest Dosing",                  "simulator",
    "drug-library",             "Drug Library and Drug Thresholds","simulator",
    "time-display",             "Time display",                    "simulator",
    "sharing",                  "Sharing a simulation by URL",     "simulator",
    "export",                   "Exporting a simulation",          "simulator",
    "debug-mode",               "Debug mode",                      "simulator",

    "drugs/index",              "All drugs",                       "drugs",

    "models/overview",          "How stanpumpR computes",          "models",
    "models/three-compartment", "The three-compartment model",     "models",
    "models/why-simulate",      "Why tables of PK parameters must be simulated", "models",
    "models/compartments",      "Peripheral compartments and the depot", "models",
    "models/tolerance",         "Tolerance and tachyphylaxis",     "models",
    "models/percent-effect",    "% effect: drug effect as a percentage of the maximum", "models",
    "models/effect-site",       "The effect site and ke0",         "models",
    "models/pk-converter",      "Converting between parameter sets", "models",
    "models/covariates",        "Covariates and body size",        "models",
    "models/physiology",        "Physiology sliders: liver, kidney, heart and gut", "models",
    "models/physiology-and-pharmacokinetics", "Physiology and pharmacokinetics: the evidence", "models",
    "models/fat-free-mass",     "Scaling to fat-free mass",        "models",
    "models/pregnancy",         "Pregnancy",                       "models",
    "models/minto-schnider",    "The Minto and Schnider models",   "models",
    "models/hamberg",            "The Hamberg warfarin genotype model", "models",
    "models/absorption",        "Oral, intramuscular, intranasal, subcutaneous and regional anesthesia doses", "models",
    "models/inverse-gaussian",  "Inverse Gaussian absorption",     "models",
    "models/metabolites",       "Active metabolites",              "models",
    "models/antidepressants",   "Antidepressant models and their limits", "models",
    "models/antidiabetics",     "Antidiabetic models and their limits", "models",
    "models/illicit-drugs",     "Research models of drugs of abuse", "models",
    "models/antihypertensives", "Antihypertensives: why so few, and no blood pressure", "models",
    "models/vasoactive",        "Vasoactive and resuscitation drugs", "models",
    "models/parkinsons",        "Parkinson disease drugs",         "models",
    "models/chemotherapy",      "Chemotherapy: the evidence plan",  "models",
    "models/antibiotics",       "Antibiotics: the MIC line and the MBC band", "models",
    "models/pk-events",         "Events that change the kinetics", "models",
    "models/meac",              "MEAC: comparing opioids",         "models",
    "models/interaction",       "Propofol-opioid interaction",     "models",
    "models/antiseizure-interactions", "Antiseizure drug interactions", "models",
    "models/bayesian",          "Bayesian updating from measured concentrations", "models",
    "models/tdm-schedule",      "Suggest a schedule from the Bayesian update", "models",
    "models/osmolar-gap",       "Mannitol: monitoring by the osmolar gap", "models",
    "models/recovery",          "Time until threshold",            "models",
    "models/normalization",     "Normalization",                   "models",
    "models/suggest-algorithm", "How Suggest Dosing searches",     "models",
    "models/gas-engine",        "The inhaled-gas engine",          "models",
    "models/gas-differences",   "Where the gas engine differs from GasMan", "models",
    "models/opioid-mac",        "Opioid reduction of MAC",         "models",
    "models/opioid-receptor-interaction", "Buprenorphine opioid-receptor interaction", "models",

    "scenarios/index",          "All scenarios",                   "scenarios",

    "investigators",            "The investigators",               "people",
    "history",                  "From CATIA to stanpumpR",         "people",
    "opentci",                  "stanpumpR and Open TCI",          "people",
    "offset",                   "TCI and the offset of drug effect", "people",

    "repository",               "What is in the repository",       "project",
    "contributing",             "Contributing a drug or a model",  "project",
    "scripting",                "Driving the engine from R",       "project",
    "apis",                     "The APIs and their addresses",    "project",
    "simulation-api",           "The Simulation API",              "project",
    "tci-api",                  "The TCI API",                     "project",
    "validation",               "Testing and validation",          "project",
    "in-development",           "In development",                  "project",

    "glossary",                 "Glossary",                        "reference",
    "units",                    "Units and conversions",           "reference",
    "references",               "Bibliography",                    "reference"
  )
  m <- matrix(spec, ncol = 3, byrow = TRUE)
  data.frame(id = m[, 1], title = m[, 2], section = m[, 3],
             stringsAsFactors = FALSE)
}

#' The order that sorts titles alphabetically, ignoring case
#' @noRd
helpTitleOrder <- function(titles) order(tolower(titles), titles, method = "radix")

#' Display title for a drug or gas name
#'
#' "nitrousOxide" becomes "Nitrous Oxide"; "propofol" becomes "Propofol".
#' @noRd
helpDrugTitle <- function(drug) {
  spaced <- gsub("([a-z])([A-Z])", "\\1 \\2", drug)
  vapply(spaced, tools::toTitleCase, character(1), USE.NAMES = FALSE)
}

#' Every page the help knows about
#'
#' @param drugDefaults the drug defaults table; one page per row
#' @returns a data frame with id, title, section and sectionTitle, in sidebar
#'   order
#' @noRd
helpPageRegistry <- function(drugDefaults = getDrugDefaultsGlobal()) {
  static <- helpStaticPages()
  drugs <- data.frame(
    id = paste0("drugs/", drugDefaults$Drug),
    title = helpDrugTitle(drugDefaults$Drug),
    section = "drugs",
    stringsAsFactors = FALSE
  )
  # Alphabetical by title, so a drug added anywhere in the CSV lands in place
  drugs <- drugs[helpTitleOrder(drugs$title), ]
  scen <- helpScenarios()
  scenarios <- data.frame(
    id = paste0("scenarios/", vapply(scen, `[[`, character(1), "id")),
    title = vapply(scen, `[[`, character(1), "title"),
    section = "scenarios",
    stringsAsFactors = FALSE
  )
  parts <- lapply(names(HELP_SECTIONS), function(sec) {
    rows <- static[static$section == sec, ]
    if (sec == "drugs") rows <- rbind(rows, drugs)
    if (sec == "scenarios") rows <- rbind(rows, scenarios)
    rows
  })
  reg <- do.call(rbind, parts)
  reg$sectionTitle <- unname(HELP_SECTIONS[reg$section])
  rownames(reg) <- NULL
  reg
}

helpPageExists <- function(id, registry = helpPageRegistry()) {
  is.character(id) && length(id) == 1 && !is.na(id) && id %in% registry$id
}

# --- Markdown files ----------------------------------------------------------

helpContentDir <- function() {
  dir <- system.file("app-help", package = "stanpumpR")
  if (!nzchar(dir)) stop("The stanpumpR help content (inst/app-help) was not found")
  dir
}

helpMarkdownPath <- function(id) {
  file.path(helpContentDir(), paste0(id, ".md"))
}

helpHasMarkdown <- function(id) {
  file.exists(helpMarkdownPath(id))
}

#' Read a page's Markdown, or "" if there is none
#' @noRd
helpReadMarkdown <- function(id) {
  path <- helpMarkdownPath(id)
  if (!file.exists(path)) return("")
  paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

#' All Markdown files under inst/app-help, as page ids
#' @noRd
helpMarkdownIds <- function() {
  files <- list.files(helpContentDir(), pattern = "\\.md$", recursive = TRUE)
  files <- files[basename(files) != "README.md"]
  sub("\\.md$", "", files)
}

# --- Rendering ---------------------------------------------------------------

#' Render Markdown to an HTML string, with help links rewritten
#'
#' Uses shiny::markdown(), i.e. commonmark with the GitHub extensions (tables,
#' strikethrough, autolinks), which the app already depends on.  No pandoc.
#' @noRd
helpMarkdownToHTML <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) return("")
  html <- as.character(shiny::markdown(text, extensions = TRUE))
  helpRewriteLinks(html)
}

#' Turn help: and scenario: links into the data attributes app.js listens for,
#' and open external links in a new tab
#' @noRd
helpRewriteLinks <- function(html) {
  html <- gsub('href="help:([^"]*)"', 'href="#" data-help-page="\\1"', html)
  html <- gsub('href="scenario:([^"]*)"',
               'href="#" class="btn btn-primary btn-sm help-scenario-btn" data-help-scenario="\\1"',
               html)
  html <- gsub('<a href="(https?://[^"]*)"',
               '<a href="\\1" target="_blank" rel="noreferrer"', html)
  html
}

#' The help: and scenario: link targets in a Markdown text
#' @returns list(pages = character, scenarios = character)
#' @noRd
helpLinkTargets <- function(text) {
  pages <- regmatches(text, gregexpr("\\]\\(help:[^)]+\\)", text))[[1]]
  scenarios <- regmatches(text, gregexpr("\\]\\(scenario:[^)]+\\)", text))[[1]]
  list(
    pages = sub("^\\]\\(help:", "", sub("\\)$", "", pages)),
    scenarios = sub("^\\]\\(scenario:", "", sub("\\)$", "", scenarios))
  )
}

helpSlug <- function(text) {
  slug <- tolower(helpPlainText(text))
  slug <- gsub("[^a-z0-9]+", "-", slug)
  slug <- gsub("^-+|-+$", "", slug)
  if (!nzchar(slug)) slug <- "section"
  slug
}

#' Give every h2 and h3 an id, and return a table of contents
#'
#' @returns list(html = the html with ids, toc = data.frame(level, text, id))
#' @noRd
helpHeadingIds <- function(html) {
  pattern <- "<h([23])>(.*?)</h[23]>"
  matches <- regmatches(html, gregexpr(pattern, html, perl = TRUE))[[1]]
  toc <- data.frame(level = integer(0), text = character(0), id = character(0),
                    stringsAsFactors = FALSE)
  if (length(matches) == 0) return(list(html = html, toc = toc))
  used <- character(0)
  for (m in matches) {
    level <- as.integer(sub(pattern, "\\1", m, perl = TRUE))
    inner <- sub(pattern, "\\2", m, perl = TRUE)
    text <- helpPlainText(inner)
    id <- helpSlug(text)
    n <- 1
    while (id %in% used) {
      n <- n + 1
      id <- paste0(helpSlug(text), "-", n)
    }
    used <- c(used, id)
    replacement <- sprintf('<h%d id="%s">%s</h%d>', level, id, inner, level)
    html <- sub(m, replacement, html, fixed = TRUE)
    toc <- rbind(toc, data.frame(level = level, text = text, id = id,
                                 stringsAsFactors = FALSE))
  }
  list(html = html, toc = toc)
}

#' Strip tags and decode the common entities, for search and slugs
#' @noRd
helpPlainText <- function(html) {
  text <- gsub("<[^>]+>", " ", html)
  text <- gsub("&nbsp;", " ", text, fixed = TRUE)
  text <- gsub("&amp;", "&", text, fixed = TRUE)
  text <- gsub("&lt;", "<", text, fixed = TRUE)
  text <- gsub("&gt;", ">", text, fixed = TRUE)
  text <- gsub("&quot;", "\"", text, fixed = TRUE)
  text <- gsub("&#39;", "'", text, fixed = TRUE)
  text <- gsub("\\s+", " ", text)
  trimws(text)
}

#' The HTML body of a page, as a string, before the page shell is added
#' @noRd
helpPageHTML <- function(id, drugDefaults = getDrugDefaultsGlobal()) {
  if (id == "drugs/index") return(helpDrugIndexHTML(drugDefaults))
  if (id == "scenarios/index") return(helpScenarioIndexHTML())
  if (id == "references") return(helpReferencesHTML(drugDefaults))
  if (startsWith(id, "drugs/")) {
    return(helpDrugPageHTML(sub("^drugs/", "", id), drugDefaults))
  }
  if (startsWith(id, "scenarios/")) {
    return(helpScenarioPageHTML(sub("^scenarios/", "", id)))
  }
  # A hand-written page may carry blocks built from the code (R/help-generated.R)
  helpMarkdownToHTML(helpExpandGenerated(helpReadMarkdown(id), drugDefaults))
}

#' A complete help page: breadcrumb, title, table of contents, body
#'
#' @param id page id.  An unknown id gives a "not found" page rather than an
#'   error, since the id comes from the browser.
#' @returns a shiny tag
#' @noRd
helpPageUI <- function(id, drugDefaults = getDrugDefaultsGlobal()) {
  registry <- helpPageRegistry(drugDefaults)
  if (!helpPageExists(id, registry)) return(helpNotFoundUI(id))
  row <- registry[registry$id == id, ][1, ]

  rendered <- helpHeadingIds(helpPageHTML(id, drugDefaults))
  # Every investigator named on the page becomes a link to their pop-up
  # (R/help-investigators.R); citations were linked when they were built.
  body <- helpLinkInvestigators(rendered$html, "prose")
  toc <- rendered$toc[rendered$toc$level == 2, ]
  tocUI <- NULL
  if (nrow(toc) >= 3) {
    tocUI <- tags$nav(
      class = "help-toc",
      tags$span(class = "help-toc-title", "On this page"),
      tags$ul(lapply(seq_len(nrow(toc)), function(i) {
        tags$li(tags$a(href = paste0("#", toc$id[i]), toc$text[i]))
      }))
    )
  }

  tags$article(
    class = "help-page",
    `data-help-id` = id,
    tags$div(
      class = "help-breadcrumb small text-muted",
      tags$a(href = "#", `data-help-page` = "home", "Help"),
      " \u203A ",
      row$sectionTitle
    ),
    # The title gets the same links as the body ("...differs from GasMan")
    tags$h1(class = "help-title", HTML(helpLinkInvestigators(htmltools::htmlEscape(row$title), "prose"))),
    tocUI,
    tags$div(class = "help-body", HTML(body))
  )
}

helpNotFoundUI <- function(id) {
  tags$article(
    class = "help-page",
    tags$h1(class = "help-title", "Page not found"),
    tags$p("There is no help page called ",
           tags$code(htmltools::htmlEscape(as.character(id)[1])), "."),
    tags$p(tags$a(href = "#", `data-help-page` = "home", "Back to the help contents"))
  )
}

# --- Search ------------------------------------------------------------------

# The search has two indexes (Steven L. Shafer, 2026-11-29: "Can we at least
# pre-index the help search for drug names, so if the search term is a drug
# name it pops right up?", and "We should probably add key words from section
# headers as well").
#
#   The quick index (helpQuickIndex()): every page's title, its name (a
#   drug's name as the code spells it, "nitrousOxide"), and the ## and ###
#   headings of what was written for it, read from its Markdown without
#   rendering it.  It takes well under a second.
#
#   The full index (helpSearchIndex()): the quick index plus every page's
#   text (helpPageSearchText()), about 20 s on a laptop and 35 s on
#   shinyapps.io, mostly the scenario pages and the drug models run for their
#   citations.
#
# On shinyapps.io the full index is built by the deploy workflows, once per
# commit, and shipped beside config.yml (Shafer, 2026-11-29: "Can re-indexing
# be added to the [deployment] pipeline, so it never has to be done by
# shinyapps when the file is opened?"): run_app() reads it as the worker
# starts (helpSearchIndexShipped()), in a fraction of a second.  Without that
# file (a local run, the Windows binary, a deploy whose index step failed) the
# app answers from the quick index at once, and builds the full one in slices
# between the server's other work (helpSearchIndexBuild()), so the worker
# stays responsive; the results then follow from the full text.  Both
# indexes are kept for the R process in .sprglobals, so one session's search
# builds them for every session on the worker.

#' The ## and ### headings written for a page, with the anchors they get
#'
#' Read from the page's Markdown (a drug or scenario page's narrative), never
#' rendered.  The anchor is the id helpHeadingIds() gives the heading when the
#' page is shown, so a result can open the page at that section; it is
#' computed from the written headings alone, which is exact unless a heading
#' built by the code (a drug page's "Pregnancy", a scenario page's "The
#' simulation") comes earlier on the page with the same words, in which case
#' the result opens at that one ("every page renders" in test-help-content.R
#' holds the two to each other).
#' @param md the page's Markdown, by default read from its file
#' @returns data.frame(text, anchor, low), one row per heading
#' @noRd
helpPageHeadings <- function(id, md = helpReadMarkdown(id)) {
  none <- data.frame(text = character(0), anchor = character(0), low = character(0),
                     stringsAsFactors = FALSE)
  if (id == "drugs/index" || !nzchar(md)) return(none)
  lines <- strsplit(md, "\n", fixed = TRUE)[[1]]
  # Not a line inside a fenced code block
  fence <- cumsum(grepl("^\\s*(```|~~~)", lines)) %% 2 == 1
  heading <- grepl("^#{2,3}\\s+\\S", lines) & !fence
  if (!any(heading)) return(none)
  raw <- sub("\\s+#+\\s*$", "", sub("^#{2,3}\\s+", "", lines[heading]))
  # [words](target) reads as its words; emphasis, code and tags as their text
  raw <- gsub("!?\\[([^]]*)\\]\\([^)]*\\)", "\\1", raw)
  text <- helpPlainText(gsub("[*`]", "", raw))
  text <- gsub("(^|\\s)_+|_+(\\s|$)", "\\1\\2", text)
  # helpSlug(), for the whole page at once, and numbered as helpHeadingIds()
  # numbers a repeated heading
  slug <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower(text)))
  slug[!nzchar(slug)] <- "section"
  anchor <- slug
  for (k in seq_along(slug)[-1]) {
    n <- 1
    while (anchor[k] %in% anchor[seq_len(k - 1)]) {
      n <- n + 1
      anchor[k] <- paste0(slug[k], "-", n)
    }
  }
  data.frame(text = text, anchor = anchor, low = tolower(text), stringsAsFactors = FALSE)
}

#' The quick index: titles, names and headings, without any page's text
#'
#' @returns the page registry with `name` (the last part of the page id, which
#'   for a drug is its name as the code spells it) and `headings` (a list of
#'   helpPageHeadings() tables)
#' @noRd
helpQuickIndex <- function(drugDefaults = getDrugDefaultsGlobal()) {
  registry <- helpPageRegistry(drugDefaults)
  registry$name <- basename(registry$id)
  # The folder is found once: system.file() for each of 567 pages took most
  # of two seconds
  dir <- helpContentDir()
  registry$headings <- I(lapply(registry$id, function(id) {
    path <- file.path(dir, paste0(id, ".md"))
    md <- if (file.exists(path)) paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n") else ""
    helpPageHeadings(id, md)
  }))
  registry
}

helpQuickIndexCached <- function() {
  if (is.null(.sprglobals$helpQuickIndex)) {
    .sprglobals$helpQuickIndex <- helpQuickIndex()
  }
  .sprglobals$helpQuickIndex
}

#' The quick index with every page's text, lower-cased once for matching
#' @noRd
helpIndexWithText <- function(index, text) {
  index$text <- text
  index$low <- tolower(text)
  index
}

#' Plain text of every page, for searching
#'
#' Built once per R process and kept in .sprglobals (helpSearchIndexCached(),
#' or in slices by helpSearchIndexBuild()).
#' @noRd
helpSearchIndex <- function(drugDefaults = getDrugDefaultsGlobal()) {
  index <- helpQuickIndex(drugDefaults)
  scenarios <- helpScenarios()
  text <- vapply(index$id, helpPageSearchText, character(1),
                 drugDefaults = drugDefaults, scenarios = scenarios,
                 USE.NAMES = FALSE)
  helpIndexWithText(index, text)
}

#' The text of one page, as the search sees it
#'
#' Every page is searched by the words written for it, never by what the code
#' builds into it.  Rendering the generated drug pages runs every drug model at
#' the reference patients, which made the first search take 20 to 35 seconds;
#' their searchable words are in the drug's title, units, citation, narrative
#' and scenarios, which are read without running the model
#' (helpDrugSearchText()).  The same held, after that was fixed, for the
#' hand-written pages' generated blocks (R/help-generated.R) and the
#' bibliography: the physiology page's seven tables took 24 s of a first search
#' of 36 s, the pregnancy table 2.3 s, and the bibliography, which runs every
#' model at six patients to collect its citations, 4.7 s (2026-11-28).  So a
#' hand-written page is searched without its generated blocks
#' (helpWrittenText()), and the bibliography by its hand-written part: each
#' model's citation is already in its drug's own text.  A word found only in a
#' generated table is therefore not found by the search.
#' @noRd
helpPageSearchText <- function(id, drugDefaults = getDrugDefaultsGlobal(),
                               scenarios = helpScenarios()) {
  if (id == "drugs/index") {
    return(paste(helpDrugTitle(drugDefaults$Drug), collapse = " "))
  }
  if (startsWith(id, "drugs/") && !isGasDrug(sub("^drugs/", "", id))) {
    return(helpDrugSearchText(sub("^drugs/", "", id), drugDefaults, scenarios))
  }
  if (id == "references") {
    return(helpPlainText(paste("Pharmacokinetic models in the drug library",
                               helpWrittenText("references"))))
  }
  if (startsWith(id, "drugs/") || startsWith(id, "scenarios/")) {
    return(helpPlainText(helpPageHTML(id, drugDefaults)))
  }
  helpPlainText(helpWrittenText(id))
}

#' A hand-written page as HTML, without its generated blocks
#'
#' For the search (helpPageSearchText()): each block's marker line is dropped
#' rather than built.
#' @noRd
helpWrittenText <- function(id) {
  text <- helpReadMarkdown(id)
  if (is.null(text) || !nzchar(text)) return("")
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  helpMarkdownToHTML(paste(lines[!grepl(HELP_GENERATED_MARKER, lines)], collapse = "\n"))
}

helpSearchIndexCached <- function() {
  if (is.null(.sprglobals$helpSearchIndex)) {
    .sprglobals$helpSearchIndex <- helpSearchIndex()
  }
  .sprglobals$helpSearchIndex
}

helpEscapeRegex <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
}

#' Whether the full index has been built in this R process
#' @noRd
helpSearchIndexBuilt <- function() {
  !is.null(.sprglobals$helpSearchIndex)
}

#' Write the full index to a file, for the deploy workflows
#'
#' Run by shiny-deploy-production.yaml and shiny-pr-2-deploy.yaml with the
#' package installed at the commit being deployed, which `commit` names; the
#' file is sent to shinyapps.io beside config.yml, and the app reads it only
#' for that commit (helpSearchIndexShipped()).  The lower-cased copy of the
#' text is made again when the file is read, which keeps the file half the
#' size.
#' @param path where to write it
#' @param commit the commit the index was built from
#' @returns `path`, invisibly
#' @noRd
helpSearchIndexWrite <- function(path = HELP_SEARCH_INDEX_FILE, commit) {
  if (!is.character(commit) || length(commit) != 1 || is.na(commit) || !nzchar(commit)) {
    stop("helpSearchIndexWrite() needs the commit the index is built from")
  }
  index <- helpSearchIndex()
  index$low <- NULL
  # Written beside the file and renamed into place, so that a write that
  # fails leaves no file for the deploy to send (CodeRabbit on #1075)
  partial <- tempfile(".help-search-index-", tmpdir = dirname(path), fileext = ".rds")
  on.exit(unlink(partial), add = TRUE)
  # The Physiology page's simulated tables, which its first visitor would
  # otherwise wait a minute for (helpPhysiologyTablesBuild())
  saveRDS(list(format = HELP_SEARCH_INDEX_FORMAT, commit = commit,
               version = as.character(utils::packageVersion("stanpumpR")),
               index = index, physiologyTables = helpPhysiologyTablesBuild()),
          partial, compress = "xz")
  if (file.exists(path)) unlink(path)
  if (!file.rename(partial, path)) stop("helpSearchIndexWrite() could not write ", path)
  invisible(path)
}

#' Read the full index the deploy shipped, if it is this build's
#'
#' Used only when it was built from the commit being served
#' (stanpumpRBuild(), from config.yml), in this layout, for the pages the
#' registry lists; anything else is set aside, said on the server's log, and
#' the search builds its own (helpSearchIndexBuild()).
#' @param path the file, by default the one beside config.yml that run_app()
#'   recorded; NULL or a missing file reads nothing
#' @param commit the commit being served
#' @returns TRUE if the index was read into .sprglobals
#' @noRd
helpSearchIndexShipped <- function(path = .sprglobals$helpSearchIndexFile,
                                   commit = stanpumpRBuild()$commit) {
  if (is.null(path) || !file.exists(path)) return(FALSE)
  refuse <- function(why) {
    message("Help search: the shipped index ", path, " was not used: ", why)
    FALSE
  }
  shipped <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(shipped)) return(refuse("it could not be read"))
  if (!identical(shipped$format, HELP_SEARCH_INDEX_FORMAT)) return(refuse("its layout is another version's"))
  if (is.na(commit) || !identical(shipped$commit, commit)) {
    return(refuse(paste0("it was built from commit ", substr(as.character(shipped$commit)[1], 1, 7),
                         ", not ", substr(commit, 1, 7))))
  }
  index <- shipped$index
  if (!is.data.frame(index) || !is.character(index$text) || is.null(index$headings) ||
      !identical(index$id, helpPageRegistry()$id)) {
    return(refuse("its pages are not this build's"))
  }
  .sprglobals$helpSearchIndex <- helpIndexWithText(index, index$text)
  helpPhysiologyTablesRestore(shipped$physiologyTables)
  TRUE
}

#' Build the full index in slices, between the server's other work
#'
#' Each slice indexes pages for about `slice` seconds and schedules the next
#' with later::later(), `gap` seconds on, so Shiny serves every session on the
#' worker between slices instead of holding them all for the whole build.  A
#' second call while a build runs joins it rather than starting another.  A
#' page whose text cannot be read is indexed as empty, and said on the
#' server's log, so that one page cannot stop the search.
#'
#' @param onDone NULL, or a function called once the build ends (at once if
#'   the index is already built), with TRUE if the index was built and FALSE
#'   if the build failed
#' @returns TRUE if the index was already built, invisibly
#' @noRd
helpSearchIndexBuild <- function(onDone = NULL, slice = HELP_SEARCH_SLICE_SECONDS,
                                 gap = HELP_SEARCH_SLICE_GAP_SECONDS) {
  g <- .sprglobals
  if (helpSearchIndexBuilt()) {
    if (is.function(onDone)) onDone(TRUE)
    return(invisible(TRUE))
  }
  if (is.function(onDone)) g$helpSearchIndexWaiting <- c(g$helpSearchIndexWaiting, list(onDone))
  if (isTRUE(g$helpSearchIndexBuilding)) return(invisible(FALSE))
  g$helpSearchIndexBuilding <- TRUE

  index <- NULL
  text <- character(0)
  drugDefaults <- NULL
  scenarios <- NULL
  i <- 1L
  finish <- function(built) {
    if (!is.null(built)) g$helpSearchIndex <- built
    g$helpSearchIndexBuilding <- FALSE
    waiting <- g$helpSearchIndexWaiting
    g$helpSearchIndexWaiting <- NULL
    for (f in waiting) tryCatch(f(!is.null(built)), error = function(e) NULL)
    invisible()
  }
  step <- function() {
    started <- proc.time()[["elapsed"]]
    more <- tryCatch({
      if (is.null(index)) {
        index <<- helpQuickIndexCached()
        text <<- character(nrow(index))
        drugDefaults <<- getDrugDefaultsGlobal()
        scenarios <<- helpScenarios()
      }
      while (i <= nrow(index)) {
        id <- index$id[i]
        text[i] <<- tryCatch(
          # Not inside a slice of this: the Physiology page's four tables
          # are a minute of gas-engine runs, and this would do the lot in
          # one slice.  They are indexed as the note that stands in for
          # them, so a search for one of their NUMBERS does not find that
          # page; its prose, its headings and its title are indexed as
          # ever (Devin's review of PR 1299).
          withPhysiologyTablesDeferred(helpPageSearchText(id, drugDefaults, scenarios)),
          error = function(e) {
            message("Help search: page ", id, " was indexed without its text: ",
                    conditionMessage(e))
            ""
          })
        i <<- i + 1L
        if (proc.time()[["elapsed"]] - started >= slice) break
      }
      i <= nrow(index)
    }, error = function(e) {
      # Something outside one page's text: give up, and let the next search
      # try again
      message("Help search: the full index could not be built: ", conditionMessage(e))
      NA
    })
    if (is.na(more)) return(finish(NULL))
    if (more) return(invisible(later::later(step, gap)))
    finish(helpIndexWithText(index, text))
  }
  later::later(step, gap)
  invisible(FALSE)
}

#' Search the help
#'
#' A plain, case-insensitive text search.  A page whose title or name is the
#' term ranks first, then pages whose title holds it, then pages with a
#' heading that holds it, and then pages found only in their text; within
#' each, by the number of times the term occurs in the text.  With the quick
#' index (no text), only titles, names and headings are searched.
#'
#' @param term what to look for; fewer than two characters finds nothing
#' @param index the search index, by default the cached full one
#' @param maxHits at most this many pages
#' @returns a data frame with id, title, sectionTitle, tier (4 the title or
#'   name is the term, 3 the title or name holds it, 2 a heading holds it, 1
#'   only the text), hits (the times it occurs in the text), snippet and
#'   anchor (the id of the heading that matched, else NA)
#' @noRd
helpSearch <- function(term, index = helpSearchIndexCached(), maxHits = 25) {
  empty <- data.frame(id = character(0), title = character(0),
                      sectionTitle = character(0), tier = integer(0),
                      hits = integer(0), snippet = character(0),
                      anchor = character(0),
                      stringsAsFactors = FALSE)
  term <- trimws(as.character(term)[1])
  if (is.na(term) || nchar(term) < 2) return(empty)
  # Matched as a fixed string on text lower-cased once in the index: a
  # case-insensitive regular expression took 0.25 s over the 2.6 million
  # characters of the full index, this 0.01 s
  needle <- tolower(term)

  fullText <- !is.null(index$low)
  count <- integer(nrow(index))
  if (fullText) {
    positions <- gregexpr(needle, index$low, fixed = TRUE)
    count <- vapply(positions, function(p) if (p[1] == -1) 0L else length(p), integer(1))
  }
  name <- if (is.null(index$name)) basename(index$id) else index$name
  titleLow <- tolower(index$title)
  inTitle <- grepl(needle, titleLow, fixed = TRUE) | grepl(needle, tolower(name), fixed = TRUE)
  exact <- titleLow == needle | tolower(name) == needle
  heading <- if (is.null(index$headings)) integer(nrow(index)) else
    vapply(index$headings, function(h) {
      w <- which(grepl(needle, h$low, fixed = TRUE))
      if (length(w) == 0) 0L else w[1]
    }, integer(1))
  keep <- which(count > 0 | inTitle | heading > 0)
  if (length(keep) == 0) return(empty)

  # A page found by a heading, not by its title, is shown by that heading and
  # opens at it
  byHeading <- heading[keep] > 0 & !inTitle[keep]
  anchor <- vapply(seq_along(keep), function(k) {
    if (byHeading[k]) index$headings[[keep[k]]]$anchor[heading[keep[k]]] else NA_character_
  }, character(1))
  snippet <- vapply(seq_along(keep), function(k) {
    i <- keep[k]
    if (byHeading[k]) return(index$headings[[i]]$text[heading[i]])
    if (!fullText) return("")
    text <- index$text[i]
    p <- positions[[i]]
    if (p[1] == -1) return("")
    start <- max(1, p[1] - 70)
    end <- min(nchar(text), p[1] + attr(p, "match.length")[1] + 70)
    s <- substr(text, start, end)
    paste0(if (start > 1) "\u2026", s, if (end < nchar(text)) "\u2026")
  }, character(1))

  # Ranked by the kind of match first and only then by how often the term
  # occurs, so no count carries a page past a better kind of match.  One score
  # (the count plus 50 for a heading and 100 for a title) put a heading with
  # many mentions above a title, and a page with 66 mentions above a heading,
  # for "drug" (Devin and CodeRabbit on #1075)
  tier <- ifelse(exact, 4L, ifelse(inTitle, 3L, ifelse(heading > 0, 2L, 1L)))
  res <- data.frame(
    id = index$id[keep],
    title = index$title[keep],
    sectionTitle = index$sectionTitle[keep],
    tier = tier[keep],
    hits = count[keep],
    snippet = snippet,
    anchor = anchor,
    stringsAsFactors = FALSE
  )
  res <- res[order(-res$tier, -res$hits, res$title), ]
  rownames(res) <- NULL
  utils::head(res, maxHits)
}

#' Escape a snippet for HTML with the search term wrapped in <mark>
#'
#' The matches are found on the plain text and each piece is escaped on its
#' own, so a term such as "amp" cannot land inside an entity like &amp;.  They
#' are found as the search finds them, a fixed string in lower case.
#' @noRd
helpHighlight <- function(text, term) {
  esc <- htmltools::htmlEscape
  m <- gregexpr(tolower(term), tolower(text), fixed = TRUE)[[1]]
  if (m[1] == -1) return(esc(text))
  starts <- as.integer(m)
  lengths <- attr(m, "match.length")
  pieces <- character(0)
  pos <- 1
  for (k in seq_along(starts)) {
    pieces <- c(pieces,
                esc(substr(text, pos, starts[k] - 1)),
                "<mark>", esc(substr(text, starts[k], starts[k] + lengths[k] - 1)), "</mark>")
    pos <- starts[k] + lengths[k]
  }
  paste(c(pieces, esc(substr(text, pos, nchar(text)))), collapse = "")
}

#' Search results for the sidebar
#'
#' @param searching TRUE while the hits come from the quick index and the full
#'   text is still being indexed: nothing found is then not yet "Nothing
#'   found", and the count says what was searched
#' @noRd
helpSearchResultsUI <- function(term, hits, searching = FALSE) {
  if (nrow(hits) == 0) {
    if (searching) {
      return(tags$div(class = "help-search-results small text-muted",
                      "No page title or heading holds \u201C", term,
                      "\u201D; searching the text of the help\u2026"))
    }
    # (the term as text: the tag escapes it once, and escaped here as well it
    # read "&lt;" on the page; Devin's round-6 audit, F-05)
    return(tags$div(class = "help-search-results small text-muted",
                    "Nothing found for \u201C", term, "\u201D."))
  }
  anchors <- if (is.null(hits$anchor)) rep(NA_character_, nrow(hits)) else hits$anchor
  items <- lapply(seq_len(nrow(hits)), function(i) {
    snippet <- helpHighlight(hits$snippet[i], term)
    tags$li(
      tags$a(href = "#", `data-help-page` = hits$id[i],
             `data-help-anchor` = if (!is.na(anchors[i])) anchors[i],
             hits$title[i]),
      tags$span(class = "help-search-section", hits$sectionTitle[i]),
      if (nzchar(hits$snippet[i])) tags$div(class = "help-search-snippet", HTML(snippet))
    )
  })
  plural <- if (nrow(hits) == 1) "" else "s"
  count <- if (searching) {
    sprintf("%d page%s match by title or heading; searching the text of the help\u2026",
            nrow(hits), plural)
  } else {
    sprintf("%d page%s match", nrow(hits), plural)
  }
  tags$div(
    class = "help-search-results",
    tags$div(class = "small text-muted", count),
    tags$ul(items)
  )
}

# --- Shared HTML helpers -----------------------------------------------------

#' Format a number for a help table
#' @noRd
helpFormatNumber <- function(x, digits = 3) {
  vapply(x, function(v) {
    if (is.null(v) || length(v) == 0 || is.na(v)) return("\u2014")
    if (!is.finite(v)) return("\u2014")
    if (v == 0) return("0")
    format(signif(v, digits), big.mark = ",", scientific = FALSE, trim = TRUE)
  }, character(1), USE.NAMES = FALSE)
}

#' An HTML table from a data frame, for the help pages
#' @noRd
helpTableHTML <- function(df, caption = NULL, class = "table table-sm table-striped help-table") {
  if (is.null(df) || nrow(df) == 0) return("")
  header <- tags$tr(lapply(names(df), function(n) tags$th(n)))
  body <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(seq_along(df), function(j) {
      v <- df[i, j]
      if (inherits(v, "html") || inherits(v, "shiny.tag")) tags$td(v) else tags$td(as.character(v))
    }))
  })
  as.character(tags$table(
    class = class,
    if (!is.null(caption)) tags$caption(caption),
    tags$thead(header),
    tags$tbody(body)
  ))
}

helpColorSwatch <- function(color) {
  if (is.null(color) || is.na(color) || !nzchar(color)) return(NULL)
  tags$span(class = "help-swatch", style = paste0("background:", color, ";"),
            title = color)
}

#' A link to another help page, as an HTML string
#' @noRd
helpPageLink <- function(id, text = NULL) {
  if (is.null(text)) {
    registry <- helpStaticPages()
    text <- if (id %in% registry$id) registry$title[registry$id == id]
      else if (startsWith(id, "drugs/")) helpDrugTitle(sub("^drugs/", "", id))
      else id
  }
  sprintf('<a href="#" data-help-page="%s">%s</a>',
          htmltools::htmlEscape(id, attribute = TRUE), htmltools::htmlEscape(text))
}
